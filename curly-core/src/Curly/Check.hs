-- |
-- Module      : Curly.Check
-- Description : Independent checker of the emission invariants
--
-- The emitter has to satisfy a set of lexical invariants.  They are
-- systematic rules, so they are verified by a checker that shares no code
-- with the emitter: it takes the @.curly@ source and a generated file, lexes
-- the generated file again with "Curly.HsLex" (which simulates the @LINE@
-- and @COLUMN@ pragmas the way GHC counts them), and compares the two.
--
-- What is checked, by rule identifier:
--
-- [@E1/header@]            the first physical line is the @LINE 1@ pragma with the expected path
-- [@E1/line-own-line@]     a @LINE@ pragma shares its physical line with something else
-- [@E1/line-path@]         a @LINE@ pragma has another path than the header, or is malformed
-- [@E1/token-line@]        an identifier or literal of the source is nowhere on its source line
-- [@E2/column-number@]     @COLUMN n@ with @n < 1@, or a malformed @COLUMN@ pragma
-- [@E2/layout-brace@]      something stands between a layout keyword and its @{@, or there is no @{@
-- [@E3/comment@]           a comment that is not a documentation comment of the source
-- [@E9/record-update@]     a record update of a non-variable without parentheses, or one that became a construction
-- [@E11/cases@]            a lambda parameter named @cases@ directly after the backslash
--
-- The order of the output is free: the printer follows GHC's idea of the
-- current position and corrects it wherever the next token comes from
-- somewhere else.  Positions are guaranteed to the statement; columns are
-- kept where they can be, and not checked.
--
-- With @--positions=header@ the output has no position pragmas after the
-- first line, and the checks that find output tokens by their position are
-- skipped.
module Curly.Check
  ( Violation (..)
  , CheckOptions (..)
  , checkOutput
  , renderViolation
  , sourceHashPrefix
  ) where

import Data.Array (elems)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Control (isForever, jumpName)
import Curly.Cst
import Curly.Emit.Layout (Positions (..))
import Curly.HsLex
import Curly.Parser
import Curly.Position
import Curly.Pragma (extensionSwitches, switchedOn)
import Curly.StringLit
import Curly.Token

data Violation = Violation
  { vRule    :: !Text
  , vLine    :: !Int    -- ^ physical line of the generated file, 0 if the violation is about the file as a whole
  , vMessage :: !Text
  } deriving (Eq, Show)

data CheckOptions = CheckOptions
  { coLinePath  :: !Text       -- ^ the path every @LINE@ pragma must carry
  , coPositions :: !Positions  -- ^ the position mode the file was generated with
  }

renderViolation :: FilePath -> Violation -> Text
renderViolation file v =
  T.pack file <> ":" <> T.pack (show (vLine v)) <> ": [" <> vRule v <> "] " <> vMessage v

-- | The comment line @curly build@ appends to a generated file; the
-- checker accepts it after the last token.
sourceHashPrefix :: Text
sourceHashPrefix = "-- curly-source-hash: "

-- ---------------------------------------------------------------------------
-- Facts about the source

data Facts = Facts
  { fTokens      :: [Token]                      -- identifiers and literals the output has too
  , fQuasi       :: [((Int, Int), (Int, Int))]   -- [start, end) of quasi-quotes
  , fDocs        :: S.Set (Int, Int)             -- positions of documentation comments
  , fDocTexts    :: S.Set Text                   -- and their texts
  , fUpdates     :: [(Bool, (Int, Int))]         -- record updates: simple source?, first field name
  }

startOf, endOf :: Token -> (Int, Int)
startOf t = let p = spanStart (tokSpan t) in (posLine p, posCol p)
endOf t = let p = spanEnd (tokSpan t) in (posLine p, posCol p)

facts :: ParseResult -> Facts
facts parsed = Facts
  { fTokens = [t | n <- nodes, nodeKind n `notElem` keywordKinds, jumpName n == Nothing, t <- childTokens n, checked t, not (S.member (tokIndex t) outer)]
  , fQuasi = [(startOf t, endOf t) | t <- toks, tokKind t == TkQuasiQuote]
  , fDocs = S.fromList
      [ (posLine p, posCol p)
      | t <- toks, tr <- tokLeading t ++ tokTrailing t, triviaKind tr == TrDocLine
      , let p = spanStart (triviaSpan tr) ]
  , fDocTexts = S.fromList
      [ T.strip (T.dropWhile (== '/') (triviaText tr))
      | t <- toks, tr <- tokLeading t ++ tokTrailing t, triviaKind tr == TrDocLine ]
  , fUpdates = mapMaybe update nodes
  }
  where
    toks = elems (parseTokenArray parsed)
    -- `{ ...p, a.b = 1, a.c = 2 }`: the two `a` become one
    outer = S.fromList [ tokIndex t | n <- nodes, nodeKind n == KFieldBind
                       , f <- drop 1 (reverse [c | c <- childNodes n, nodeKind c == KName]), t <- childTokens f ]
    checked t = isIdentKind (tokKind t) || isLiteralKind (tokKind t) || tokKind t == TkBacktick
    -- the identifiers directly below these are contextual keywords
    keywordKinds = [KModuleHeader, KModifiers, KAttribute, KImport, KDeriving, KDDeriving, KDTypeFamily, KEFor, KSVar, KSYield, KETry, KCatch, KFinally]
    nodes = allNodes (parseTree parsed)
    -- attributes become pragmas, whose arguments are not looked for
    -- and the names of an `export { … }` move to the export list of the header
    allNodes n = n : concatMap allNodes [c | c <- childNodes n, nodeKind c `notElem` [KAttribute, KExportList], not (unnamed n c), not (isForever n && nodeKind c == KECond)]
    -- a method without a body is a signature, and that does not name the parameters
    unnamed n c = nodeKind c == KParamList && nodeKind n == KDFn
      && not (any ((`elem` [KEqRhs, KEBlock]) . nodeKind) (childNodes n))
    update n = case nodeChildren n of
      (CTok _ : CTok _ : CNode src : rest)
       | nodeKind n == KERecordUpdate, all ((< 2) . length . filter ((== KName) . nodeKind) . childNodes) [f | CNode f <- rest] ->
        case [t | CNode f <- rest, nodeKind f == KFieldBind, Just t <- [firstToken f]] of
          (t : _) -> Just (simple src, startOf t)
          [] -> Nothing
      _ -> Nothing
    simple e = case nodeKind e of
      KEVar -> all (\t -> tokKind t `elem` [TkVarId, TkQVarId]) (childTokens e)
      KEField -> case nodeChildren e of
        (CNode b : CTok d : _) -> tokOcc d == OccTight && simple b
        _ -> False
      _ -> False

-- ---------------------------------------------------------------------------
-- The checker

checkOutput :: CheckOptions -> Text -> Text -> [Violation]
checkOutput opts source output = concat
  [ header, linePragmas, columnPragmas, tokenPositions, layoutBraces, comments, updates, casesParams ]
  where
    parsed = parseModule source
    f = facts parsed
    full = coPositions opts == PositionsFull
    outLines = T.splitOn "\n" output
    physLine n = case drop (n - 1) outLines of
      (l : _) -> l
      [] -> ""

    -- The header of the output says which extensions that change the tokens
    -- are on.
    switches = concat
      [ extensionSwitches (hsText t)
      | t <- takeWhile (\t -> hsKind t == HsPragma || hsIsTrivia t) (hsLex defaultHsLexOptions output)
      , hsKind t == HsPragma ]
    allToks = hsLex defaultHsLexOptions
      { hsQuasiQuotes = switchedOn "QuasiQuotes" switches, hsThQuotes = switchedOn "TemplateHaskell" switches } output
    inQuasi t = any (\(s, e) -> (hsLine t, hsCol t) >= s && (hsLine t, hsCol t) < e) (fQuasi f)
    -- what GHC's parser sees, with the quasi-quotes taken out
    code = [t | t <- allToks, not (hsIsTrivia t)]
    codeOut = filter (not . inQuasi) code
    at = M.fromListWith (++) [((hsLine t, hsCol t), [t]) | t <- code]
    byLine = M.fromListWith S.union [(hsLine t, S.singleton (hsText t)) | t <- code]
    -- the lines with a `()`, which is what `Unit` is
    units = S.fromList [hsLine o | (o, c) <- zip code (drop 1 code), special "(" o, special ")" c]
    indexOf = M.fromList (zip (map hsOffset codeOut) [0 :: Int ..])
    codeVec = M.fromList (zip [0 :: Int ..] codeOut)
    before t k = do
      i <- M.lookup (hsOffset t) indexOf
      M.lookup (i - k) codeVec
    special s t = hsKind t == HsSpecial && hsText t == s
    violation rule t msg = Violation rule (hsPhysLine t) msg

    expectedHeader = "{-# LINE 1 \"" <> coLinePath opts <> "\" #-}"

    -- E1 -------------------------------------------------------------------

    header = [ Violation "E1/header" 1 ("the first line must be " <> expectedHeader) | physLine 1 /= expectedHeader ]

    linePragmas = concat
      [ concat
          [ [ violation "E1/line-own-line" t "a `LINE` pragma must be on a physical line of its own"
            | T.strip (physLine (hsPhysLine t)) /= hsText t || T.any (== '\n') (hsText t) ]
          , case hsPositionPragma t of
              Just (LinePragma _ path) -> concat
                [ [ violation "E1/line-path" t "the path of `LINE` differs from the file header" | path /= coLinePath opts ]
                ]
              _ -> [violation "E1/line-path" t "malformed `LINE` pragma (it must be a line number followed by a quoted file name)"]
          ]
      | t <- allToks, hsPragmaName t == "LINE" ]

    -- E2 -------------------------------------------------------------------

    columnPragmas = concat
      [ case hsPositionPragma t of
          Just (ColumnPragma n) | n >= 1 -> []
          _ -> [violation "E2/column-number" t "the column number of `COLUMN` must be at least 1"]
      | t <- allToks, hsPragmaName t == "COLUMN" ]

    -- Every identifier and literal of the source, on its source line.
    tokenPositions = concatMap one (if full then fTokens f else [])
      where
        one t
          | isUnitName t && S.member l units = []
          | any (`S.member` M.findWithDefault S.empty l byLine) texts = []
          | otherwise = [Violation "E1/token-line" 0 (describe <> " is not on its source line")]
          where
            k = tokKind t
            (l, c) = startOf t
            texts | k == TkBacktick = [backtickBody t]
                  | k == TkString = haskellStrings [tokText t]
                  | otherwise = [tokText t]
            describe = "`" <> tokText t <> "` (source " <> T.pack (show l) <> ":" <> T.pack (show c) <> ")"

    -- E2: the brace of a layout block directly follows its keyword.
    layoutBraces = concat
      [ case rest of
          (n : _) | special "{" n -> []
          _ | any (special "{") (take 1 (dropWhile hsIsTrivia rest)) ->
                [violation "E2/layout-brace" t ("`" <> hsText t <> "` is separated from its `{` by a pragma or comment")]
            | otherwise -> [violation "E2/layout-brace" t ("`" <> hsText t <> "` is not followed by an explicit `{`")]
      | (prev, t, rest) <- contexts allToks, not (inQuasi t), not (hsIsTrivia t), hsLayoutKeyword prev t ]

    contexts ts = go Nothing ts
      where
        go _ [] = []
        go prev (t : rest) = (prev, t, rest) : go (if hsIsTrivia t then prev else Just t) rest

    -- E3 -------------------------------------------------------------------

    lastCode = if null code then 0 else maximum (map hsOffset code)
    -- a Haddock comment of the source (without position pragmas it is known by its text)
    isDoc t
      | full = S.member (hsLine t, hsCol t) (fDocs f)
      | otherwise = S.member (T.strip (T.dropWhile (`elem` ("-| " :: String)) (hsText t))) (fDocTexts f)
    -- the title of a section, which stands in the export list
    isSection t = any (`T.isPrefixOf` hsText t) ["-- *", "{-*"]
    comments = concat
      [ [ violation "E3/comment" t "the output contains a comment that does not come from the source (two tokens formed a comment delimiter)"
        | hsIsComment t, not (inQuasi t), not (isDoc t), not (isSection t)
        , not (sourceHashPrefix `T.isPrefixOf` hsText t && hsOffset t > lastCode) ]
        ++ [ violation "E3/comment" t "the output forms a `-}`"
           | hsKind t `elem` [HsVarSym, HsConSym], "-" `T.isSuffixOf` hsText t, not (inQuasi t)
           , (n : _) <- [next], special "}" n, hsOffset n == hsEndOffset t ]
      | (_, t, next) <- contexts allToks ]

    -- E9 -------------------------------------------------------------------

    updates
      | not full = []
      | otherwise = concat
          [ case [t | t <- M.findWithDefault [] pos at, not (inQuasi t)] of
              (t : _) -> case (before t 1, before t 2) of
                (Just b, Just s)
                  | not (special "{" b) -> []
                  | hsKind s == HsConId ->
                      [violation "E9/record-update" t "a record update was emitted as `Con { … }`, which GHC reads as construction"]
                  | not simple, not (special ")" s) ->
                      [violation "E9/record-update" t "the source of the record update is not a variable or field-access chain and must be parenthesised"]
                _ -> []
              [] -> []
          | (simple, pos) <- fUpdates f ]

    -- E11 ------------------------------------------------------------------

    -- curly never writes `\cases`: a backslash that touches an identifier
    -- `cases` is a lambda parameter GHC misreads.
    casesParams =
      let glued = [ t | (Just p, t, _) <- contexts codeOut, hsText p == "\\", hsText t == "cases"
                      , hsEndOffset p == hsOffset t ]
      in [ violation "E11/cases" t "a lambda parameter named `cases` directly follows `\\`, which GHC reads as `\\cases`"
         | t <- glued ]
