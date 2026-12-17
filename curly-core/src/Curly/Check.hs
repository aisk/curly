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
--                          (under @CPP@ a @\#line 1@ directive, which the line of the automatic
--                          @LANGUAGE@ pragma may precede)
-- [@E1/line-own-line@]     a @LINE@ pragma shares its physical line with something else
-- [@E1/line-path@]         a @LINE@ pragma has another path than the header, or is malformed
-- [@E1/token-line@]        an identifier or literal of the source is nowhere on its source line
-- [@E2/column-number@]     @COLUMN n@ with @n < 1@, or a malformed @COLUMN@ pragma
-- [@E2/layout-brace@]      something stands between a layout keyword and its @{@, or there is no @{@
--                          (@mdo@ and @rec@ are layout keywords only if the file header of the output
--                          switches on @RecursiveDo@, or @Arrows@ for @rec@; elsewhere they are names)
-- [@E3/comment@]           a comment that is neither a Haddock comment of the source nor inside a raw block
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
  , checkOutputWith
  , renderViolation
  , sourceHashPrefix
  ) where

import Data.Array (elems)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Emit.Layout (Positions (..))
import Curly.HsLex
import Curly.Parser
import Curly.Position
import Curly.Pragma (extensionSwitches, switchedOn)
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
  { fTokens      :: [Token]
  , fRaw         :: [((Int, Int), (Int, Int))]   -- mapped [start, end) of raw blocks
  , fDocs        :: S.Set (Int, Int)             -- positions of Haddock comments
  , fUpdates     :: [(Bool, (Int, Int))]         -- record updates: simple source?, first field name
  , fFnCases     :: !Int                         -- number of `fn { }` expressions
  }

startOf, endOf :: Token -> (Int, Int)
startOf t = let p = spanStart (tokSpan t) in (posLine p, posCol p)
endOf t = let p = spanEnd (tokSpan t) in (posLine p, posCol p)

facts :: ParseResult -> Facts
facts parsed = Facts
  { fTokens = toks
  , fRaw = [(startOf t, endOf t) | t <- toks, tokKind t `elem` [TkRawHs, TkQuasiQuote]]
  , fDocs = S.fromList
      [ (posLine p, posCol p)
      | t <- toks, tr <- tokLeading t ++ tokTrailing t
      , triviaKind tr `elem` [TrDocLine, TrDocAfter, TrDocBlock]
      , let p = spanStart (triviaSpan tr) ]
  , fUpdates = mapMaybe update nodes
  , fFnCases = length [() | n <- nodes, nodeKind n == KEFnCases]
  }
  where
    toks = elems (parseTokenArray parsed)
    nodes = allNodes (parseTree parsed)
    allNodes n = n : concatMap allNodes (childNodes n)
    update n = case nodeChildren n of
      (CTok _ : CTok _ : CNode src : rest) | nodeKind n == KERecordUpdate ->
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
checkOutput = checkOutputWith []

-- | 'checkOutput' for a file that was translated with extensions given from
-- outside (@-X@ on the command line).
checkOutputWith :: [Text] -> CheckOptions -> Text -> Text -> [Violation]
checkOutputWith given opts source output = concat
  [ header, linePragmas, lineDirectives, columnPragmas, tokenPositions, layoutBraces, comments
  , updates, casesParams ]
  where
    parsed = parseModuleWith given source
    f = facts parsed
    on e = S.member e (parseExtensions parsed)
    cpp = on "CPP"
    -- the lexical modes of the output are those of the source
    lexOptions = defaultHsLexOptions
      { hsCpp = cpp, hsQuasiQuotes = on "QuasiQuotes"
      , hsThQuotes = on "TemplateHaskell" || on "TemplateHaskellQuotes"
      , hsUnboxed = on "UnboxedTuples" || on "UnboxedSums", hsMultiline = on "MultilineStrings"
      , hsMagicHash = on "MagicHash" }
    full = coPositions opts == PositionsFull
    outLines = T.splitOn "\n" output
    physLine n = case drop (n - 1) outLines of
      (l : _) -> l
      [] -> ""

    -- The extensions of the output's own header decide which words are
    -- reserved: its LANGUAGE pragmas and -X options, as GHC reads them, up
    -- to the first token of the module.
    switches = concat
      [ extensionSwitches (hsText t)
      | t <- takeWhile (\t -> hsKind t == HsPragma || hsIsTrivia t) (hsLex lexOptions output)
      , hsKind t == HsPragma ]
    allToks = hsLex lexOptions
      { hsRecursiveDo = switchedOn "RecursiveDo" switches, hsArrows = switchedOn "Arrows" switches } output
    inRaw t = any (\(s, e) -> (hsLine t, hsCol t) >= s && (hsLine t, hsCol t) < e) (fRaw f)
    -- what GHC's parser sees, with the raw blocks taken out
    code = [t | t <- allToks, not (hsIsTrivia t)]
    codeOut = filter (not . inRaw) code
    at = M.fromListWith (++) [((hsLine t, hsCol t), [t]) | t <- code]
    byLine = M.fromListWith S.union [(hsLine t, S.singleton (hsText t)) | t <- code]
    indexOf = M.fromList (zip (map hsOffset codeOut) [0 :: Int ..])
    codeVec = M.fromList (zip [0 :: Int ..] codeOut)
    before t k = do
      i <- M.lookup (hsOffset t) indexOf
      M.lookup (i - k) codeVec
    special s t = hsKind t == HsSpecial && hsText t == s
    violation rule t msg = Violation rule (hsPhysLine t) msg

    expectedHeader
      | cpp = "#line 1 \"" <> coLinePath opts <> "\""
      | otherwise = "{-# LINE 1 \"" <> coLinePath opts <> "\" #-}"
    -- under CPP the automatic LANGUAGE pragma has the first line to itself
    headerLine
      | cpp, "{-# LANGUAGE " `T.isPrefixOf` physLine 1, "#-}" `T.isSuffixOf` physLine 1 = 2
      | otherwise = 1 :: Int

    -- E1 -------------------------------------------------------------------

    header = [ Violation "E1/header" 1 ("the first line must be " <> expectedHeader) | physLine headerLine /= expectedHeader ]
    lineDirectives = concat
      [ case hsLineDirective t of
          Just (_, path) -> concat
            [ [ violation "E1/line-path" t "the path of `#line` differs from the file header" | path /= coLinePath opts ]
            ]
          Nothing -> [violation "E1/line-path" t "malformed `#line` directive (it must be a line number followed by a quoted file name)"]
      | t <- allToks, hsKind t == HsCppLine, "line" `T.isPrefixOf` T.stripStart (T.drop 1 (hsText t)) ]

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
          | not (isIdentKind k || isLiteralKind k || k `elem` [TkBacktick, TkLabel, TkImplicitParam]) = []
          | any (`S.member` M.findWithDefault S.empty l byLine) texts = []
          | otherwise = [Violation "E1/token-line" 0 (describe <> " is not on its source line")]
          where
            k = tokKind t
            (l, c) = startOf t
            texts | k == TkBacktick = [backtickBody t]
                  -- the name of a label or an implicit parameter follows its symbol
                  | k `elem` [TkLabel, TkImplicitParam] = [T.drop 1 (tokText t)]
                  | otherwise = [tokText t]
            describe = "`" <> tokText t <> "` (source " <> T.pack (show l) <> ":" <> T.pack (show c) <> ")"

    -- E2: the brace of a layout block directly follows its keyword.
    layoutBraces = concat
      [ case rest of
          (n : _) | special "{" n -> []
          _ | any (special "{") (take 1 (dropWhile hsIsTrivia rest)) ->
                [violation "E2/layout-brace" t ("`" <> hsText t <> "` is separated from its `{` by a pragma or comment")]
            | otherwise -> [violation "E2/layout-brace" t ("`" <> hsText t <> "` is not followed by an explicit `{`")]
      | (prev, t, rest) <- contexts allToks, not (inRaw t), not (hsIsTrivia t), hsLayoutKeyword prev t ]

    contexts ts = go Nothing ts
      where
        go _ [] = []
        go prev (t : rest) = (prev, t, rest) : go (if hsIsTrivia t then prev else Just t) rest

    -- E3 -------------------------------------------------------------------

    lastCode = if null code then 0 else maximum (map hsOffset code)
    -- a Haddock comment of the source (without COLUMN pragmas only its line is known)
    isDoc t
      | full = S.member (hsLine t, hsCol t) (fDocs f)
      | otherwise = S.member (hsLine t) (S.map fst (fDocs f))
    comments = concat
      [ [ violation "E3/comment" t "the output contains a comment that does not come from the source (two tokens formed a comment delimiter)"
        | hsIsComment t, not (inRaw t), not (isDoc t)
        , not (sourceHashPrefix `T.isPrefixOf` hsText t && hsOffset t > lastCode) ]
        ++ [ violation "E3/comment" t "the output forms a `-}`"
           | hsKind t `elem` [HsVarSym, HsConSym], "-" `T.isSuffixOf` hsText t, not (inRaw t)
           , (n : _) <- [next], special "}" n, hsOffset n == hsEndOffset t ]
      | (_, t, next) <- contexts allToks ]

    -- E9 -------------------------------------------------------------------

    updates
      | not full = []
      | otherwise = concat
          [ case [t | t <- M.findWithDefault [] pos at, not (inRaw t)] of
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

    -- `\cases` may only come from `fn { }`: any other backslash that touches
    -- an identifier `cases` is a lambda parameter GHC misreads.
    casesParams =
      let glued = [ t | (Just p, t, _) <- contexts codeOut, hsText p == "\\", hsText t == "cases"
                      , hsEndOffset p == hsOffset t ]
      in [ violation "E11/cases" t "a lambda parameter named `cases` directly follows `\\`, which GHC reads as `\\cases`"
         | t <- drop (fFnCases f) glued ]
