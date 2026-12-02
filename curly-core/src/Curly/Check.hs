-- |
-- Module      : Curly.Check
-- Description : Independent checker of the emission invariants
--
-- The emitter has to satisfy a set of lexical invariants (E1–E11).  They are
-- systematic rules, so they are verified by a checker that shares no code
-- with the emitter: it takes the @.curly@ source and a generated file, lexes
-- the generated file again with "Curly.HsLex" (which simulates the @LINE@
-- and @COLUMN@ pragmas the way GHC counts them), and compares the two.
--
-- What is checked, by rule identifier:
--
-- [@E1/header@]            the first physical line is the @LINE 1@ pragma with the expected path
--                          (under @CPP@ a @\#line 1@ directive, which the line of the automatic
--                          @LANGUAGE@ pragma may precede; every other rule about @LINE@ pragmas
--                          then holds for @\#line@ directives, and one may also stand directly
--                          in front of a directive line of the source)
-- [@E1/line-own-line@]     a @LINE@ pragma shares its physical line with something else
-- [@E1/line-path@]         a @LINE@ pragma has another path than the header, or is malformed
-- [@E1/line-section@]      a @LINE@ pragma outside the head of a function or binding with inline annotations
-- [@E1/token-line@]        an identifier or literal of the source is not on its source line
-- [@E1/order@]             the mapped starts of the declarations of a body decrease, or two
--                          declarations other than a synthesized signature and its clause start at the same place
-- [@E2/token-column@]      an identifier or literal is on its line but not at its source column
--                          (tolerated for a token that touches a sensitive symbol in front of it:
--                          no pragma can be written there, E2 lets such a piece drift)
-- [@E2/column-number@]     @COLUMN n@ with @n < 1@, or a malformed @COLUMN@ pragma
-- [@E2/layout-brace@]      something stands between a layout keyword and its @{@, or there is no @{@
--                          (@mdo@ and @rec@ are layout keywords only if the file header of the output
--                          switches on @RecursiveDo@, or @Arrows@ for @rec@; elsewhere they are names)
-- [@E3/comment@]           a comment that is neither a Haddock comment of the source nor inside a raw block
-- [@E3/operator@]          the operators of the output are not those of the source (two tokens glued, or one split)
-- [@E4/occurrence@]        a whitespace-sensitive symbol changed its prefix \/ tight \/ loose class
-- [@E7/placeholder@]       a placeholder parameter name is bound twice
-- [@E9/record-update@]     a record update of a non-variable without parentheses, or one that became a construction
-- [@E10/semicolon-guard@]  a @;@ directly before a guard's @|@
-- [@E11/cases@]            a lambda parameter named @cases@ directly after the backslash
--
-- E5 (parentheses of negation), E6 (semicolons of raw blocks) and E8
-- (@-Wall@) are not lexical properties of the output; the compile tests
-- cover them.  Known weakness: whether a tight
-- @\@@ may become a prefix one is decided from the source tree, the output is
-- not parsed.
--
-- With @--positions=header@ the output has no @COLUMN@ pragmas and no
-- @LINE@ pragmas after the first; the column checks and the checks that find
-- output tokens by their position (E9) are skipped then, and E4 is
-- compared for the file as a whole instead of line by line.
module Curly.Check
  ( Violation (..)
  , CheckOptions (..)
  , checkOutput
  , checkOutputWith
  , renderViolation
  , sourceHashPrefix
  ) where

import Data.Array (elems)
import Data.List (sort)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Emit.Layout (Positions (..))
import Curly.HsLex
import Curly.Lexer (isSymChar)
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
  , fSections    :: [(Int, Int)]                 -- line ranges of heads with inline annotations
  , fTypeApps    :: S.Set (Int, Int)             -- `@` tokens that are type applications
  , fLineDots    :: S.Set (Int, Int)             -- `.` tokens that continue a field access on a new line
  , fUpdates     :: [(Bool, (Int, Int))]         -- record updates: simple source?, first field name
  , fSigOps      :: [Token]                      -- operator names that a synthesized signature repeats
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
  , fSections = mapMaybe section nodes
  , fTypeApps = S.fromList
      [ startOf t | n <- nodes, nodeKind n `elem` [KETypeApp, KTKindApp, KPConApp]
      , t <- childTokens n, tokIsSym "@" t ]
  , fLineDots = S.fromList
      [ startOf t | n <- nodes, nodeKind n == KEField, t <- childTokens n
      , tokText t == ".", tokOcc t == OccPrefix ]
  , fUpdates = mapMaybe update nodes
  , fSigOps =
      [ t | n <- nodes, nodeKind n == KDFn, any ((== KTypeAnn) . nodeKind) (childNodes n)
      , op <- childNodes n, nodeKind op == KParenOp, t <- nodeTokens op ]
  , fFnCases = length [() | n <- nodes, nodeKind n == KEFnCases]
  }
  where
    toks = elems (parseTokenArray parsed)
    nodes = allNodes (parseTree parsed)
    allNodes n = n : concatMap allNodes (childNodes n)
    section n
      | nodeKind n `elem` [KDFn, KDLet, KQLet, KSBind, KQBind]
      , anns@(_ : _) <- [c | c <- childNodes n, nodeKind c `elem` [KTypeAnn, KWhereConstraints]]
      , Just a <- firstToken n, Just b <- lastToken (last anns) = Just (fst (startOf a), fst (endOf b))
      | otherwise = Nothing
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

sensitive :: [Text]
sensitive = ["-", "!", "~", "@", "$", "$$", ".", "%", "?", "#"]

-- ---------------------------------------------------------------------------
-- The checker

checkOutput :: CheckOptions -> Text -> Text -> [Violation]
checkOutput = checkOutputWith []

-- | 'checkOutput' for a file that was translated with extensions given from
-- outside (@-X@ on the command line).
checkOutputWith :: [Text] -> CheckOptions -> Text -> Text -> [Violation]
checkOutputWith given opts source output = concat
  [ header, linePragmas, lineDirectives, columnPragmas, tokenPositions, order, layoutBraces, comments
  , operators, occurrences, placeholders, updates, semicolonGuards, casesParams ]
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
    gluedByLine = M.fromListWith S.union
      [ (hsLine t, S.singleton (hsText t))
      | (p, t) <- zip code (drop 1 code), hsEndOffset p == hsOffset t
      , hsKind p `elem` [HsVarSym, HsReservedOp], hsText p `elem` sensitive ]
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
          Just (n, path) -> concat
            [ [ violation "E1/line-path" t "the path of `#line` differs from the file header" | path /= coLinePath opts ]
            , [ violation "E1/line-section" t "`#line` may only appear inside the synthesized-signature section of a function head with inline annotations, or directly in front of a directive of the source"
              | hsPhysLine t /= headerLine
              , not ("#" `T.isPrefixOf` physLine (hsPhysLine t + 1))
              , not full || not (any (\(a, b) -> n >= a && n <= b) (fSections f)) ]
            ]
          Nothing -> [violation "E1/line-path" t "malformed `#line` directive (it must be a line number followed by a quoted file name)"]
      | t <- allToks, hsKind t == HsCppLine, "line" `T.isPrefixOf` T.stripStart (T.drop 1 (hsText t)) ]

    linePragmas = concat
      [ concat
          [ [ violation "E1/line-own-line" t "a `LINE` pragma must be on a physical line of its own"
            | T.strip (physLine (hsPhysLine t)) /= hsText t || T.any (== '\n') (hsText t) ]
          , case hsPositionPragma t of
              Just (LinePragma n path) -> concat
                [ [ violation "E1/line-path" t "the path of `LINE` differs from the file header" | path /= coLinePath opts ]
                , [ violation "E1/line-section" t "`LINE` may only appear inside the synthesized-signature section of a function head with inline annotations"
                  | hsPhysLine t /= 1, not full || not (any (\(a, b) -> n >= a && n <= b) (fSections f)) ]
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

    -- Every identifier and literal of the source, at its source position.
    tokenPositions = concatMap one (fTokens f)
      where
        one t
          | not (isIdentKind k || isLiteralKind k || k `elem` [TkBacktick, TkLabel, TkImplicitParam]) = []
          | not inner, found (l, c) = []
          | k == TkBacktick || inner, found (l, c + 1) = []
          | not full, inSection = []
          -- E2 lets a piece drift where no pragma can stand in front of it:
          -- the operand that touches a prefix or tight symbol
          | any (`S.member` M.findWithDefault S.empty l gluedByLine) texts = []
          | any (`S.member` M.findWithDefault S.empty l byLine) texts =
              [ Violation "E2/token-column" 0 (describe <> " is not at its source column") | full ]
          | otherwise = [Violation "E1/token-line" 0 (describe <> " is not on its source line")]
          where
            k = tokKind t
            (l, c) = startOf t
            -- the name of a label or an implicit parameter follows its symbol
            inner = k `elem` [TkLabel, TkImplicitParam]
            texts | k == TkBacktick = [backtickBody t]
                  | inner = [T.drop 1 (tokText t)]
                  | otherwise = [tokText t]
            found pos
              | full = any ((`elem` texts) . hsText) (M.findWithDefault [] pos at)
              | otherwise = False
            inSection = any (\(a, b) -> l >= a && l <= b) (fSections f)
            describe = "`" <> tokText t <> "` (source " <> T.pack (show l) <> ":" <> T.pack (show c) <> ")"

    -- Declaration starts, per body, in output order (E1, the order invariant).
    -- A frame is one open brace: whether it is a declaration body (the
    -- module body, or the body of a class or an instance), whether the next
    -- token starts a declaration, the start of the previous declaration with
    -- its token index, and the first token of the current declaration.
    order = go [] Nothing (zip [0 :: Int ..] code)
      where
        go _ _ [] = []
        go frames prev ((i, t) : rest)
          | special "{" t =
              let body = case frames of
                    [] -> True
                    ((True, _, _, kw) : _) -> fmap hsText prev == Just "where" && kw `elem` ["class", "instance"]
                    _ -> False
              in go ((body, True, Nothing, "") : frames) (Just t) rest
          | special "}" t = go (drop 1 frames) (Just t) rest
          | (True, pending, lastStart, kw) : outer <- frames =
              if special ";" t then go ((True, True, lastStart, kw) : outer) (Just t) rest
              else if pending
                then
                  let here = (hsLine t, hsCol t)
                      bad = case lastStart of
                        Just (pos, j)
                          | here < pos -> [violation "E1/order" t "the mapped start of a declaration precedes that of the previous declaration"]
                          | here == pos, not (signatureThenClause j i) ->
                              [violation "E1/order" t "two declarations map to the same start but are not a synthesized signature and its clause"]
                        _ -> []
                  in bad ++ go ((True, False, Just (here, i), hsText t) : outer) (Just t) rest
                else go frames (Just t) rest
          | otherwise = go frames (Just t) rest
        -- declaration j is `name ::` (or `(op) ::`) and declaration i starts with the same name
        signatureThenClause j i =
          let text k = fmap hsText (M.lookup k codeAll)
              sigAt k = text k == Just "::"
          in text j == text i && (sigAt (j + 1) || (text j == Just "(" && text (j + 1) == text (i + 1) && sigAt (j + 3)))
    codeAll = M.fromList (zip [0 :: Int ..] code)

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

    -- Operators as a multiset: gluing two tokens or splitting one changes it.
    operators =
      let src = sort [ respelled | t <- fTokens f ++ fSigOps f, Just respelled <- [sourceOperator t] ]
          out = sort [ hsText t | t <- codeOut, hsKind t `elem` [HsVarSym, HsConSym], hsText t `notElem` sensitive ]
          missing = take 5 (multisetDiff src out)
          extra = take 5 (multisetDiff out src)
      in [ Violation "E3/operator" 0
             ("operators in the output differ from the source: missing " <> T.pack (show missing) <> ", extra " <> T.pack (show extra))
         | src /= out ]
    sourceOperator t
      | tokText t `elem` sensitive || tokText t == "::" = Nothing
      | tokKind t `elem` [TkVarSym, TkConSym, TkQVarSym, TkQConSym] = Just (tokText t)
      | tokKind t == TkBacktick, T.all isSymChar (T.takeEnd 1 (backtickBody t))
      , backtickBody t `notElem` sensitive = Just (backtickBody t)
      | otherwise = Nothing

    -- E4 -------------------------------------------------------------------

    occurrences =
      let key l = if full then l else 0
          src = M.fromListWith (++)
            ([ (key (fst (startOf t)), [(tokText t, expected t)])
             | t <- fTokens f, tokOcc t /= OccNone, tokText t `elem` sensitive ]
             -- the symbol of a label or an implicit parameter is a prefix occurrence
             ++ [ (key (fst (startOf t)), [(T.take 1 (tokText t), HsPrefixOcc)])
                | t <- fTokens f, tokKind t `elem` [TkLabel, TkImplicitParam] ]
             -- the operator name a synthesized signature repeats
             ++ [ (key (fst (startOf t)), [(tokText t, HsLooseOcc)])
                | t <- fSigOps f, tokOcc t /= OccNone, tokText t `elem` sensitive ])
          out = M.fromListWith (++)
            [ (key (hsLine t), [(hsText t, hsOccurrence t)])
            | t <- codeOut, hsKind t `elem` [HsVarSym, HsReservedOp], hsText t `elem` sensitive ]
          expected t
            | S.member (startOf t) (fTypeApps f) = HsPrefixOcc
            | S.member (startOf t) (fLineDots f) = HsTightOcc
            | otherwise = case tokOcc t of
                OccPrefix -> HsPrefixOcc
                OccTight -> HsTightOcc
                _ -> HsLooseOcc
          oneLine l =
            let s = sort (M.findWithDefault [] l src)
                o = sort (M.findWithDefault [] l out)
                lost = multisetDiff s o
                -- the dot after the binders of a synthesized `forall`
                gained = filter (/= (".", HsLooseOcc)) (multisetDiff o s)
            in [ Violation "E4/occurrence" 0
                   ((if full then "source line " <> T.pack (show l) <> ": " else "")
                    <> "occurrence classes of sensitive symbols differ from the source: source has " <> T.pack (show lost) <> ", output has " <> T.pack (show gained))
               | not (null lost) || not (null gained) ]
      in concatMap oneLine (S.toList (S.union (M.keysSet src) (M.keysSet out)))

    -- E7 -------------------------------------------------------------------

    -- Binders: the names that follow a backslash, up to the arrow.
    placeholders =
      let isArg t = hsKind t == HsVarId && "__arg" `T.isPrefixOf` hsText t
          binders _ [] = []
          binders inHead (t : rest)
            | hsText t == "\\" = binders True rest
            | inHead, isArg t = t : binders True rest
            | otherwise = binders False rest
          bs = binders False codeOut
          dup = [ t | (t, n) <- zip bs [0 :: Int ..], hsText t `elem` map hsText (take n bs) ]
      in [ violation "E7/placeholder" t ("placeholder parameter `" <> hsText t <> "` is bound twice") | t <- dup ]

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

    -- E10 ------------------------------------------------------------------

    semicolonGuards =
      [ violation "E10/semicolon-guard" t "`;` is immediately followed by a guard `|`"
      | (Just p, t, _) <- contexts codeOut, special ";" p, hsKind t == HsReservedOp, hsText t == "|" ]

    -- E11 ------------------------------------------------------------------

    -- `\cases` may only come from `fn { }`: any other backslash that touches
    -- an identifier `cases` is a lambda parameter GHC misreads.
    casesParams =
      let glued = [ t | (Just p, t, _) <- contexts codeOut, hsText p == "\\", hsText t == "cases"
                      , hsEndOffset p == hsOffset t ]
      in [ violation "E11/cases" t "a lambda parameter named `cases` directly follows `\\`, which GHC reads as `\\cases`"
         | t <- drop (fFnCases f) glued ]

-- Elements of the first sorted list that are not matched in the second.
multisetDiff :: Ord a => [a] -> [a] -> [a]
multisetDiff xs [] = xs
multisetDiff [] _ = []
multisetDiff (x : xs) (y : ys)
  | x == y = multisetDiff xs ys
  | x < y = x : multisetDiff xs (y : ys)
  | otherwise = multisetDiff (x : xs) ys
