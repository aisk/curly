-- |
-- Module      : Curly.Format
-- Description : The formatter behind @curly fmt@
--
-- The formatter works on the token array and the lossless syntax tree of a
-- file without errors.  It never reorders anything and never joins lines:
-- the line breaks of the source are kept, and what changes is
--
-- * the indentation of every line, computed from the brackets and the
--   syntax tree ('fmtIndent' columns a level);
-- * the white space between the tokens of a line, by the kind of the tokens
--   and their place in the tree;
-- * blank lines (at most one in a row, none after an opening bracket, none
--   before a closing one, none at the start of the file) and the end of
--   the file (one line break);
-- * a line that is wider than 'fmtWidth': it is broken where that cannot
--   change the meaning (after the @=@ of a definition, around the items of a
--   bracketed list, in front of the operators of a chain, in front of the
--   arrows of a type);
-- * an explicit @;@ at the end of a line, which becomes an automatic one,
--   and the comma in front of the closing bracket of a list, which is
--   dropped when the bracket stands on the line of the comma.
--
-- What it guarantees, and checks on every run before it returns a text
-- ('formatCheck'): the result parses without errors to the same tokens with
-- the same prefix \/ tight \/ loose classes and the same semicolons, apart
-- from the two normalisations above, and has the same comments.
--
-- Left alone, byte for byte: comments, string literals, quasi-quotes, raw
-- blocks, preprocessor directives, pragmas (also those whose content is
-- curly notation), and everything in front of a raw block that spans lines
-- on the line where it starts, because the layout of the Haskell inside
-- depends on the column of that line.
module Curly.Format
  ( FormatOptions (..)
  , defaultFormatOptions
  , FormatError (..)
  , formatSource
  , formatCheck
  , renderFormatError
    -- * For tests
  , normalisedTokens
  , commentTexts
  ) where

import Data.Array (Array, accumArray, bounds, elems, listArray, (!))
import Data.Char (isAlphaNum)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl', sortOn)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as B

import Curly.Cst
import Curly.Diagnostic
import Curly.Lexer (isSymChar)
import Curly.Parser
import Curly.Position
import Curly.Token

data FormatOptions = FormatOptions
  { fmtExtensions :: [Text]  -- ^ extensions that are on without being named in the file (@-X@)
  , fmtWidth      :: !Int    -- ^ lines wider than this are broken where a safe break exists
  , fmtIndent     :: !Int    -- ^ columns per level
  }

defaultFormatOptions :: FormatOptions
defaultFormatOptions = FormatOptions { fmtExtensions = [], fmtWidth = 100, fmtIndent = 2 }

data FormatError
  = FormatSyntaxErrors [Diagnostic]
    -- ^ the file has lexical or syntax errors and is not formatted
  | FormatInternal Text
    -- ^ the formatted text failed the check against the source: a bug of
    -- the formatter, and the reason
  deriving (Eq, Show)

-- | The error as text, in the shape of the other diagnostics.
renderFormatError :: FilePath -> Text -> FormatError -> Text
renderFormatError path src = \case
  FormatSyntaxErrors ds -> renderDiagnostics path src ds
  FormatInternal why ->
    T.pack path <> ": error: [internal/format]\n    the formatted text is not equivalent to the source ("
      <> why <> "); the file is left as it is. This is a bug in curly fmt.\n"

-- | Format a source file.
formatSource :: FormatOptions -> Text -> Either FormatError Text
formatSource opts src
  | not (null errors) = Left (FormatSyntaxErrors errors)
  | otherwise = case attempt True of
      Right out -> Right out
      -- without the normalisation of semicolons and commas
      Left _ -> either (Left . FormatInternal) Right (attempt False)
  where
    pr = parseModuleWith (fmtExtensions opts) src
    errors = filter isError (parseDiagnostics pr)
    attempt normalise =
      let out = layout opts normalise pr src
      in maybe (Right out) Left (checkAgainst opts pr out)

-- | Is the second text a faithful formatting of the first?  'Nothing' if
-- it is; otherwise the first difference.
formatCheck :: FormatOptions -> Text -> Text -> Maybe Text
formatCheck opts src = checkAgainst opts (parseModuleWith (fmtExtensions opts) src)

checkAgainst :: FormatOptions -> ParseResult -> Text -> Maybe Text
checkAgainst opts pr out
  | (d : _) <- filter isError (parseDiagnostics pr') =
      Just ("the result has an error at line " <> tshow (posLine (spanStart (diagSpan d))) <> ": " <> diagRule d)
  | otherwise = case firstDifference (normalisedTokens pr) (normalisedTokens pr') of
      Just why -> Just why
      Nothing
        | commentTexts (parseTokenArray pr) /= commentTexts (parseTokenArray pr') -> Just "the comments differ"
        | otherwise -> Nothing
  where
    pr' = parseModuleWith (fmtExtensions opts) out
    firstDifference (a : as) (b : bs)
      | a == b = firstDifference as bs
      | otherwise = Just ("token " <> describe a <> " became " <> describe b)
    firstDifference (a : _) [] = Just ("token " <> describe a <> " is missing")
    firstDifference [] (b : _) = Just ("token " <> describe b <> " was added")
    firstDifference [] [] = Nothing
    describe (k, t, o) = T.pack (show k) <> " `" <> t <> "`" <> (if o == OccNone then "" else " " <> T.pack (show o))

tshow :: Int -> Text
tshow = T.pack . show

-- | The tokens of a parsed file as the formatter must preserve them: kind,
-- spelling and occurrence class.  An automatic and an explicit semicolon
-- are the same, and the comma in front of the closing bracket of a list
-- that allows one is left out.
normalisedTokens :: ParseResult -> [(TokenKind, Text, Occurrence)]
normalisedTokens pr = dropFinalSemis (mapMaybe one ts)
  where
    toks = parseTokenArray pr
    ts = elems toks
    ctx = contexts (parseTree pr) toks
    (_, hi) = bounds toks
    one t
      | tokKind t == TkEOF = Nothing
      | tokKind t == TkSemi = Just (TkSemi, ";", OccNone)
      | tokKind t == TkComma, tokIndex t < hi, isTrailingComma ctx t (toks ! (tokIndex t + 1)) = Nothing
      | otherwise = Just (tokKind t, tokText t, tokOcc t)
    -- a semicolon in front of the end of the file separates nothing
    dropFinalSemis = reverse . dropWhile (\(k, _, _) -> k == TkSemi) . reverse

-- | The comments of a file in order, without the blanks at the end of a
-- line comment.
commentTexts :: Array Int Token -> [Text]
commentTexts toks =
  [ T.stripEnd (triviaText tr)
  | t <- elems toks, tr <- tokLeading t ++ tokTrailing t
  , triviaKind tr `notElem` [TrWhitespace, TrNewline] ]

-- ---------------------------------------------------------------------------
-- The place of a token in the tree

-- An ancestor of a token: the kind of the node, the indices of its first
-- and its last token and a number that identifies the node.
data Anc = Anc { anKind :: !NodeKind, anFirst :: !Int, anLast :: !Int, anId :: !Int }

-- The ancestors of a token, the parent first.
newtype Ctx = Ctx { cxAnc :: [Anc] }

cxPar, cxGpar :: Ctx -> NodeKind
cxPar c = case cxAnc c of
  (a : _) -> anKind a
  [] -> KModule
cxGpar c = case cxAnc c of
  (_ : a : _) -> anKind a
  _ -> KModule

cxNode :: Ctx -> Int
cxNode c = case cxAnc c of
  (a : _) -> anId a
  [] -> -1

contexts :: Node -> Array Int Token -> Array Int Ctx
contexts root toks = accumArray (\_ c -> c) (Ctx []) (bounds toks) (snd (go [] 0 root []))
  where
    go :: [Anc] -> Int -> Node -> [(Int, Ctx)] -> (Int, [(Int, Ctx)])
    go ancs i node acc =
      let me = Anc (nodeKind node) (maybe (-1) tokIndex (firstToken node)) (maybe (-1) tokIndex (lastToken node)) i
          ancs' = me : ancs
          step (j, a) ch = case ch of
            CTok t -> (j, (tokIndex t, Ctx ancs') : a)
            CNode m -> go ancs' j m a
      in foldl' step (i + 1, acc) (nodeChildren node)

-- The list kinds whose last item may be followed by a comma that means
-- nothing.  (In a tuple it would make a section.)
trailingCommaKinds :: [NodeKind]
trailingCommaKinds =
  [ KEntityList, KSubList, KArgList, KEList, KERecordCon, KERecordUpdate, KFieldDeclList, KDeriving ]

-- Is this comma, followed by this token, the trailing comma of a list?
isTrailingComma :: Array Int Ctx -> Token -> Token -> Bool
isTrailingComma ctx comma next =
  isRoundOrBraceCloser (tokKind next)
    && cxPar (ctx ! tokIndex comma) `elem` trailingCommaKinds
    && cxNode (ctx ! tokIndex comma) == cxNode (ctx ! tokIndex next)
  where isRoundOrBraceCloser k = k `elem` [TkCloseParen, TkCloseBracket, TkCloseBrace]

-- ---------------------------------------------------------------------------
-- Brackets and items

-- For every token: the innermost bracket open in front of it (for a closing
-- bracket, the one around the pair), the first token of the item it is in,
-- and whether it starts an item.  Items are what the semicolons of a block
-- and the commas of a bracketed list separate.
data St = St { stOpen :: !Int, stItem :: !Int, stIsItem :: !Bool }

structure :: Array Int Token -> Array Int Ctx -> Array Int St
structure toks ctx = listArray (bounds toks) (go [(-1, 0)] Nothing (elems toks))
  where
    go :: [(Int, Int)] -> Maybe Token -> [Token] -> [St]
    go _ _ [] = []
    go stack prev (t : rest) =
      let k = tokIndex t
          closes = isCloser (tokKind t) && tokMatch t >= 0
          stack1 = if closes then popTo (tokMatch t) stack else stack
          (o, item) = case stack1 of
            (f : _) -> f
            [] -> (-1, 0)
          isItem = not closes && case prev of
            Nothing -> True
            Just p | tokIndex p == o -> True
                   | tokKind p == TkSemi -> True
                   | tokKind p == TkComma -> o >= 0 && cxNode (ctx ! tokIndex p) == cxNode (ctx ! o)
                   | otherwise -> False
          item' = if isItem then k else item
          stack2 = case stack1 of
            (_ : fs) | isItem -> (o, k) : fs
            _ -> stack1
          stack3 = if isOpener (tokKind t) && tokMatch t >= 0 then (k, k + 1) : stack2 else stack2
      in St o item' isItem : go stack3 (Just t) rest
    popTo m stack = case dropWhile ((/= m) . fst) stack of
      (_ : outer@(_ : _)) -> outer
      _ -> [(-1, 0)]

-- ---------------------------------------------------------------------------
-- Elements: the tokens and comments that are written

data El = El
  { eTok  :: !(Maybe Token)  -- ^ 'Nothing' for a comment
  , eText :: !Text
  , eCom  :: !Int            -- ^ 0: token, 1: line comment, 2: block comment
  , eNl   :: !Int            -- ^ line breaks in front of it in the source
  , eGap  :: !Text           -- ^ the blanks in front of it, back to the line break or the element before
  }

elements :: Text -> Array Int Token -> [El]
elements src toks = go 0 [] (elems toks)
  where
    -- nl: line breaks since the last element; gap: blanks since then, reversed
    go :: Int -> [Text] -> [Token] -> [El]
    go _ _ [] = []
    go nl gap (t : rest)
      | tokAuto t = go nl gap rest
      | tokKind t == TkEOF = let (_, _, cs) = trivia nl gap (tokLeading t) in cs
      | tokKind t == TkPragmaOpen, tokMatch t >= 0 =
          -- a pragma with curly content: one element, as it stands
          let (nl1, gap1, before) = trivia nl gap (tokLeading t)
              close = toks ! tokMatch t
              a = posOffset (spanStart (tokSpan t))
              b = posOffset (spanEnd (tokSpan close))
              el = El (Just t) (T.take (b - a) (T.drop a src)) 0 nl1 (T.concat (reverse gap1))
              (nl2, gap2, after) = trivia 0 [] (tokTrailing close)
          in before ++ el : after ++ go nl2 gap2 (dropWhile ((<= tokIndex close) . tokIndex) rest)
      | otherwise =
          let (nl1, gap1, before) = trivia nl gap (tokLeading t)
              el = El (Just t) (tokText t) 0 nl1 (T.concat (reverse gap1))
              (nl2, gap2, after) = trivia 0 [] (tokTrailing t)
          in before ++ el : after ++ go nl2 gap2 rest
    trivia :: Int -> [Text] -> [Trivia] -> (Int, [Text], [El])
    trivia nl gap [] = (nl, gap, [])
    trivia nl gap (tr : trs) = case triviaKind tr of
      TrWhitespace -> trivia nl (triviaText tr : gap) trs
      TrNewline -> trivia (nl + 1) [] trs
      k -> let com = if k `elem` [TrLineComment, TrDocLine, TrDocAfter] then 1 else 2
               el = El Nothing (triviaText tr) com nl (T.concat (reverse gap))
               (nl', gap', els) = trivia 0 [] trs
           in (nl', gap', el : els)

isMultiLine :: El -> Bool
isMultiLine e = T.any (== '\n') (eText e)

-- The elements whose blanks in front are kept as they are: everything on
-- the line of a raw block that spans lines, up to the block.
frozenElements :: Array Int El -> IS.IntSet
frozenElements els = IS.fromList (concatMap back raws)
  where
    (lo, _) = bounds els
    raws = [i | (i, e) <- zip [lo ..] (elems els), maybe False ((== TkRawHs) . tokKind) (eTok e), isMultiLine e]
    back i
      | i == lo || eNl (els ! i) >= 1 || isMultiLine (els ! (i - 1)) = [i]
      | otherwise = i : back (i - 1)

-- ---------------------------------------------------------------------------
-- White space between two tokens of a line

-- Would the two spellings read as other tokens when written without a
-- blank between them?
safeGlue :: Token -> Token -> Bool
safeGlue a b = case (T.unsnoc (tokText a), T.uncons (tokText b)) of
  (Just (_, x), Just (y, _))
    | isSymChar x && isSymChar y -> False
    | wordChar x && wordChar y -> False
    | (x, y) `elem` [('(', '#'), ('#', ')'), ('[', '|'), ('|', ']'), ('{', '-'), ('-', '}')] -> False
    | tokKind b == TkVarSym && tokText b == "<" && wordChar x -> False
    | tokKind b == TkVarSym && tokText b == "<" && x `elem` (")]`" :: String) -> False
    | otherwise -> True
  _ -> True
  where wordChar c = isAlphaNum c || c `elem` ("_'\"#" :: String)

-- A blank between two tokens of one line?  @ws@: the source has one.
tokSpace :: Array Int Ctx -> Bool -> Token -> Token -> Bool
tokSpace ctx ws a b
  -- the classes of the sensitive symbols and the type brackets are kept
  | tokOcc a `elem` [OccPrefix, OccTight] = False
  | tokOcc b == OccTight = False
  | kb == TkTightLt = False
  | ka == TkTick = ws
  | otherwise = case wanted of
      Just True -> True
      Just False -> ws && not (safeGlue a b)
      Nothing -> ws
  where
    ka = tokKind a
    kb = tokKind b
    cb = ctx ! tokIndex b
    reserved s t = tokKind t == TkReservedOp && tokText t == s
    wanted :: Maybe Bool
    wanted
      | kb == TkComma, ka == TkComma = Nothing      -- tuple sections: `(,,)`, `(a, , c)`
      | kb `elem` [TkComma, TkSemi] = Just False
      | ka == TkComma = Just (not (kb `elem` [TkCloseParen, TkCloseBracket, TkCloseBrace, TkCloseAngle]))
      | ka == TkSemi = Just True
      | ka == TkSpread = Just False
      | ka == TkOpenUnboxed, kb == TkCloseUnboxed = Nothing      -- the unboxed unit: `(##)` or `(# #)`
      | ka `elem` [TkOpenUnboxed, TkThOpen] || kb `elem` [TkCloseUnboxed, TkThClose] = Just True
      | ka `elem` [TkOpenParen, TkOpenBracket, TkTightLt] = Just False
      | kb `elem` [TkCloseParen, TkCloseBracket, TkCloseAngle] = Just False
      | ka == TkOpenBrace = if kb == TkCloseBrace then Nothing else Just True   -- `{}` and `{ }` both stay
      | kb == TkCloseBrace = Just True
      | kb == TkOpenParen, suffixParen cb = Just False
      | reserved ".." a || reserved ".." b = Nothing
      | reserved ":" b = Just (not (glueColon cb))
      | reserved "." b = Just False      -- the dot that ends the binders of a forall
      | otherwise = Just True
    -- the parenthesis of a call, of a parameter list, of constructor fields
    suffixParen c = case cxPar c of
      KArgList -> True
      KConFields -> True
      KSubList -> True
      KPatSynArgs -> True
      KParamList -> cxGpar c == KDFn
      KPatList -> cxGpar c == KPConApp
      _ -> False
    -- `x: T` in a parameter, a `let`, a field declaration; `name : T` elsewhere
    glueColon c = case cxPar c of
      KTypeAnn -> cxGpar c `elem` [KParam, KDFn, KDLet, KSBind, KQBind, KQLet]
      KFieldDecl -> True
      KTvBind -> True
      KTypeArg -> True
      _ -> False

-- ---------------------------------------------------------------------------
-- Automatic semicolons, as far as the formatter needs them

-- May a token end a statement (N2)?  Errs on the side of yes.
mayEnd :: Token -> Bool
mayEnd t = tokKind t `notElem`
  [ TkComma, TkSemi, TkReservedOp, TkOpenParen, TkOpenBracket, TkOpenBrace, TkTightLt, TkKeyword
  , TkSpread, TkThOpen, TkOpenUnboxed, TkPragmaOpen, TkTick, TkSplice ]
  && not (tokKind t == TkCloseParen && tokCond t)

-- Does a token continue the statement of the line before (N3)?
continues :: Token -> Bool
continues t = case tokKind t of
  TkVarSym -> not (tokOcc t == OccPrefix && tokText t `elem` ["-", "!", "~"])
  TkReservedOp -> not (tokOcc t == OccPrefix && tokText t == "@")
  TkConSym -> True
  TkQVarSym -> True
  TkQConSym -> True
  TkComma -> True
  TkSemi -> True
  TkSpread -> True
  TkBacktick -> True
  TkKeyword -> tokText t `elem` ["else", "where", "deriving"]
  k -> k `elem` [TkCloseParen, TkCloseBracket, TkCloseBrace, TkCloseAngle, TkPragmaClose, TkThClose, TkCloseUnboxed]

-- ---------------------------------------------------------------------------
-- Layout

data Line = Line
  { lnStart  :: !Int   -- ^ first element
  , lnEnd    :: !Int   -- ^ last element
  , lnWidth  :: !Int   -- ^ without a comment at its end
  , lnFrozen :: !Bool
  }

data RS = RS
  { rOut     :: !B.Builder
  , rCol     :: !Int
  , rPrev    :: !Int                       -- last element written, -1 at the start
  , rInfo    :: !(IM.IntMap (Int, Int, Int))    -- token -> (indentation of its line, first token of its line)
  , rEnds    :: !(IM.IntMap Int)           -- element -> column behind it
  , rIndent  :: !Int
  , rFirst   :: !Int                       -- first token of the current line, -1 if none yet
  , rLines   :: [Line]
  , rStart   :: !Int
  , rWidth   :: !Int
  , rPend    :: !Int                       -- line breaks owed by elements that were left out
  , rFrozen  :: !Bool
  }

layout :: FormatOptions -> Bool -> ParseResult -> Text -> Text
layout opts normalise pr src
  | n == 0 = ""
  | otherwise = go (IS.fromList [i | (i, e) <- zip [0 ..] elList, eNl e >= 1]) (0 :: Int)
  where
    ind = fmtIndent opts
    width = fmtWidth opts
    toks = parseTokenArray pr
    (_, lastTok) = bounds toks
    ctx = contexts (parseTree pr) toks
    struct = structure toks ctx
    elList = elements src toks
    n = length elList
    els :: Array Int El
    els = listArray (0, n - 1) elList
    frozen = frozenElements els
    elemOf :: IM.IntMap Int
    elemOf = IM.fromList [(tokIndex t, i) | (i, e) <- zip [0 ..] elList, Just t <- [eTok e]]
    isFrozen i = IS.member i frozen

    go brks iter =
      let (out, lns, ends) = render brks
          new = concatMap (pick brks ends) [l | l <- lns, lnWidth l > width, not (lnFrozen l)]
      in if null new || iter > 200 then out else go (foldl' (flip IS.insert) brks new) (iter + 1)

    -- the next element that is a token, from an index on
    nextTok :: Int -> Maybe Int
    nextTok i
      | i >= n = Nothing
      | isJust (eTok (els ! i)) = Just i
      | otherwise = nextTok (i + 1)

    breakIn brks a b = any (`IS.member` brks) [a .. b]

    -- An explicit semicolon at the end of a line that an automatic one replaces.
    elided brks i = normalise && not (isFrozen i) && case eTok (els ! i) of
      Just t | tokKind t == TkSemi, k > 0 -> case nextTok (i + 1) of
        Just j | Just b <- eTok (els ! j) ->
          breakIn brks (i + 1) j && not (isFrozen j)
            && mayEnd a && tokKind a `notElem` [TkVarSym, TkConSym, TkQVarSym, TkQConSym, TkBacktick]
            -- a `{` at the start of a line is a statement only after an explicit `;`
            && not (continues b) && tokKind b /= TkOpenBrace
            && linesCount (stOpen (struct ! k))
        _ -> False
        where
          k = tokIndex t
          a = toks ! (k - 1)
      _ -> False

    -- Is the bracket one whose line breaks separate items (N1)?  -1: no bracket.
    linesCount o
      | o < 0 = True
      | otherwise = let t = toks ! o in case tokKind t of
          TkOpenBrace -> True
          TkThOpen -> tokText t == "[d|"
          TkTightLt -> linesCount (stOpen (struct ! o))
          _ -> False

    -- A comma to drop: the last of a list whose closing bracket is on its line.
    dropped brks i = normalise && not (isFrozen i) && case eTok (els ! i) of
      Just t | tokKind t == TkComma, tokIndex t < lastTok ->
        let c = toks ! (tokIndex t + 1)
        in isTrailingComma ctx t c && case IM.lookup (tokIndex c) elemOf of
             Just j -> not (breakIn brks (i + 1) j) && not (isFrozen j)
             Nothing -> False
      _ -> False

    skipped brks i = elided brks i || dropped brks i

    render :: IS.IntSet -> (Text, [Line], IM.IntMap Int)
    render brks =
      let st0 = RS mempty 0 (-1) IM.empty IM.empty 0 (-1) [] 0 0 0 False
          st = foldl' (step brks) st0 [0 .. n - 1]
          lns = closeLine (n - 1) st
          out = if rPrev st < 0 then "" else TL.toStrict (B.toLazyText (rOut st <> "\n"))
      in (out, reverse lns, rEnds st)

    closeLine lastEl st
      | rPrev st < 0 = rLines st
      | otherwise = Line (rStart st) lastEl (rWidth st) (rFrozen st) : rLines st

    step :: IS.IntSet -> RS -> Int -> RS
    step brks st i
      | skipped brks i = st { rPend = max (rPend st) (breaksAt brks i) }
      | otherwise =
          let e = els ! i
              first = rPrev st < 0
              nl0 = max (rPend st) (breaksAt brks i)
              nl | first = 0
                 | nl0 >= 2 && (afterOpener (rPrev st) || isCloserEl e) = 1
                 | otherwise = nl0
              lineStart = first || nl >= 1
              (lead, indent)
                | isFrozen i = (eGap e, T.length (eGap e))
                | otherwise = let w = indentFor brks (rInfo st) i in (T.replicate w " ", w)
              gap | isFrozen i = eGap e
                  | eCom e /= 0 && endsLine brks i = T.replicate (max 1 (blanks (eGap e))) " "
                  | space (els ! rPrev st) e = " "
                  | otherwise = ""
              before | lineStart = T.replicate nl "\n" <> lead
                     | otherwise = gap
              text0 = if eCom e == 1 then T.stripEnd (eText e) else eText e
              text = text0
              col0 = if lineStart then indent else rCol st + T.length gap
              rows = T.splitOn "\n" text
              colEnd = case rows of
                [r] -> col0 + T.length r
                _ -> T.length (last rows)
              rowWidth = col0 + T.length (head rows)
              -- a comment at the end of a line does not make the line too wide
              counted = not (eCom e /= 0 && endsLine brks i)
              widthNow = if counted then max rowWidth colEnd else 0
              lns = if lineStart && not first then closeLine (i - 1) st else rLines st
              curIndent = if lineStart then indent else rIndent st
              firstTok0 = if lineStart then -1 else rFirst st
              (info, firstTok) = case eTok e of
                Just t -> let f = if firstTok0 < 0 then tokIndex t else firstTok0
                          in (IM.insert (tokIndex t) (curIndent, f, col0) (rInfo st), f)
                Nothing -> (rInfo st, firstTok0)
          in st { rOut = rOut st <> B.fromText before <> B.fromText text
                , rCol = colEnd
                , rPrev = i
                , rInfo = info
                , rEnds = IM.insert i colEnd (rEnds st)
                , rIndent = curIndent
                , rFirst = firstTok
                , rLines = lns
                , rStart = if lineStart then i else rStart st
                , rWidth = if lineStart then widthNow else max (rWidth st) widthNow
                , rPend = 0
                , rFrozen = (if lineStart then False else rFrozen st) || isFrozen i
                }

    breaksAt brks i
      | not (IS.member i brks) = 0
      | eNl (els ! i) >= 2 = 2
      | otherwise = 1 :: Int

    blanks g = if T.all (== ' ') g then T.length g else 1

    -- the element is the last of its line
    endsLine brks i = i == n - 1 || IS.member (i + 1) brks

    afterOpener p = p >= 0 && case eTok (els ! p) of
      Just t -> isOpener (tokKind t) && tokKind t /= TkPragmaOpen
      Nothing -> False
    isCloserEl e = maybe False (isCloser . tokKind) (eTok e)

    space :: El -> El -> Bool
    space p c = case (eTok p, eTok c) of
      (Just a, Just b)
        | tokKind a == TkPragmaOpen || tokKind b == TkPragmaOpen -> pragmaSpace a b
        | otherwise -> tokSpace ctx (tokWsBefore b) a b
      (Just a, Nothing) -> tokKind a `notElem` [TkOpenParen, TkOpenBracket, TkTightLt]
      (Nothing, Just b) -> tokKind b `notElem` [TkCloseParen, TkCloseBracket, TkCloseAngle, TkComma, TkSemi]
      (Nothing, Nothing) -> True
    -- around a pragma that is one element: a blank, except inside brackets
    pragmaSpace a b
      | tokKind a `elem` [TkOpenParen, TkOpenBracket] = False
      | tokKind b `elem` [TkCloseParen, TkCloseBracket, TkComma, TkSemi] = False
      | otherwise = True

    -- The indentation of the line an element starts.
    indentFor :: IS.IntSet -> IM.IntMap (Int, Int, Int) -> Int -> Int
    indentFor brks info i = case eTok (els ! i) of
      Just t -> indentOf info (tokIndex t)
      Nothing -> case nextTok (i + 1) of
        Nothing -> 0
        Just j | Just t <- eTok (els ! j) ->
          let own = breakIn brks (i + 1) j      -- the comment has lines of its own
          in if own && isCloser (tokKind t) && tokMatch t >= 0
               then indentOf info (tokIndex t) + ind
               else indentOf info (tokIndex t)
        _ -> 0

    indentOf :: IM.IntMap (Int, Int, Int) -> Int -> Int
    indentOf info k
      | tokKind t == TkCppDirective = 0
      | isCloser (tokKind t) && tokMatch t >= 0 = lineInd (tokMatch t)
      | tokKind t == TkComma && o >= 0 && cxNode (ctx ! k) == cxNode (ctx ! o) = lineInd o
      | stIsItem st = base
      -- a comprehension: the `|` below the expression, the qualifiers behind it
      | qualifierBar k = base
      | qualifierStart k = base + ind
      -- the guards of `if { | ... }` are its items, though no semicolon separates them
      | tokKind t == TkReservedOp, tokText t == "|", (a : g : _) <- ancs, anKind a == KGuardAlt, anFirst a == k
      , anKind g == KEMultiIf = base
      -- further guards stand below the first one
      | Just j <- firstGuard = if lineFirst j == j then lineInd j else column j
      | tokIsKw "else" t, (a : _) <- [a | a <- ancs, anKind a == KEIf], anFirst a >= 0, anFirst a < k =
          max base (lineInd (anFirst a))
      | otherwise = case [a | a <- ancs, anFirst a >= stItem st, anFirst a < k] of
          (a : _) ->
            let f = anFirst a
                -- the arrows of a type that starts behind a `:` or an arrow at
                -- the start of a line stand below that symbol
                chain = anKind a `elem` typeChainKinds && lineFirst f /= f && not (stIsItem (struct ! lineFirst f))
            in max base (if chain then lineInd f else lineInd f + ind)
          [] -> base + ind
      where
        t = toks ! k
        st = struct ! k
        o = stOpen st
        ancs = cxAnc (ctx ! k)
        lineInd j = maybe 0 (\(x, _, _) -> x) (IM.lookup j info)
        lineFirst j = maybe j (\(_, x, _) -> x) (IM.lookup j info)
        column j = maybe 0 (\(_, _, x) -> x) (IM.lookup j info)
        -- the first guard of the group a guard belongs to
        firstGuard = case ancs of
          (a : g : _) | tokKind t == TkReservedOp, tokText t == "|", anKind a == KGuardAlt, anFirst a == k ->
            listToMaybe
              [ j | j <- [max 0 (anFirst g) .. k - 1], let u = toks ! j, tokKind u == TkReservedOp, tokText u == "|"
              , (a' : g' : _) <- [cxAnc (ctx ! j)], anKind a' == KGuardAlt, anFirst a' == j, anId g' == anId g ]
          _ -> Nothing
        base = if o < 0 then 0 else lineInd o + ind

    -- The qualifiers of a comprehension: the `|` in front of them, and the
    -- first token of every one after the first.
    qualifierBar k = let t = toks ! k in tokKind t == TkReservedOp && tokText t == "|" && cxPar (ctx ! k) == KQuals
    qualifierStart k = k > 0 && tokKind (toks ! (k - 1)) == TkComma && cxPar (ctx ! (k - 1)) == KQuals
      && stOpen (struct ! k) == stOpen (struct ! (k - 1))

    -- -----------------------------------------------------------------------
    -- Breaking a line that is too wide: the new line starts, as elements

    pick :: IS.IntSet -> IM.IntMap Int -> Line -> [Int]
    pick brks ends ln = case sortOn (\(_, d, r, p, _) -> (d, r, p)) (if null reaching then candidates else reaching) of
      ((_, _, _, _, new) : _) -> new
      [] -> []
      where
        -- a candidate that itself reaches past the limit comes before one that
        -- merely stands on the line
        reaching = filter (\(far, _, _, _, _) -> far) candidates
        -- does the token end behind the limit, or on a later line?
        beyond k = case IM.lookup k elemOf of
          Just j -> j > e || fromMaybe 0 (IM.lookup j ends) > width
          Nothing -> True
        s = lnStart ln
        e = lnEnd ln
        lineToks = [(i, t) | i <- [s .. e], Just t <- [eTok (els ! i)], not (skipped brks i), tokKind t /= TkPragmaOpen]
        depth k = length (cxAnc (ctx ! k))
        nodeLast k = case cxAnc (ctx ! k) of
          (a : _) -> anLast a
          [] -> k
        -- where to break so that a token starts a line: in front of the
        -- comments that stand directly before it
        breakPoint k = case IM.lookup k elemOf of
          Nothing -> Nothing
          Just i0 ->
            let back x | x > 0, eCom (els ! (x - 1)) == 2, not (IS.member x brks) = back (x - 1)
                       | otherwise = x
                j = back i0
            in if j <= 0 || IS.member j brks || isFrozen j || isFrozen i0 || not (breakSafe k) then Nothing else Just j
        fresh ks = mapMaybe breakPoint ks
        candidates = filter (\(_, _, _, _, new) -> not (null new)) (lists ++ chains ++ typeChains ++ rhss ++ alternatives ++ elses)

        lists =
          [ (beyond c, depth o, rank, i, fresh (items ++ [c]))
          | (i, t) <- lineToks
          , tokKind t `elem` [TkOpenParen, TkOpenBracket, TkOpenBrace, TkTightLt, TkOpenUnboxed, TkThOpen]
          , let o = tokIndex t, let c = tokMatch t
          , c > o + 2, not (tokCond t)
          , let par = cxPar (ctx ! o)
          , par `notElem` [KGenerics, KParenOp, KEOpRef, KTOpRef]
          -- brackets around nothing but another pair of brackets stay with it: `f((`, `))`
          , not (isOpener (tokKind (toks ! (o + 1))) && tokMatch (toks ! (o + 1)) == c - 1)
          , let rank = if par `elem` plainParens || tokKind t == TkTightLt then 3 else 1 :: Int
          , let items = [k | k <- [o + 1 .. c - 1], let sk = struct ! k, stOpen sk == o, stIsItem sk || qualifier k
                           , tokKind (toks ! k) `notElem` [TkSemi, TkComma, TkEOF]]
          , not (any (\k -> maybe False isFrozen (IM.lookup k elemOf)) [o + 1 .. c])
          ]
        qualifier k = qualifierBar k || qualifierStart k
        plainParens = [KEParen, KETyped, KPParen, KTParen, KPSig, KPView, KTKindSig, KELeftSection, KERightSection]

        chains =
          [ (beyond (nodeLast (tokIndex t0)), depth (tokIndex t0), 2, i0, fresh (map tokIndex chosen))
          | group@((i0, t0) : _) <- groupByNode
              [ (i, t) | (i, t) <- lineToks, cxPar (ctx ! tokIndex t) `elem` [KEOpSeq, KPInfix, KTInfix]
              , tokKind t `elem` [TkVarSym, TkConSym, TkQVarSym, TkQConSym], tokOcc t `elem` [OccNone, OccLoose]
              -- an operator that starts its line already is no place to break
              , i /= s, not (IS.member i brks) ]
          , let ops = map snd group
          , let chosen = case mapM (opPrecedence . tokText) ops of
                  Just ps -> [t | (t, p) <- zip ops ps, p == minimum ps]
                  Nothing -> ops
          ]
        groupByNode xs = IM.elems (IM.fromListWith (flip (++)) [(cxNode (ctx ! tokIndex t), [(i, t)]) | (i, t) <- xs])

        typeChains =
          [ (beyond (anLast top0), d, 2, i0, fresh (map (tokIndex . snd) group))
          | group@((i0, t0) : _) <- IM.elems (IM.fromListWith (flip (++))
              [ (anId top, [(i, t)])
              | (i, t) <- lineToks, tokKind t == TkReservedOp
              , (tokText t == "->" && cxPar (ctx ! tokIndex t) == KTFun) || (tokText t == "=>" && cxPar (ctx ! tokIndex t) == KTQual)
              , let top = last (takeWhile ((`elem` typeChainKinds) . anKind) (cxAnc (ctx ! tokIndex t))) ])
          , let tops = takeWhile ((`elem` typeChainKinds) . anKind) (cxAnc (ctx ! tokIndex t0))
          , let top0 = last tops
          , let d = depth (tokIndex t0) - length tops + 1
          ]

        -- the constructors of a data declaration: in front of every `|`, and
        -- in front of the deriving clauses
        alternatives =
          [ (beyond (nodeLast (tokIndex t0)), depth (tokIndex t0), 1, i0, fresh (map (tokIndex . snd) group))
          | group@((i0, t0) : _) <- groupByNode
              [ (i, t) | (i, t) <- lineToks, let k = tokIndex t
              , (tokKind t == TkReservedOp && tokText t == "|" && cxPar (ctx ! k) `elem` [KDData, KDDataInstance])
                  || (tokIsKw "deriving" t && cxPar (ctx ! k) == KDeriving && grand k `elem` [KDData, KDDataInstance]
                        && any (\(_, u) -> tokText u == "|" && cxNode (ctx ! tokIndex u) == grandId k) lineToks) ]
              ]
        grand k = case cxAnc (ctx ! k) of
          (_ : g : _) -> anKind g
          _ -> KModule
        grandId k = case cxAnc (ctx ! k) of
          (_ : g : _) -> anId g
          _ -> -1

        -- `if (c) a else b`: in front of the `else`
        elses =
          [ (beyond (nodeLast k), depth k, 1, i, fresh [k])
          | (i, t) <- lineToks, tokIsKw "else" t, let k = tokIndex t, cxPar (ctx ! k) == KEIf ]

        rhss =
          [ (True, depth k, rank, i, fresh [k + 1])
          | (i, t) <- lineToks, tokKind t == TkReservedOp
          , let k = tokIndex t
          , (tokText t, cxPar (ctx ! k)) `elem` rhsTokens
          , k < lastTok
          , let next = toks ! (k + 1)
          , tokKind next `notElem` [TkOpenBrace, TkSemi, TkEOF]
          , Just j <- [IM.lookup (k + 1) elemOf], j <= e
          , rhsKind k `notElem` bracketed
          , let rank = if fromMaybe 0 (IM.lookup i ends) <= width then 0 else 9 :: Int
          ]
        rhsTokens =
          [ ("=", KEqRhs), ("=", KGuardRhs), ("->", KArrowRhs), ("->", KGuardAlt), ("=>", KELambda)
          , ("<-", KSBind), ("<-", KQBind), ("=", KDTypeAlias) ]
        -- the kind of the expression behind the token: the outermost node that starts there
        rhsKind k = case takeWhile ((== k + 1) . anFirst) (cxAnc (ctx ! (k + 1))) of
          [] -> KEVar
          as -> anKind (last as)
        -- these end in a bracket and are broken there
        bracketed =
          [ KECall, KETrailing, KEList, KETuple, KERecordCon, KERecordUpdate, KEListComp, KEBlock, KEMatch
          , KEMatchLambda, KEFnCases, KEMDo, KEMultiIf, KEParen, KERange, KEUnboxed, KEQuote, KEUnit ]

    -- May a line break stand in front of a token without becoming a semicolon?
    breakSafe k
      | k <= 0 = False
      | otherwise =
          let t = toks ! k
              inner = if isCloser (tokKind t) && tokMatch t >= 0 then tokMatch t else stOpen (struct ! k)
          in not (linesCount inner) || not (mayEnd (toks ! (k - 1))) || continues t

typeChainKinds :: [NodeKind]
typeChainKinds = [KTFun, KTQual, KTForall]

-- A guess at the precedence of well-known operators, used only to choose
-- where an operator chain is broken first.
opPrecedence :: Text -> Maybe Int
opPrecedence op = lookup op table
  where
    table = concat
      [ [(o, 0) | o <- ["$", "$!", "<|", "|>"]]
      , [(o, 1) | o <- ["&", ">>=", ">>", "=<<", "<&>", ">>>", "<<<", ">=>", "<=<"]]
      , [(o, 2) | o <- ["||"]]
      , [(o, 3) | o <- ["&&", "<|>"]]
      , [(o, 4) | o <- ["==", "/=", "<", "<=", ">", ">=", "<$>", "<$", "$>", "<*>", "*>", "<*", "<**>"]]
      , [(o, 5) | o <- ["++", "::"]]
      , [(o, 6) | o <- ["<>", "+", "-"]]
      , [(o, 7) | o <- ["*", "/"]]
      , [(o, 8) | o <- ["^", "^^", "**"]]
      , [(o, 9) | o <- [".", "!!"]]
      ]
