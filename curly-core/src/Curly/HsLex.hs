-- |
-- Module      : Curly.HsLex
-- Description : A lexical subset of Haskell
--
-- curly never parses Haskell, but the checker of the emission invariants
-- ("Curly.Check") and the rewriting of types in messages of GHC
-- ("Curly.Ghc.Rewrite") have to read Haskell /tokens/.  The checker needs
-- the /mapped/ position of every token, that is the position after @LINE@
-- and @COLUMN@ pragmas, and GHC's prefix \/ tight \/ loose classification
-- of operators.
--
-- The lexer is total: text it cannot make sense of becomes an 'HsError'
-- token of one character.  It knows nothing about extensions except the
-- switches of 'HsLexOptions'.  Two of them decide which words are reserved:
-- @mdo@ and @rec@ are keywords, and open a layout block, only under
-- @RecursiveDo@ (@rec@ also under @Arrows@, which reserves @proc@ as well);
-- in every other file they are ordinary identifiers.
--
-- A @SPECIALIZE@ or @MINIMAL@ pragma, whose content is translated from curly,
-- is not one token: the opening @{-\# NAME@
-- and the closing @\#-}@ are 'HsPragma' tokens and the content between
-- them is lexed, as GHC does it, so that the positions inside can be
-- checked.
--
-- Positions follow GHC: columns count code points, a tab
-- moves to the next column of the form @8k+1@ of the /virtual/ column,
-- @{-\# COLUMN n \#-}@ puts the next character at column @n@ until the end
-- of the physical line, and after @{-\# LINE n "f" \#-}@ the next physical
-- line is line @n@ (the rest of the pragma's own line counts as @n-1@).
module Curly.HsLex
  ( HsTokenKind (..)
  , HsToken (..)
  , HsLexOptions (..)
  , defaultHsLexOptions
  , hsLex
    -- * Queries
  , hsIsComment
  , hsIsTrivia
  , hsPragmaName
  , hsPositionPragma
  , PositionPragma (..)
  , hsLineDirective
  , hsLayoutKeyword
  , HsOccurrence (..)
  , hsOccurrence
  ) where

import Data.Char
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Lexer (isIdentChar, isIdentStart, isSymChar)

data HsTokenKind
  = HsVarId          -- ^ @x@, also qualified: @M.x@
  | HsConId          -- ^ @T@, @M.T@
  | HsKeyword        -- ^ reserved word; @M.do@ is a keyword too
  | HsVarSym         -- ^ operator, also qualified
  | HsConSym
  | HsReservedOp     -- ^ @..  :  ::  =  \\  |  <-  ->  \@  ~  =>@
  | HsInteger
  | HsFloat
  | HsChar
  | HsString
  | HsSpecial        -- ^ one of @( ) [ ] { } , ; \`@; with their options also the brackets
                     --   of Template Haskell (@[|@, @[e|@, @|]@, ...) and @(\#@, @\#)@
  | HsTick           -- ^ a @'@ that does not start a character literal
  | HsPragma         -- ^ @{-\# ... \#-}@; for a pragma with content, its opening and its @\#-}@
  | HsLineComment    -- ^ @-- ...@ without the newline
  | HsBlockComment   -- ^ @{- ... -}@, nested
  | HsQuasiQuote     -- ^ @[name| ... |]@ (only with 'hsQuasiQuotes')
  | HsCppLine        -- ^ a preprocessor line (only with 'hsCpp')
  | HsError
  deriving (Eq, Ord, Show)

data HsToken = HsToken
  { hsKind        :: !HsTokenKind
  , hsText        :: !Text
  , hsLine        :: !Int   -- ^ mapped line of the first character
  , hsCol         :: !Int   -- ^ mapped (virtual) column of the first character
  , hsPhysLine    :: !Int   -- ^ 1-based physical line within the lexed text
  , hsOffset      :: !Int   -- ^ code point offset of the first character
  , hsEndOffset   :: !Int   -- ^ offset just past the last character
  , hsFirstOnLine :: !Bool  -- ^ no token (comments and position pragmas aside) precedes it on its physical line
  , hsAfterClose  :: !Bool  -- ^ GHC's @precededByClosingToken@
  , hsBeforeOpen  :: !Bool  -- ^ GHC's @followedByOpeningToken@
  } deriving (Eq, Show)

data HsLexOptions = HsLexOptions
  { hsStartLine   :: !Int
  , hsStartCol    :: !Int
  , hsQuasiQuotes :: !Bool  -- ^ read @[name|@ as the start of a quasi-quote
  , hsCpp         :: !Bool  -- ^ read lines starting with @#directive@ as one token
  , hsRecursiveDo :: !Bool  -- ^ @mdo@ and @rec@ are keywords
  , hsArrows      :: !Bool  -- ^ @proc@ and @rec@ are keywords
  , hsThQuotes    :: !Bool  -- ^ read the quotation brackets of Template Haskell as brackets
  , hsUnboxed     :: !Bool  -- ^ read @(\#@ and @\#)@ as brackets
  , hsMultiline   :: !Bool  -- ^ read @\"\"\"@ as the delimiter of a multiline string
  , hsMagicHash   :: !Bool  -- ^ a @\#@ directly after a character or string literal belongs to it
  } deriving (Eq, Show)

defaultHsLexOptions :: HsLexOptions
defaultHsLexOptions = HsLexOptions 1 1 False False False False False False False False

hsIsComment :: HsToken -> Bool
hsIsComment t = hsKind t `elem` [HsLineComment, HsBlockComment]

data PositionPragma = LinePragma !Int !Text | ColumnPragma !Int
  deriving (Eq, Show)

-- | The upper-cased first word of a pragma token.
hsPragmaName :: HsToken -> Text
hsPragmaName t
  | hsKind t == HsPragma = T.toUpper (T.takeWhile (\c -> isAlphaNum c || c == '_') (T.stripStart (T.drop 3 (hsText t))))
  | otherwise = ""

-- | Decode a @LINE@ or @COLUMN@ pragma.  A @LINE@ without a file name and
-- pragmas with a malformed number are not position pragmas (GHC rejects
-- them); the checker reports them separately.
hsPositionPragma :: HsToken -> Maybe PositionPragma
hsPositionPragma t
  | hsKind t /= HsPragma = Nothing
  | otherwise =
      let body = T.strip (T.dropEnd 3 (T.drop 3 (hsText t)))
          (name, rest) = T.break isSpace body
          (num, rest') = T.span isDigit (T.stripStart rest)
          file = T.strip rest'
      in case T.toUpper name of
           "LINE" | not (T.null num), T.length file >= 2, T.head file == '"', T.last file == '"'
             -> Just (LinePragma (readInt num) (T.dropEnd 1 (T.drop 1 file)))
           "COLUMN" | not (T.null num), T.null file -> Just (ColumnPragma (readInt num))
           _ -> Nothing
  where readInt = T.foldl' (\a c -> a * 10 + digitToInt c) 0

-- | Comments, position pragmas and preprocessor lines: what GHC's parser
-- never sees as a token.
hsIsTrivia :: HsToken -> Bool
hsIsTrivia t = hsIsComment t || hsPositionPragma t /= Nothing || hsKind t == HsCppLine

-- | Decode a @\#line n "file"@ directive: the line number the next physical
-- line gets, and the file name.
hsLineDirective :: HsToken -> Maybe (Int, Text)
hsLineDirective t
  | hsKind t /= HsCppLine = Nothing
  | otherwise =
      let body = T.stripStart (T.drop 1 (hsText t))
          (num, rest) = T.span isDigit (T.stripStart (T.drop 4 body))
          file = T.strip rest
      in if "line" `T.isPrefixOf` body && not (T.null num) && T.length file >= 2 && T.head file == '"' && T.last file == '"'
           then Just (T.foldl' (\a c -> a * 10 + digitToInt c) 0 num, T.dropEnd 1 (T.drop 1 file))
           else Nothing

-- | Is this token a keyword that opens a layout block (@where@, @of@, @do@,
-- @let@, the @case@ \/ @cases@ of a @\\case@, and @mdo@ and @rec@ where the
-- options the text was lexed with make them keywords)?  The argument before
-- it is the previous token, needed for @\\case@.
hsLayoutKeyword :: Maybe HsToken -> HsToken -> Bool
hsLayoutKeyword prev t = case hsKind t of
  HsKeyword -> base `elem` ["where", "of", "do", "let", "mdo", "rec"] || (base == "case" && afterBackslash)
  HsVarId -> hsText t == "cases" && afterBackslash
  _ -> False
  where
    base = T.takeWhileEnd (/= '.') (hsText t)
    afterBackslash = case prev of
      Just p -> hsKind p == HsReservedOp && hsText p == "\\" && hsEndOffset p == hsOffset t
      Nothing -> False

-- | How an operator occurs, in GHC's terms (proposal 229).
data HsOccurrence = HsPrefixOcc | HsTightOcc | HsLooseOcc
  deriving (Eq, Ord, Show)

hsOccurrence :: HsToken -> HsOccurrence
hsOccurrence t
  | hsBeforeOpen t = if hsAfterClose t then HsTightOcc else HsPrefixOcc
  | otherwise = HsLooseOcc

-- ---------------------------------------------------------------------------
-- The lexer

data St = St
  { sInput   :: !Text
  , sLine    :: !Int
  , sCol     :: !Int
  , sPhys    :: !Int
  , sOff     :: !Int
  , sPrev    :: !Char    -- previous character, '\n' at the start
  , sPrev2   :: !Char
  , sFresh   :: !Bool    -- no token on this physical line yet
  , sNextLine :: !(Maybe Int)  -- line number the next physical line gets (after LINE)
  , sPragma  :: !Bool    -- inside a pragma whose content is lexed
  }

-- | Does the text, which starts with @{-\#@, open a pragma whose content is
-- lexed?  Returns the length of the opening.
contentPragma :: Text -> Maybe Int
contentPragma text =
  let ws = T.takeWhile isSpace (T.drop 3 text)
      word = T.takeWhile isAlpha (T.drop (3 + T.length ws) text)
  in if T.toUpper word `elem` ["SPECIALIZE", "SPECIALISE", "MINIMAL"] then Just (3 + T.length ws + T.length word) else Nothing

hsLex :: HsLexOptions -> Text -> [HsToken]
hsLex opts src = go (St src (hsStartLine opts) (hsStartCol opts) 1 0 '\n' '\n' True Nothing False)
  where
    go st = case T.uncons (sInput st) of
      Nothing -> []
      Just (c, rest)
        | c == '\n' || isSpace c || c == '\xFEFF' -> go (advance (T.singleton c) st)
        | sPragma st, "#-}" `T.isPrefixOf` sInput st -> token HsPragma "#-}" st { sPragma = False }
        | hsCpp opts, c == '#', sPrev st == '\n', cppLine rest -> token HsCppLine (cppText (sInput st)) st
        | c == '{', "-#" `T.isPrefixOf` rest -> pragma st
        | c == '{', "-" `T.isPrefixOf` rest -> token HsBlockComment (blockComment (sInput st)) st
        | c == '-', dashes st -> token HsLineComment (T.takeWhile (/= '\n') (sInput st)) st
        | hsMultiline opts, "\"\"\"" `T.isPrefixOf` sInput st -> token HsString (multilineString (sInput st)) st
        | c == '"' -> token HsString (hashed (stringLit (sInput st)) st) st
        | c == '\'' -> case charLit (sInput st) of
            Just t -> token HsChar (hashed t st) st
            Nothing -> token HsTick "'" st
        | hsThQuotes opts, c == '[', Just t <- thOpening (sInput st) -> token HsSpecial t st
        | hsThQuotes opts, c == '|', Just t <- thClosing (sInput st) -> token HsSpecial t st
        | hsUnboxed opts, "(#" `T.isPrefixOf` sInput st -> token HsSpecial "(#" st
        | hsUnboxed opts, c == '#', T.takeWhile isSymChar (sInput st) == "#", ")" `T.isPrefixOf` rest -> token HsSpecial "#)" st
        | hsQuasiQuotes opts, c == '[', Just t <- quasiQuote (sInput st) -> token HsQuasiQuote t st
        | c `elem` ("()[]{},;`" :: String) -> token HsSpecial (T.singleton c) st
        | isDigit c -> let (k, t) = number (sInput st) in token k t st
        | isIdentStart c -> let (k, t) = identifier extraKeywords (sInput st) in token k t st
        | isSymChar c -> let t = T.takeWhile isSymChar (sInput st) in token (symKind t) t st
        | otherwise -> token HsError (T.singleton c) st

    -- MagicHash: the literal with the `#` that directly follows it
    hashed t st
      | hsMagicHash opts, "#" `T.isPrefixOf` T.drop (T.length t) (sInput st) = t <> "#"
      | otherwise = t
    -- a run of two or more dashes that is the whole symbol string
    dashes st =
      let s = T.takeWhile isSymChar (sInput st)
      in T.length s >= 2 && T.all (== '-') s

    extraKeywords = [ "mdo" | hsRecursiveDo opts ] ++ [ "rec" | hsRecursiveDo opts || hsArrows opts ]
                    ++ [ "proc" | hsArrows opts ]

    pragma st =
      let (body, rest) = T.breakOn "#-}" (sInput st)
          text = if T.null rest then body else body <> "#-}"
      in case contentPragma (sInput st) of
           Just n | not (T.null rest) -> token HsPragma (T.take n (sInput st)) st { sPragma = True }
           _ -> token HsPragma text st

    token kind text st =
      let after = T.drop (T.length text) (sInput st)
          tok = HsToken
            { hsKind = kind
            , hsText = text
            , hsLine = sLine st
            , hsCol = sCol st
            , hsPhysLine = sPhys st
            , hsOffset = sOff st
            , hsEndOffset = sOff st + T.length text
            , hsFirstOnLine = sFresh st
            , hsAfterClose = closing (sPrev st) (sPrev2 st)
            , hsBeforeOpen = opening after
            }
          st1 = advance text st
          trivia = hsIsTrivia tok
          st2 = st1 { sFresh = sFresh st1 && (trivia || T.any (== '\n') text) }
          st3 = case hsPositionPragma tok of
            Just (ColumnPragma n) -> st2 { sCol = n }
            Just (LinePragma n _) -> st2 { sLine = n - 1, sNextLine = Just n }
            Nothing -> case hsLineDirective tok of
              Just (n, _) -> st2 { sNextLine = Just n }
              Nothing -> st2
      in tok : go st3

    advance text st = T.foldl' step st { sInput = T.drop (T.length text) (sInput st) } text
      where
        step s ch =
          let s' = s { sOff = sOff s + 1, sPrev2 = sPrev s, sPrev = ch }
          in case ch of
               '\n' -> s' { sLine = maybe (sLine s + 1) id (sNextLine s), sNextLine = Nothing
                          , sCol = 1, sPhys = sPhys s + 1, sFresh = True }
               '\t' -> s' { sCol = ((sCol s - 1) `div` 8 + 1) * 8 + 1 }
               _ -> s' { sCol = sCol s + 1 }

-- GHC's precededByClosingToken: looks at the previous character only.
closing :: Char -> Char -> Bool
closing c before = case c of
  '}' -> before /= '-'
  ')' -> True
  ']' -> True
  '"' -> True
  '\'' -> True
  '_' -> True
  _ -> isAlphaNum c

-- GHC's followedByOpeningToken.
opening :: Text -> Bool
opening t = case T.uncons t of
  Nothing -> False
  Just (c, rest) -> case c of
    '{' -> not ("-" `T.isPrefixOf` rest)
    '(' -> True
    '[' -> True
    '"' -> True
    '\'' -> True
    '_' -> True
    _ -> isAlphaNum c

reservedOps :: [Text]
reservedOps = ["..", ":", "::", "=", "\\", "|", "<-", "->", "@", "~", "=>"]

keywords :: [Text]
keywords =
  [ "case", "class", "data", "default", "deriving", "do", "else", "foreign", "if", "import", "in"
  , "infix", "infixl", "infixr", "instance", "let", "module", "newtype", "of", "then", "type", "where" ]

symKind :: Text -> HsTokenKind
symKind t
  | t `elem` reservedOps = HsReservedOp
  | T.head t == ':' = HsConSym
  | otherwise = HsVarSym

-- An identifier, possibly qualified; a qualifier may also be followed by an
-- operator (@M.+@) or by @do@ (@M.do@).  @extra@: the words that the
-- extensions in force reserve.
identifier :: [Text] -> Text -> (HsTokenKind, Text)
identifier extra input =
  let word = T.takeWhile isIdentChar input
      hashes = T.takeWhile (== '#') (T.drop (T.length word) input)
      rest = T.drop (T.length word) input
      upper = isUpper (T.head word)
  in case T.uncons rest of
       Just ('.', r) | upper, Just (c, _) <- T.uncons r, isIdentStart c ->
         let (k, t) = identifier extra r in (k, word <> "." <> t)
       Just ('.', r) | upper, Just (c, _) <- T.uncons r, isSymChar c ->
         let s = T.takeWhile isSymChar r
         in (if T.head s == ':' then HsConSym else HsVarSym, word <> "." <> s)
       _ | upper -> (HsConId, word <> hashes)
         | word `elem` keywords || word `elem` extra || word == "_" -> (HsKeyword, word)
         | otherwise -> (HsVarId, word <> hashes)

number :: Text -> (HsTokenKind, Text)
number input =
  let (whole, r1) = T.span (\c -> isAlphaNum c || c == '_') input
      hex = "0x" `T.isPrefixOf` T.toLower whole
      expDigit c = isDigit c || c == '_'
      -- an exponent swallowed by the span above, with its sign: 1e-3, 0xAp-1
      expSign = case T.unsnoc whole of
        Just (_, e) | if hex then e `elem` ['p', 'P'] else e `elem` ['e', 'E']
                    , Just (s, r) <- T.uncons r1, s `elem` ['+', '-']
                    , Just (d, _) <- T.uncons r, isDigit d ->
          let ds = T.takeWhile expDigit r in Just (T.cons s ds)
        _ -> Nothing
      frac = case T.uncons r1 of
        Just ('.', r) | Just (d, _) <- T.uncons r, isDigit d || (hex && isHexDigit d) ->
          let body = T.takeWhile (\c -> isAlphaNum c || c == '_') r
              after = T.drop (T.length body) r
              sign = case (T.unsnoc body, T.uncons after) of
                (Just (_, e), Just (s, r')) | e `elem` ['e', 'E', 'p', 'P'], s `elem` ['+', '-']
                                            , Just (d', _) <- T.uncons r', isDigit d' ->
                  T.cons s (T.takeWhile expDigit r')
                _ -> ""
          in Just ("." <> body <> sign)
        _ -> Nothing
      text = whole <> maybe "" id expSign <> maybe "" id (if expSign == Nothing then frac else Nothing)
      hashes = T.takeWhile (== '#') (T.drop (T.length text) input)
      floating = frac /= Nothing || expSign /= Nothing
        || (not hex && T.any (`elem` ['e', 'E']) whole) || (hex && T.any (`elem` ['p', 'P']) whole)
  in (if floating then HsFloat else HsInteger, text <> hashes)

-- A string literal with its escapes and string gaps; an unterminated one ends
-- at the end of its line.
stringLit :: Text -> Text
stringLit input = T.take (1 + go (T.drop 1 input)) input
  where
    go t = case T.uncons t of
      Nothing -> 0
      Just ('"', _) -> 1
      Just ('\n', _) -> 0
      Just ('\\', r) -> case T.uncons r of
        Just (c, r')
          | isSpace c ->
              -- a string gap: whitespace up to the next backslash
              let gap = T.takeWhile isSpace r
                  after = T.drop (T.length gap) r
              in case T.uncons after of
                   Just ('\\', r'') -> 1 + T.length gap + 1 + go r''
                   _ -> 1 + T.length gap + go after
          | otherwise -> 2 + go r'
        Nothing -> 1
      Just (_, r) -> 1 + go r

-- A character literal, or Nothing for a tick.
charLit :: Text -> Maybe Text
charLit input = case T.unpack (T.take 3 input) of
  ['\'', '\\', _] ->
    let body = T.takeWhile (\c -> c /= '\'' && c /= '\n') (T.drop 3 input)
        after = T.drop (3 + T.length body) input
    in if "'" `T.isPrefixOf` after then Just (T.take (4 + T.length body) input)
       else if T.take 4 input == "'\\''" then Just (T.take 4 input) else Nothing
  ['\'', c, '\''] | c /= '\'' && c /= '\n' -> Just (T.take 3 input)
  _ -> Nothing

-- A nested block comment; an unterminated one runs to the end of the text.
blockComment :: Text -> Text
blockComment input = T.take (go (0 :: Int) 0 input) input
  where
    go depth n t
      | "{-" `T.isPrefixOf` t = go (depth + 1) (n + 2) (T.drop 2 t)
      | "-}" `T.isPrefixOf` t = if depth == 1 then n + 2 else go (depth - 1) (n + 2) (T.drop 2 t)
      | otherwise = case T.uncons t of
          Nothing -> n
          Just (_, r) -> go depth (n + 1) r

-- The opening and the closing brackets of Template Haskell quotations.
thOpening, thClosing :: Text -> Maybe Text
thOpening input = case filter (`T.isPrefixOf` input) ["[||", "[|", "[e||", "[e|", "[d|", "[t|", "[p|"] of
  (t : _) -> Just t
  [] -> Nothing
thClosing input =
  let run = T.takeWhile isSymChar input
  in if run `elem` ["|", "||"] && "]" `T.isPrefixOf` T.drop (T.length run) input then Just (run <> "]") else Nothing

-- A multiline string: up to the next unescaped triple quote.
multilineString :: Text -> Text
multilineString input = T.take (go 3 (T.drop 3 input)) input
  where
    go :: Int -> Text -> Int
    go n t
      | "\"\"\"" `T.isPrefixOf` t = n + 3
      | otherwise = case T.uncons t of
          Nothing -> n
          Just ('\\', r) | Just (_, r') <- T.uncons r -> go (n + 2) r'
          Just (_, r) -> go (n + 1) r

quasiQuote :: Text -> Maybe Text
quasiQuote input =
  let name = T.takeWhile (\c -> isIdentChar c || c == '.') (T.drop 1 input)
      afterName = T.drop (1 + T.length name) input
  in if not (T.null name) && isIdentStart (T.head name) && "|" `T.isPrefixOf` afterName
       then let (body, rest) = T.breakOn "|]" afterName
            in if T.null rest then Nothing else Just (T.take (1 + T.length name + T.length body + 2) input)
       else Nothing

cppDirectives :: [Text]
cppDirectives = T.words "if ifdef ifndef elif else endif define undef include error warning line pragma"

cppLine :: Text -> Bool
cppLine rest =
  let word = T.takeWhile isAlpha (T.dropWhile (\c -> c == ' ' || c == '\t') rest)
  in word `elem` cppDirectives

-- The directive with its backslash continuations, without the final newline.
cppText :: Text -> Text
cppText input = T.take (go 0 input) input
  where
    go n t =
      let line = T.takeWhile (/= '\n') t
          len = T.length line
      in if "\\" `T.isSuffixOf` line && T.length t > len
           then go (n + len + 1) (T.drop (len + 1) t)
           else n + len
