-- |
-- Module      : Curly.Lexer
-- Description : Lexer, bracket stack and prescan
--
-- One pass over the source text that produces the token array the parser
-- works on.  It implements:
--
-- * comments, identifiers and keywords, literals, escaped names in
--   backticks, quasi-quotes and the quotation brackets of Template Haskell;
-- * the whitespace flags and the prefix \/ tight \/ loose classification of
--   the sensitive symbols;
-- * @TIGHT_LT@ \/ @CLOSE_ANGLE@ and the spread token;
-- * the bracket stack with mismatch recovery, the @LAM@ \/ @COND@ marks;
-- * automatic semicolons, rules N1–N3 including the transparent evaluation of
--   angle brackets, and the statement @i++@, the one line that ends with an
--   operator;
-- * the @?@ that touches an operand ('TkBindMark'), which is no operator: a
--   line can end with it.
--
-- How a file is split into tokens does not depend on any extension.
--
-- The lexer never fails: lexical errors become diagnostics, and the offending
-- text is kept either as a token or as 'TrInvalid' trivia, so the result is
-- always lossless ('tokensSource' of the result equals the input).
--
-- Rule identifiers reported here:
--
-- [@lex/dash-comment@]            @-- text@ or @--x@
-- [@lex/dash-operator@]           @x--1@
-- [@lex/slash-operator@]          @//~@ and friends
-- [@lex/unterminated-comment@]    @/*@ without @*/@
-- [@lex/unterminated-string@]     string literal without closing quote
-- [@lex/unterminated-pragma@]     @{-\#@ without @\#-}@
-- [@lex/unterminated-quasi-quote@] @[name|@ without @|]@
-- [@lex/bad-backtick@]            malformed backtick token
-- [@lex/unexpected-character@]    a character that cannot start a token
-- [@lex/reserved-identifier@]     @curly'x@, @Curly.x@
-- [@lex/qualified-keyword@]       @M.do@
-- [@lex/unclosed-bracket@]        @(@, @[@ or @{@ without its closer
-- [@lex/unmatched-bracket@]       @)@, @]@ or @}@ without its opener
-- [@lex/not-equal@]               @/=@
-- [@lex/double-colon@]            @::@
-- [@lex/cpp-directive@]           a preprocessor directive
-- [@lex/raw-block@]               @[hs| ... |]@
-- [@lex/unicode-syntax@]          @→@, @∀@ and the other reserved symbols of UnicodeSyntax
-- [@lex/doc-comment-form@]        (warning) @\/\/^@ and @\/** *\/@
-- [@lex/gt-operator-in-type-args@] (warning) @F\<a >= b>@
-- [@lex/tab@]                     (warning) tab outside a string
module Curly.Lexer
  ( LexResult (..)
  , lexSource
  , isSymChar
  , isIdentStart
  , isIdentChar
  ) where

import Data.Array (Array, listArray, (!))
import Data.Char
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Diagnostic
import Curly.Position
import Curly.StringLit (isMultiline)
import Curly.Token

data LexResult = LexResult
  { lexTokens      :: Array Int Token  -- ^ ends with exactly one 'TkEOF'
  , lexDiagnostics :: [Diagnostic]     -- ^ in source order
  }

-- ---------------------------------------------------------------------------
-- Character classes

-- | Symbol characters: the Haskell set plus Unicode symbols and
-- punctuation, as in GHC.
isSymChar :: Char -> Bool
isSymChar c
  | isAscii c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)
  | otherwise = case generalCategory c of
      MathSymbol           -> True
      CurrencySymbol       -> True
      ModifierSymbol       -> True
      OtherSymbol          -> True
      DashPunctuation      -> True
      OtherPunctuation     -> True
      ConnectorPunctuation -> True
      _                    -> False

isIdentStart :: Char -> Bool
isIdentStart c = isAlpha c || c == '_'

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\''

-- Horizontal whitespace (everything 'isSpace' except the newline, plus a BOM).
isHSpace :: Char -> Bool
isHSpace c = c /= '\n' && (isSpace c || c == '\xFEFF')

-- Can the text directly after a symbol open an operand?  After maximal
-- munch the next character is never a symbol character, so the set of
-- opening tokens reduces to a character test.  A pragma counts as whitespace.
opensOperand :: Text -> Bool
opensOperand t = case T.uncons t of
  Nothing -> False
  Just (c, _)
    | "{-#" `T.isPrefixOf` t -> False
    | otherwise -> isAlphaNum c || c `elem` ("_\"'([{`" :: String)

-- Closing tokens: after one of these a symbol is not a prefix occurrence.
isClosingToken :: Token -> Bool
isClosingToken t = case tokKind t of
  TkVarId -> True; TkConId -> True; TkQVarId -> True; TkQConId -> True
  TkKeyword -> True; TkUnderscore -> True
  TkInteger -> True; TkFloat -> True; TkChar -> True; TkString -> True; TkStrClose -> True
  TkCloseParen -> True; TkCloseBracket -> True; TkCloseBrace -> True; TkCloseAngle -> True
  TkBacktick -> True
  TkQuasiQuote -> True; TkThClose -> True
  TkBindMark -> True
  _ -> False

-- Tokens that end an operand: a @?@ that touches one of them takes the
-- result of the action in front of it.  A keyword does not.
endsOperand :: Token -> Bool
endsOperand t = case tokKind t of
  TkVarId -> True; TkConId -> True; TkQVarId -> True; TkQConId -> True
  TkInteger -> True; TkFloat -> True; TkChar -> True; TkString -> True; TkStrClose -> True
  TkCloseParen -> True; TkCloseBracket -> True; TkCloseBrace -> True; TkCloseAngle -> True
  TkBacktick -> not (backtickIsOperator (tokText t))
  TkQuasiQuote -> True
  TkBindMark -> True
  _ -> False

-- Tokens after which a tight @<@ is a generic open bracket.
allowsTightLt :: Token -> Bool
allowsTightLt t = case tokKind t of
  TkVarId -> True; TkConId -> True; TkQVarId -> True; TkQConId -> True; TkUnderscore -> True
  TkInteger -> True; TkFloat -> True; TkChar -> True; TkString -> True
  TkBacktick -> True; TkKeyword -> tokText t == "forall"
  TkCloseParen -> True; TkCloseBracket -> True; TkCloseAngle -> True
  _ -> False

sensitiveSymbols :: [Text]
sensitiveSymbols = ["-", "!", "@", ".", "$"]

reservedOps :: [Text]
reservedOps = ["=", ":", "|", "<-", "->", "=>", "@", "\\", ".."]

-- The symbols GHC reads as reserved ones under @UnicodeSyntax@, with what
-- they stand for in curly.
unicodeSyntax :: [(Text, Text)]
unicodeSyntax =
  [ ("\8759", "`:` (Haskell's `::`)"), ("\8658", "`=>`"), ("\8594", "`->`"), ("\8592", "`in` in a loop and `= …?` for the result of an action")
  , ("\8704", "`forall`"), ("\9733", "the kind `Type`")
  , ("\10521", "`-<`"), ("\10522", "`>-`"), ("\10523", "`-<<`"), ("\10524", "`>>-`") ]

-- N1: keywords that cannot occur inside a type argument list.
declKeywords :: [Text]
declKeywords = ["fn", "let", "data", "newtype", "type", "class", "instance", "import"]

-- ---------------------------------------------------------------------------
-- State

data Open = Open
  { oKind     :: !TokenKind  -- TkOpenParen, TkOpenBracket, TkOpenBrace, TkTightLt or TkThOpen
  , oIndex    :: !Int
  , oCond     :: !Bool       -- a '(' preceded by 'if' or 'match'
  , oSpan     :: !Span
  , oText     :: !Text       -- the spelling of the opener, for messages
  }

data LS = LS
  { lsInput        :: !Text
  , lsPos          :: !Pos
  , lsToks         :: [Token]      -- reversed
  , lsCount        :: !Int
  , lsStack        :: [Open]
  , lsTrivia       :: [Trivia]     -- reversed; trivia since the last token
  , lsWs           :: !Bool        -- whitespace, newline or comment since the last token
  , lsNl           :: !Bool        -- newline since the last token
  , lsFixity       :: !Bool        -- inside a fixity declaration (N2)
  , lsPrev         :: !(Maybe Token)  -- the last real (non-automatic) token
  , lsMatch        :: !(IM.IntMap Int)
  , lsMismatch     :: !IS.IntSet
  , lsCondClose    :: !IS.IntSet
  , lsDiags        :: [Diagnostic] -- reversed
  , lsTabWarned    :: !Bool
  }

addDiag :: Diagnostic -> LS -> LS
addDiag d st = st { lsDiags = d : lsDiags st }

spanOfLen :: LS -> Int -> Span
spanOfLen st n = Span (lsPos st) (advanceText (T.take n (lsInput st)) (lsPos st))

-- ---------------------------------------------------------------------------
-- Driver

-- | Lex a whole source file.
lexSource :: Text -> LexResult
lexSource src = finish (run st0)
  where
    st0 = LS { lsInput = src, lsPos = startPos, lsToks = [], lsCount = 0, lsStack = []
             , lsTrivia = [], lsWs = True, lsNl = True, lsFixity = False
             , lsPrev = Nothing
             , lsMatch = IM.empty, lsMismatch = IS.empty, lsCondClose = IS.empty
             , lsDiags = [], lsTabWarned = False }
    run st | T.null (lsInput st) = st
           | otherwise = run (step st)

step :: LS -> LS
step st = case T.uncons inp of
  Nothing -> st
  Just (c, _)
    | c == '\n' -> (trivia TrNewline 1 st) { lsNl = True }
    | isHSpace c -> whitespace st
    | "{-#" `T.isPrefixOf` inp -> pragma st
    | c == '#', posCol (lsPos st) == 1, Just n <- cppDirectiveLength inp ->
        (trivia TrInvalid n) (addDiag (mkError "lex/cpp-directive" (spanOfLen st n)
          "curly has no preprocessor: put the code that differs between versions into a Haskell module of the same package, or choose between two modules in the .cabal file (`if impl(ghc >= 9.8)`)") st)
    | c == '[', Just n <- thOpeningLength inp -> emitTok TkThOpen n st
    | c == '[', Just n <- quasiOpeningLength inp -> quasiQuote n st
    | isSymChar c -> symbol st
    | isIdentStart c -> identifier st
    | isDigit c -> number st
    | c == '"' -> let quotes = if "\"\"\"" `T.isPrefixOf` inp then "\"\"\"" else "\""
                  in stringPart quotes (TkString, TkStrOpen) (T.length quotes) st
    | c == '\'' -> tickOrChar st
    | c == '`' -> backtick st
    | c == '(' -> emitTok TkOpenParen 1 st
    | c == ')' -> emitTok TkCloseParen 1 st
    | c == '[' -> emitTok TkOpenBracket 1 st
    | c == ']' -> emitTok TkCloseBracket 1 st
    | c == '{' -> emitTok TkOpenBrace 1 st
    | c == '}', Just quotes <- interpolation st -> stringPart quotes (TkStrClose, TkStrMid) 1 st
    | c == '}' -> emitTok TkCloseBrace 1 st
    | c == ',' -> emitTok TkComma 1 st
    | c == ';' -> emitTok TkSemi 1 st
    | otherwise ->
        emitTok TkError 1 $ addDiag
          (mkError "lex/unexpected-character" (spanOfLen st 1)
             ("this character cannot appear here: " <> T.pack (show c))) st
  where inp = lsInput st

-- Record @n@ characters as trivia.
trivia :: TriviaKind -> Int -> LS -> LS
trivia kind n st =
  let (text, rest) = T.splitAt n (lsInput st)
      end = advanceText text (lsPos st)
  in st { lsInput = rest, lsPos = end, lsWs = True
        , lsTrivia = Trivia kind text (Span (lsPos st) end) : lsTrivia st }

whitespace :: LS -> LS
whitespace st =
  let ws = T.takeWhile isHSpace (lsInput st)
      st1 | not (lsTabWarned st), Just i <- T.findIndex (== '\t') ws =
              let p = advanceText (T.take i ws) (lsPos st)
              in (addDiag (mkWarning "lex/tab" (Span p (advanceChar '\t' p))
                    "tab character outside a string; columns are computed with a tab advancing to the next 8k+1 column, so spaces are recommended instead (reported only once per file)") st)
                   { lsTabWarned = True }
          | otherwise = st
  in trivia TrWhitespace (T.length ws) st1

-- ---------------------------------------------------------------------------
-- Symbols and comments

symbol :: LS -> LS
symbol st
  -- The stack top is an angle bracket: cut one '>' and relex the rest.
  | topIsAngle st, T.head s == '>' =
      let st1 | len > 1, lsWs st = addDiag (mkWarning "lex/gt-operator-in-type-args" (spanOfLen st len)
                  ("`" <> s <> "` inside a type argument list is split into the closing bracket `>` and `" <> T.drop 1 s
                   <> "`; a type operator starting with `>` inside an argument list needs parentheses, e.g. `F<(a " <> s <> " b)>`")) st
              | otherwise = st
      in emitTok TkCloseAngle 1 st1
  -- `f(x)?`: the result of the action.  `f(x)?.x` is a field of that result,
  -- so one character is cut there; every other run of symbols that starts
  -- with `?` stays the operator it was.
  | marks, s == "?" || s == "?." && startsField after = emitTok TkBindMark 1 st
  -- After an opening bracket or a comma, "..." is the spread token.
  | Just p <- lsPrev st, tokKind p `elem` [TkOpenBrace, TkOpenBracket, TkComma], "..." `T.isPrefixOf` s = emitTok TkSpread 3 st
  -- comments
  -- `(//)`: the operator was meant.  It is read as one, so that this is
  -- the only error: as a comment it would hide the `)`.
  | len == 2, s == "//", not (lsWs st), Just p <- lsPrev st, tokKind p == TkOpenParen, ")" `T.isPrefixOf` T.drop 2 (lsInput st) =
      emitTok TkVarSym len $ addDiag (mkError "lex/slash-operator" (spanOfLen st len)
        "`//` starts a comment: the operator `//` is written between backticks, `` (`//`) `` and `` a `//` b ``") st
  | len >= 2, T.all (== '/') s = lineComment (if len == 3 then TrDocLine else TrLineComment) st
  | s == "//^" = lineComment TrLineComment $ addDiag (mkWarning "lex/doc-comment-form" (spanOfLen st len)
        "a documentation comment is written `///` in front of what it documents; `//^` is an ordinary comment") st
  | "/*" `T.isPrefixOf` s = blockComment st
  | "//" `T.isPrefixOf` s =
      lineComment TrInvalid $ addDiag (mkError "lex/slash-operator" (spanOfLen st len)
        ("`" <> s <> "`, which starts with `//`, is neither a comment nor an operator: for a comment leave a space after `//`; to use the operator `"
         <> s <> "` write `` `" <> s <> "` ``")) st
  -- A run of '-' of length >= 2
  | len >= 2, T.all (== '-') s =
      if lsWs st
        then lineComment TrInvalid $ addDiag (mkError "lex/dash-comment" (spanOfLen st len)
               "`--` is not a comment in curly: comments use `//`; write double negation as `-(-x)`") st
        else emitTok TkVarSym len $ addDiag (mkError "lex/dash-operator" (spanOfLen st len)
               (if s == "--" && decrement
                  then "there is no `--` that takes one from a variable: write `i = i - 1`"
                  else "`" <> s <> "` is not an operator (emitted as is, GHC would take it for a comment); to subtract a negative number write `a - -x`")) st
  | s == "<", not (lsWs st), maybe False allowsTightLt (lsPrev st) = emitTok TkTightLt 1 st
  | s == "|", "]" `T.isPrefixOf` after, inQuotation st = emitTok TkThClose 2 st
  | s == "$", "(" `T.isPrefixOf` after = emitTok TkSplice 1 st
  | s == "/=" = emitTok TkVarSym len $ addDiag (mkError "lex/not-equal" (spanOfLen st len)
        "not equal is written `!=`") st
  | s == "::" = emitTok TkConSym len $ addDiag (mkError "lex/double-colon" (spanOfLen st len)
        "`::` is not used: a type annotation is written with one colon, `x: T`, and a list with a first element `[x, ...xs]`") st
  | Just ascii <- lookup s unicodeSyntax =
      emitTok TkVarSym len $ addDiag (mkError "lex/unicode-syntax" (spanOfLen st len)
        ("`" <> s <> "` is the `UnicodeSyntax` spelling of " <> ascii <> "; write the ASCII spelling")) st
  | s `elem` reservedOps = emitTok TkReservedOp len st
  | T.head s == ':' = emitTok TkConSym len st
  | otherwise = emitTok TkVarSym len st
  where
    run = T.takeWhile isSymChar (lsInput st)
    s = run
    len = T.length s
    after = T.drop len (lsInput st)
    marks = not (lsWs st) && maybe False endsOperand (lsPrev st)
    startsField t = maybe False (\(c, _) -> isIdentStart c && not (isUpper c)) (T.uncons t)
    -- `i--` at the end of a statement
    decrement = maybe False ((== TkVarId) . tokKind) (lsPrev st)
      && maybe True ((`elem` ("};)\n\r" :: String)) . fst) (T.uncons (T.dropWhile isHSpace after))

-- Is a quotation bracket open?
inQuotation :: LS -> Bool
inQuotation st = any ((== TkThOpen) . oKind) (lsStack st)

topIsAngle :: LS -> Bool
topIsAngle st = case lsStack st of
  (o : _) -> oKind o == TkTightLt
  [] -> False

lineComment :: TriviaKind -> LS -> LS
lineComment kind st = trivia kind (T.length (T.takeWhile (/= '\n') (lsInput st))) st

blockComment :: LS -> LS
blockComment st =
  let inp = lsInput st
      (n, closed) = blockCommentLength inp
      text = T.take n inp
      docForm = "/**" `T.isPrefixOf` text && T.take 1 (T.drop 3 text) `notElem` ["/", "*"]
      st0 | docForm = addDiag (mkWarning "lex/doc-comment-form" (spanOfLen st 3)
                        "a documentation comment is written `///`; `/** */` is an ordinary comment") st
          | otherwise = st
      st1 | closed = st0
          | otherwise = addDiag (mkError "lex/unterminated-comment" (spanOfLen st 2)
                          "block comment `/*` has no matching `*/`") st0
      st2 = trivia TrBlockComment n st1
  in st2 { lsNl = lsNl st2 || T.any (== '\n') text }

-- Length of a nested block comment starting at "/*", and whether it is closed.
blockCommentLength :: Text -> (Int, Bool)
blockCommentLength t0 = go (1 :: Int) 2 (T.drop 2 t0)
  where
    go 0 !n _ = (n, True)
    go d !n t
      | "*/" `T.isPrefixOf` t = go (d - 1) (n + 2) (T.drop 2 t)
      | "/*" `T.isPrefixOf` t = go (d + 1) (n + 2) (T.drop 2 t)
      | otherwise = case T.uncons t of
          Nothing -> (n, False)
          Just (_, r) -> go d (n + 1) r

-- ---------------------------------------------------------------------------
-- Pragmas

pragma :: LS -> LS
pragma st
  | T.null rest =
      emitTok TkPragma (T.length inp) $
        addDiag (mkError "lex/unterminated-pragma" (spanOfLen st 3) "pragma `{-#` has no matching `#-}`") st
  | otherwise = emitTok TkPragma (T.length body + 6) st
  where
    inp = lsInput st
    (body, rest) = T.breakOn "#-}" (T.drop 3 inp)

-- ---------------------------------------------------------------------------
-- Quasi-quotes, Template Haskell brackets, preprocessor directives

-- @[|@ and @[t|@, and the forms the parser refuses: @[||@, @[e|@, @[d|@, @[p|@
thOpeningLength :: Text -> Maybe Int
thOpeningLength t
  | "[||" `T.isPrefixOf` t = Just 3
  | "[|" `T.isPrefixOf` t = Just 2
  | any (`T.isPrefixOf` t) ["[e|", "[d|", "[t|", "[p|"] = Just 3
  | otherwise = Nothing

-- @[name|@ with a possibly qualified variable name: the length of the opening.
quasiOpeningLength :: Text -> Maybe Int
quasiOpeningLength t = case T.uncons (T.drop 1 t) of
  Just (c, _) | isIdentStart c ->
    let (kind, n) = scanIdent (T.drop 1 t)
        word = T.take n (T.drop 1 t)
        isVar = kind == TkQVarId || (kind `elem` [TkVarId, TkKeyword] && word `notElem` haskellReserved)
    in if isVar && T.take 1 (T.drop (1 + n) t) == "|" then Just (n + 2) else Nothing
  _ -> Nothing
  where
    haskellReserved = T.words "case class data default deriving do else foreign if import in infix infixl infixr instance let module newtype of then type where"

quasiQuote :: Int -> LS -> LS
quasiQuote openLen st =
  let inp = lsInput st
      (body, rest) = T.breakOn "|]" (T.drop openLen inp)
      st1 | T.take openLen inp == "[hs|" = addDiag (mkError "lex/raw-block" (spanOfLen st openLen)
              "curly has no blocks of raw Haskell: put the code into a Haskell module of the same package and import it") st
          | otherwise = st
  in if T.null rest
       then emitTok TkQuasiQuote (T.length inp) $
              addDiag (mkError "lex/unterminated-quasi-quote" (spanOfLen st openLen)
                ("`" <> T.take openLen inp <> "` opens a quasi-quote, which has no matching `|]`; in a list comprehension leave a space before the `|`: `[x | let x in xs]`")) st
       else emitTok TkQuasiQuote (openLen + T.length body + 2) st1

cppWords :: [Text]
cppWords = T.words "if ifdef ifndef elif else endif define undef include error warning line pragma"

-- A directive line: @#@, blanks, a directive word.  The length runs to the
-- end of the line, over lines that end in a backslash.
cppDirectiveLength :: Text -> Maybe Int
cppDirectiveLength t =
  let afterHash = T.dropWhile (\c -> c == ' ' || c == '\t') (T.drop 1 t)
      word = T.takeWhile isAlpha afterHash
      ends = maybe True (not . isIdentChar . fst) (T.uncons (T.drop (T.length word) afterHash))
  in if word `elem` cppWords && ends then Just (lineLen 0 t) else Nothing
  where
    lineLen !n r =
      let l = T.takeWhile (/= '\n') r
          k = T.length l
          body = T.dropWhileEnd (== '\r') l
      in if "\\" `T.isSuffixOf` body && k < T.length r then lineLen (n + k + 1) (T.drop (k + 1) r) else n + k

-- ---------------------------------------------------------------------------
-- Identifiers, numbers, strings, characters, backticks

identifier :: LS -> LS
identifier st =
  let (kind, n) = scanIdent (lsInput st)
      text = T.take n (lsInput st)
      qualified = kind `elem` [TkQVarId, TkQConId, TkQVarSym, TkQConSym]
      st1 | not qualified, any (`T.isPrefixOf` text) ["curly'", "_curly'"] =
              addDiag (mkError "lex/reserved-identifier" (spanOfLen st n)
                "names that start with `curly'` are reserved for the translation; choose another name") st
          | not qualified, "Curly'" `T.isPrefixOf` text =
              addDiag (mkError "lex/reserved-identifier" (spanOfLen st n)
                "names that start with `Curly'` are reserved for the translation; choose another name") st
          | qualified, "Curly." `T.isPrefixOf` text =
              addDiag (mkError "lex/reserved-identifier" (spanOfLen st n)
                "the qualifier `Curly` is reserved for the translation; import the module under another name") st
          | kind == TkQVarId, T.takeWhileEnd (/= '.') text `elem` hardKeywords =
              addDiag (mkError "lex/qualified-keyword" (spanOfLen st n)
                ("`" <> T.takeWhileEnd (/= '.') text <> "` is a keyword and cannot be qualified (qualified `do` blocks are not available)")) st
          | kind == TkQVarSym, ".!=" `T.isSuffixOf` text = st
          | kind == TkQVarSym, "./=" `T.isSuffixOf` text =
              addDiag (mkError "lex/not-equal" (spanOfLen st n) "not equal is written `!=`") st
          | otherwise = st
  in emitTok kind n st1

-- One identifier, possibly qualified (@M.foo@, @M.Con@, @M.+@ are single tokens).
scanIdent :: Text -> (TokenKind, Int)
scanIdent = go False 0
  where
    go qual !n t =
      let comp = T.takeWhile isIdentChar t
          rest = T.drop (T.length comp) t
          n' = n + T.length comp
          upper = maybe False (isUpper . fst) (T.uncons comp)
      in case T.uncons rest of
           Just ('.', afterDot) | upper, Just (d, _) <- T.uncons afterDot ->
             if isIdentStart d then go True (n' + 1) afterDot
             else if isSymChar d then
               let op = T.takeWhile isSymChar afterDot
               in (if T.head op == ':' then TkQConSym else TkQVarSym, n' + 1 + T.length op)
             else final qual upper comp n'
           _ -> final qual upper comp n'
    final qual upper comp n
      | upper = (if qual then TkQConId else TkConId, n)
      | qual = (TkQVarId, n)
      | comp == "_" = (TkUnderscore, n)
      | comp `elem` hardKeywords = (TkKeyword, n)
      | otherwise = (TkVarId, n)

number :: LS -> LS
number st = let (kind, n) = scanNumber (lsInput st) in emitTok kind n st

scanNumber :: Text -> (TokenKind, Int)
scanNumber t = case T.unpack (T.take 2 t) of
  ['0', x] | x `elem` ("xX" :: String), hasDigit isHexDigit 2 -> hexNumber
           | x `elem` ("oO" :: String), hasDigit isOctDigit 2 -> (TkInteger, 2 + digits isOctDigit (T.drop 2 t))
           | x `elem` ("bB" :: String), hasDigit (`elem` ("01" :: String)) 2 ->
               (TkInteger, 2 + digits (`elem` ("01" :: String)) (T.drop 2 t))
  _ -> decimal
  where
    digits p = T.length . T.takeWhile (\c -> p c || c == '_')
    hasDigit p k = maybe False (p . fst) (T.uncons (T.dropWhile (== '_') (T.drop k t)))
    fraction p k = case T.unpack (T.take 2 (T.drop k t)) of
      ['.', d] | p d -> Just (k + 1 + digits p (T.drop (k + 1) t))
      _ -> Nothing
    exponentAt marks k =
      let r = T.drop k t
      in case T.unpack (T.take 3 r) of
           (e : d : _) | e `elem` marks, isDigit d -> Just (k + 1 + digits isDigit (T.drop 1 r))
           (e : sg : d : _) | e `elem` marks, sg `elem` ("+-" :: String), isDigit d ->
             Just (k + 2 + digits isDigit (T.drop 2 r))
           _ -> Nothing
    hexNumber =
      let n1 = 2 + digits isHexDigit (T.drop 2 t)
          n2 = fromMaybe n1 (fraction isHexDigit n1)
      in case exponentAt ("pP" :: String) n2 of
           Just n3 -> (TkFloat, n3)                     -- HexFloatLiterals
           Nothing -> (TkInteger, n1)
    decimal =
      let n1 = digits isDigit t
          n2 = fraction isDigit n1
          n3 = exponentAt ("eE" :: String) (fromMaybe n1 n2)
      in case (n2, n3) of
           (_, Just n) -> (TkFloat, n)
           (Just n, Nothing) -> (TkFloat, n)
           _ -> (TkInteger, n1)

-- The quotes of the string literal whose @${@ or @#{@ the next @}@ closes.
interpolation :: LS -> Maybe Text
interpolation st = case dropWhile ((`notElem` [TkOpenBrace, TkStrOpen]) . oKind) (lsStack st) of
  (o : _) | oKind o == TkStrOpen -> Just (if isMultiline (oText o) then "\"\"\"" else "\"")
  _ -> Nothing

-- A string literal up to its end or to the next @${@ or @#{@, after the
-- opening quotes or the @}@, which are @start@ characters.  The kinds are
-- the ones for either end; the two forms of insertion differ in the text of
-- the token, which ends with the opener.
stringPart :: Text -> (TokenKind, TokenKind) -> Int -> LS -> LS
stringPart quotes (whole, part) start st0 = go st0 start (T.drop start (lsInput st0))
  where
    st = st0
    long = isMultiline quotes
    outOfString s
      | whole == TkString, Just "\"" <- interpolation s
      , (above, o : rest) <- break ((== TkStrOpen) . oKind) (lsStack s) =
          foldr reportUnclosed (s { lsStack = rest }) (o : filter ((/= TkTightLt) . oKind) above)
      | otherwise = s
    -- inside of a `${`, the quotes most likely were the end of the string around it
    unterminated s n = emitTok whole n $ outOfString $
      addDiag (mkError "lex/unterminated-string" (spanOfLen st start) ("string literal has no closing `" <> quotes <> "`")) s
    -- a `\` at the end of a line of a string over several lines: the
    -- string goes on, so that its end is still found
    openGap s n =
      let at = advanceText (T.take n (lsInput st)) (lsPos st)
      in addDiag (mkError "lex/string-gap" (Span at (advanceChar '\\' at))
           "a `\\` at the end of a line starts a gap, which the next `\\` ends: the line break and the spaces between the two are left out of the string. This one has no second `\\`; a backslash itself is written `\\\\`") s
    go s !n t = case T.uncons t of
      Nothing -> unterminated s n
      Just ('"', _) | quotes `T.isPrefixOf` t -> emitTok whole (n + T.length quotes) s
      Just (c, r) | c == '$' || c == '#', "{" `T.isPrefixOf` r -> emitTok part (n + 2) s
      Just ('\n', _) | not long -> unterminated s n
      Just ('\\', r) -> case T.uncons r of
        Just (c, r')
          | isSpace c ->                                 -- string gap: \ whitespace \
              let gap = T.takeWhile isSpace r
                  after = T.drop (T.length gap) r
              in if "\\" `T.isPrefixOf` after
                   then go s (n + 2 + T.length gap) (T.drop 1 after)
                   else if long && T.any (== '\n') gap then go (openGap s n) (n + 1) r
                   else unterminated s (n + 1)
          | otherwise -> go s (n + 2) r'
        Nothing -> unterminated s (n + 1)
      Just (_, r) -> go s (n + 1) r

-- Try a character literal first, otherwise it is a tick.
tickOrChar :: LS -> LS
tickOrChar st = case charLiteralLength inp of
  Just n -> emitTok TkChar n st
  Nothing
    | "''" `T.isPrefixOf` inp -> emitTok TkTick 2 st
    | otherwise -> emitTok TkTick 1 st
  where inp = lsInput st

charLiteralLength :: Text -> Maybe Int
charLiteralLength t = case T.unpack (T.take 3 t) of
  ['\'', '\\', c]
    | c == '^' -> closeAt 4
    | otherwise ->
        let escLen = T.length (T.takeWhile isAlphaNum (T.take 8 (T.drop 3 t)))
        in closeAt (3 + escLen)
  ['\'', c, '\''] | c /= '\'', c /= '\n' -> Just 3
  _ -> Nothing
  where closeAt k = if T.take 1 (T.drop k t) == "'" then Just (k + 1) else Nothing

backtick :: LS -> LS
backtick st =
  let body = T.takeWhile (\c -> c /= '`' && not (isSpace c)) (T.drop 1 (lsInput st))
      n = T.length body + 2
  in if not (T.null body) && T.take 1 (T.drop (n - 1) (lsInput st)) == "`"
       then emitTok TkBacktick n st
       else emitTok TkError 1 $ addDiag (mkError "lex/bad-backtick" (spanOfLen st 1)
              "a backtick token has the form `` `name` ``: its content runs to the next backtick and contains no whitespace") st

-- ---------------------------------------------------------------------------
-- Emitting a token: flags, classification, semicolons, bracket stack

-- Give the pending trivia up to the first newline to the previous token; the
-- rest is the leading trivia of the token being emitted.
splitTrivia :: LS -> (LS, [Trivia])
splitTrivia st = case lsToks st of
  [] -> (st { lsTrivia = [] }, pending)
  (p : ps) ->
    let (sameLine, rest) = break ((== TrNewline) . triviaKind) pending
        (trailing, leading) = case rest of
          (nl : more) -> (sameLine ++ [nl], more)
          [] -> (sameLine, [])
    in (st { lsToks = p { tokTrailing = trailing } : ps, lsTrivia = [] }, leading)
  where pending = reverse (lsTrivia st)

mkToken :: TokenKind -> Text -> Span -> Int -> Token
mkToken kind text sp idx = Token
  { tokKind = kind, tokText = text, tokSpan = sp, tokLeading = [], tokTrailing = []
  , tokIndex = idx, tokWsBefore = False, tokWsAfter = False, tokFirstOnLine = False
  , tokOcc = OccNone, tokMatch = -1, tokLam = False, tokCond = False
  , tokMismatched = False, tokAuto = False }

-- Pop the angle brackets on top of the stack and mark them mismatched.
popAngles :: LS -> LS
popAngles st = case lsStack st of
  (o : rest) | oKind o == TkTightLt ->
    popAngles (setStack rest st) { lsMismatch = IS.insert (oIndex o) (lsMismatch st) }
  _ -> st

setStack :: [Open] -> LS -> LS
setStack stack st = st { lsStack = stack }

-- An escaped name is cut into statements like the name it stands for: an
-- operator continues a statement, an identifier does not.
backtickIsOperator :: Text -> Bool
backtickIsOperator t = maybe False (isSymChar . snd) (T.unsnoc (T.dropEnd 1 t))

-- N2: can the previous token end a statement?
endsStatement :: LS -> Token -> Bool
endsStatement st a = case tokKind a of
  TkVarId -> True; TkConId -> True; TkQVarId -> True; TkQConId -> True; TkUnderscore -> True
  TkInteger -> True; TkFloat -> True; TkChar -> True; TkString -> True; TkStrClose -> True
  TkCloseParen -> not (IS.member (tokIndex a) (lsCondClose st))
  TkCloseBracket -> True; TkCloseBrace -> True; TkCloseAngle -> True
  TkPragma -> True; TkQuasiQuote -> True; TkThClose -> True
  TkBindMark -> True
  -- the value of a `return` stands on its line
  TkKeyword -> tokText a == "return"
  TkBacktick -> lsFixity st || not (backtickIsOperator (tokText a))
  TkVarSym -> lsFixity st || increment; TkConSym -> lsFixity st
  TkQVarSym -> lsFixity st; TkQConSym -> lsFixity st
  _ -> False
  where
    -- `i++` as a statement: a name at the start of a statement of a block
    -- with `++` directly behind it.  The line is not continued by the next
    -- one, so that the parser finds the `++` without its right operand
    -- there and not an operand that belongs to the next statement.
    increment = case lsToks st of
      (op : name : before)
        | tokIndex op == tokIndex a, tokText op == "++", not (tokWsBefore op), tokKind name == TkVarId ->
            case before of
              (b : more)
                | tokKind b `elem` [TkOpenBrace, TkSemi] -> True
                -- the first statement of a block with parameters, `{ x =>`
                | tokKind b == TkReservedOp, tokText b == "=>"
                , (o : _) <- dropWhile ((== TkTightLt) . oKind) (lsStack st), oKind o == TkOpenBrace ->
                    all (\t -> tokKind t `notElem` [TkSemi, TkReservedOp]) (takeWhile ((> oIndex o) . tokIndex) more)
              (_ : _) -> False
              [] -> True
      _ -> False

-- N3: does this token continue the statement of the previous line?
continuesStatement :: TokenKind -> Text -> Occurrence -> Bool
continuesStatement kind text occ = case kind of
  TkVarSym -> not (occ == OccPrefix && text `elem` ["-", "!"])
  TkReservedOp -> not (occ == OccPrefix && text == "@")
  TkConSym -> True; TkQVarSym -> True; TkQConSym -> True
  TkComma -> True; TkSemi -> True; TkSpread -> True
  TkBacktick -> backtickIsOperator text
  TkCloseParen -> True; TkCloseBracket -> True; TkCloseBrace -> True; TkCloseAngle -> True
  TkThClose -> True; TkStrMid -> True; TkStrClose -> True
  TkKeyword -> text `elem` ["else", "where", "deriving"]
  _ -> False

emitTok :: TokenKind -> Int -> LS -> LS
emitTok kind0 n stIn =
  let (text, rest) = T.splitAt n (lsInput stIn)
      start = lsPos stIn
      end = advanceText text start
      prev = lsPrev stIn
      nl = lsNl stIn
      tightBefore = not (lsWs stIn) && maybe False isClosingToken prev
      occ | kind0 == TkSplice = OccPrefix
          | kind0 `elem` [TkVarSym, TkReservedOp], text `elem` sensitiveSymbols =
              if opensOperand rest then (if tightBefore then OccTight else OccPrefix) else OccLoose
          | otherwise = OccNone
      (st0, leading) = splitTrivia stIn
      -- N1: a declaration keyword at the start of a line closes open angle brackets.
      startsDecl = kind0 == TkKeyword && text `elem` declKeywords || kind0 == TkVarId && text == "export"
                   || text == "@" && occ == OccPrefix
      st1 | nl, startsDecl = popAngles st0
          | otherwise = st0
      -- An automatic semicolon between the previous token and this one?
      outer = dropWhile ((== TkTightLt) . oKind) (lsStack st1)
      n1 = case outer of
        [] -> True
        (o : _) -> oKind o == TkOpenBrace
      -- directly after the bracket that opens a list of items nothing is to be separated
      wantSemi = nl && n1 && maybe False (endsStatement st1) prev
                 && not (continuesStatement kind0 text occ)
      st2 | wantSemi =
              let stp = popAngles st1                  -- transparent angle brackets are mismatched
                  at = maybe start (spanEnd . tokSpan) prev
                  semi = (mkToken TkSemi "" (pointSpan at) (lsCount stp)) { tokAuto = True }
              in stp { lsToks = semi : lsToks stp, lsCount = lsCount stp + 1 }
          | otherwise = st1
      st3 = if nl then st2 { lsFixity = False } else st2
      kind = kind0
      idx = lsCount st3
      prevIsCondKw = maybe False (\p -> tokIsKw "if" p || tokIsKw "match" p) prev
      tok = (mkToken kind text (Span start end) idx)
              { tokLeading = leading, tokWsBefore = lsWs stIn, tokFirstOnLine = nl, tokOcc = occ
              , tokCond = kind == TkOpenParen && prevIsCondKw }
      st4 = bracketEffects tok prevIsCondKw st3
  in st4 { lsInput = rest, lsPos = end, lsToks = tok : lsToks st4, lsCount = idx + 1
         , lsWs = False, lsNl = False, lsPrev = Just tok
         }

-- What a token does to the bracket stack and the other prescan state.
bracketEffects :: Token -> Bool -> LS -> LS
bracketEffects tok prevIsCondKw st = case tokKind tok of
  TkOpenParen -> push (Open TkOpenParen idx prevIsCondKw (tokSpan tok) "(")
  TkOpenBracket -> push (Open TkOpenBracket idx False (tokSpan tok) "[")
  TkOpenBrace -> push (Open TkOpenBrace idx False (tokSpan tok) "{")
  TkTightLt -> push (Open TkTightLt idx False (tokSpan tok) "<")
  TkThOpen -> push (Open TkThOpen idx False (tokSpan tok) (tokText tok))
  TkThClose -> close TkThOpen
  TkStrOpen -> push string
  TkStrMid -> let s = close TkStrOpen in s { lsStack = string { oText = (if isMultiline quotes then "\"\"\"" else "\"") <> T.takeEnd 2 (tokText tok) } : lsStack s }
  TkStrClose -> close TkStrOpen
  TkCloseAngle -> case lsStack st of
    (o : rest) -> pair o (setStack rest st)
    [] -> st
  TkCloseParen -> close TkOpenParen
  TkCloseBracket -> close TkOpenBracket
  TkCloseBrace -> close TkOpenBrace
  TkSemi -> (popAngles st) { lsFixity = False }
  TkKeyword
    | tokText tok `elem` ["infix", "infixl", "infixr"] -> st { lsFixity = True }
  _ -> st
  where
    idx = tokIndex tok
    string = Open TkStrOpen idx False (tokSpan tok) (tokText tok)
    quotes = maybe "" oText (listToMaybe (filter ((== TkStrOpen) . oKind) (lsStack st)))
    push o = st { lsStack = o : lsStack st }
    pair o s = s { lsMatch = IM.insert (oIndex o) idx (IM.insert idx (oIndex o) (lsMatch s))
                 , lsCondClose = if oCond o then IS.insert idx (lsCondClose s) else lsCondClose s }
    -- A closer first pops mismatched angle brackets.  A '}' may close through
    -- unclosed '(' and '['; a ')' or ']' never crosses a '{'.
    close want =
      let st1 = popAngles st
          (above, found) = break ((== want) . oKind) (lsStack st1)
          crossable = want `elem` [TkOpenBrace, TkStrOpen] || all ((`notElem` [TkOpenBrace, TkStrOpen]) . oKind) above
      in case found of
           (o : rest) | crossable -> pair o (setStack rest (foldr unclosed st1 above))
           _ -> addDiag (mkError "lex/unmatched-bracket" (tokSpan tok)
                  ("`" <> tokText tok <> "` has no matching opening bracket")) st1
    unclosed o s
      | oKind o == TkTightLt = s { lsMismatch = IS.insert (oIndex o) (lsMismatch s) }
      | otherwise = reportUnclosed o s

reportUnclosed :: Open -> LS -> LS
reportUnclosed o = addDiag (mkError "lex/unclosed-bracket" (oSpan o) (if oKind o == TkStrOpen then "a `" <> T.takeEnd 2 (oText o) <> "` in this string has no matching `}`" else "`" <> oText o <> "` has no matching closing bracket"))

-- ---------------------------------------------------------------------------
-- End of input and the post-pass (matching table, LAM, wsAfter)

finish :: LS -> LexResult
finish stIn =
  let (st0, leading) = splitTrivia stIn
      st1 = popAngles st0
      st2 = foldr unclosedAtEof st1 (lsStack st1)
      eof = (mkToken TkEOF "" (pointSpan (lsPos st2)) (lsCount st2))
              { tokLeading = leading, tokWsBefore = True, tokFirstOnLine = lsNl st2 }
      toks0 = reverse (eof : lsToks st2)
      count = lsCount st2 + 1
      arr0 = listArray (0, count - 1) toks0 :: Array Int Token
      -- the text of the next real token, for LAM
      nextReal = drop 1 (scanr (\t acc -> if tokAuto t then acc else Just t) Nothing toks0)
      fill (t, nxt) =
        let m = IM.findWithDefault (-1) (tokIndex t) (lsMatch st2)
            afterClose = if m > tokIndex t then realAfter (m + 1) else Nothing
        in t { tokMatch = m
             , tokMismatched = IS.member (tokIndex t) (lsMismatch st2)
             , tokCond = tokCond t || IS.member (tokIndex t) (lsCondClose st2)
             , tokLam = tokKind t == TkOpenParen && maybe False (tokIsSym "=>") afterClose
             , tokWsAfter = if tokAuto t then False else maybe True tokWsBefore nxt }
      realAfter i
        | i >= count = Nothing
        | tokAuto (arr0 ! i) = realAfter (i + 1)
        | otherwise = Just (arr0 ! i)
  in LexResult
       { lexTokens = listArray (0, count - 1) (zipWith (curry fill) toks0 nextReal)
       , lexDiagnostics = sortDiagnostics (reverse (lsDiags st2)) }
  where
    unclosedAtEof o s
      | oKind o == TkTightLt = s
      | otherwise = reportUnclosed o s
