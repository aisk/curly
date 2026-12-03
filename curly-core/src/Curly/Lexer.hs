-- |
-- Module      : Curly.Lexer
-- Description : Lexer, bracket stack and prescan
--
-- One pass over the source text that produces the token array the parser
-- works on.  It implements:
--
-- * comments, identifiers and keywords, literals,
--   backtick tokens, pragmas and raw blocks.  A pragma is one opaque token,
--   except the declaration pragmas whose content is curly notation
--   ("Curly.Pragma"): of those the opening @{-\# NAME@ and the closing
--   @\#-}@ are tokens, a bracket pair, and the content is lexed as usual;
-- * the whitespace flags and the prefix \/ tight \/ loose classification of
--   the sensitive symbols;
-- * @TIGHT_LT@ \/ @CLOSE_ANGLE@ and the spread token;
-- * the bracket stack with mismatch recovery, the @LAM@ \/ @VIEW@ \/ @COND@
--   marks, and the dot that ends a @forall@ binder list;
-- * automatic semicolons, rules N1–N3 including the transparent evaluation of
--   angle brackets.
--
-- * the lexical modes of the extensions that change how text is split into
--   tokens ("Curly.Pragma".'lexicalExtensions').  A mode is on when the
--   extension is given to 'lexSourceWith' or switched on by a @LANGUAGE@ or
--   @OPTIONS_GHC -X@ pragma of the file header, which the lexer reads as it
--   passes it.  With every mode off the lexemes concerned are ordinary
--   operators and brackets.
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
-- [@lex/unterminated-raw@]        @[hs|@ without @|]@
-- [@lex/bad-backtick@]            malformed backtick token
-- [@lex/unexpected-character@]    a character that cannot start a token
-- [@lex/reserved-identifier@]     @__arg1@
-- [@lex/unclosed-bracket@]        @(@, @[@ or @{@ without its closer
-- [@lex/unmatched-bracket@]       @)@, @]@, @}@ or @\#-}@ without its opener
-- [@lex/gt-operator-in-type-args@] (warning) @F\<a >= b>@
-- [@lex/char-in-type-args@]       (warning) @T\<'Z','S>@
-- [@lex/tab@]                     (warning) tab outside a string
-- [@lex/unterminated-quasi-quote@] @[name|@ without @|]@
-- [@lex/tight-label@]             @a\#x@ under OverloadedLabels
-- [@lex/tight-implicit-param@]    @a?x@ under ImplicitParams
-- [@lex/after-magic-hash@]        @x\#-1@, @p\#.f@ under MagicHash
-- [@lex/unicode-syntax@]          @→@, @∀@ and the other reserved symbols of UnicodeSyntax
-- [@lex/extension-keyword@]       @proc@, @static@, @by@, @using@ and the arrow
--                                 operators where their extension reserves them
-- [@cpp/directive-position@]      a preprocessor directive inside brackets
module Curly.Lexer
  ( LexResult (..)
  , lexSource
  , lexSourceWith
  , isSymChar
  , isIdentStart
  , isIdentChar
  ) where

import Data.Array (Array, listArray, (!))
import Data.Char
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Diagnostic
import Curly.Position
import Curly.Pragma (extensionSwitch, extensionSwitches, isContentPragma, pragmaWord)
import Curly.Token

data LexResult = LexResult
  { lexTokens      :: Array Int Token  -- ^ ends with exactly one 'TkEOF'
  , lexDiagnostics :: [Diagnostic]     -- ^ in source order
  , lexExtensions  :: S.Set Text       -- ^ the extensions that are on after the file header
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
  TkVarId -> True; TkConId -> True; TkQVarId -> True; TkQConId -> True; TkQDo -> True
  TkKeyword -> True; TkUnderscore -> True
  TkInteger -> True; TkFloat -> True; TkChar -> True; TkString -> True
  TkCloseParen -> True; TkCloseBracket -> True; TkCloseBrace -> True; TkCloseAngle -> True
  TkRawHs -> True
  TkQuasiQuote -> True; TkLabel -> True; TkImplicitParam -> True
  TkThClose -> True; TkCloseUnboxed -> True
  _ -> False

-- A name or literal with a MagicHash suffix.  It is not a closing token: a
-- symbol directly after it would make the output ambiguous to GHC.
hasHashSuffix :: Token -> Bool
hasHashSuffix t = (isIdentKind (tokKind t) || isLiteralKind (tokKind t)) && "#" `T.isSuffixOf` tokText t

-- Tokens after which a tight @<@ is a generic open bracket.
allowsTightLt :: Token -> Bool
allowsTightLt t = case tokKind t of
  TkVarId -> True; TkConId -> True; TkQVarId -> True; TkQConId -> True; TkUnderscore -> True
  TkInteger -> True; TkFloat -> True; TkChar -> True; TkString -> True
  TkBacktick -> True
  TkCloseParen -> True; TkCloseBracket -> True; TkCloseAngle -> True
  _ -> False

sensitiveSymbols :: [Text]
sensitiveSymbols = ["-", "!", "~", "@", "$", "$$", ".", "%", "?", "#"]

reservedOps :: [Text]
reservedOps = ["=", ":", "|", "<-", "->", "=>", "@", "\\", ".."]

-- The symbols GHC reads as reserved ones under @UnicodeSyntax@, with what
-- they stand for in curly.
unicodeSyntax :: [(Text, Text)]
unicodeSyntax =
  [ ("\8759", "`:` (Haskell's `::`)"), ("\8658", "`=>`"), ("\8594", "`->`"), ("\8592", "`<-`")
  , ("\8704", "`forall`"), ("\9733", "the kind `Type`")
  , ("\10521", "`-<`"), ("\10522", "`>-`"), ("\10523", "`-<<`"), ("\10524", "`>>-`") ]

-- N1: keywords that cannot occur inside a type argument list.
declKeywords :: [Text]
declKeywords = ["fn", "let", "data", "newtype", "type", "class", "instance", "import"]

-- ---------------------------------------------------------------------------
-- State

data Open = Open
  { oKind     :: !TokenKind  -- TkOpenParen, TkOpenBracket, TkOpenBrace, TkTightLt or TkPragmaOpen
  , oLines    :: !Bool       -- line breaks separate items in it: a '{', and the opening of RULES
  , oIndex    :: !Int
  , oCond     :: !Bool       -- a '(' preceded by 'if' or 'match'
  , oSawColon :: !Bool       -- a level-0 ':' was seen (for VIEW)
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
  , lsForall       :: !IS.IntSet   -- stack depths whose forall binder list is still open
  , lsPrev         :: !(Maybe Token)  -- the last real (non-automatic) token
  , lsPrevFieldDot :: !Bool        -- lsPrev is a tight or prefix '.'
  , lsPrevAfterDot :: !Bool        -- lsPrev directly follows such a '.'
  , lsMatch        :: !(IM.IntMap Int)
  , lsMismatch     :: !IS.IntSet
  , lsCondClose    :: !IS.IntSet
  , lsView         :: !IS.IntSet
  , lsDiags        :: [Diagnostic] -- reversed
  , lsTabWarned    :: !Bool
  , lsExts         :: !(S.Set Text) -- extensions that are on
  , lsHeader       :: !Bool        -- still in the file header: only pragmas and directives so far
  }

extOn :: Text -> LS -> Bool
extOn e st = S.member e (lsExts st)

thQuotesOn, unboxedOn :: LS -> Bool
thQuotesOn st = extOn "TemplateHaskell" st || extOn "TemplateHaskellQuotes" st
unboxedOn st = extOn "UnboxedTuples" st || extOn "UnboxedSums" st

applySwitches :: [(Text, Bool)] -> S.Set Text -> S.Set Text
applySwitches sw set = foldl switch set sw
  where
    -- an extension switched off explicitly is remembered as @NoFoo@
    switch acc (e, on)
      | on = S.insert e (S.delete ("No" <> e) acc)
      | otherwise = S.insert ("No" <> e) (S.delete e acc)

addDiag :: Diagnostic -> LS -> LS
addDiag d st = st { lsDiags = d : lsDiags st }

spanOfLen :: LS -> Int -> Span
spanOfLen st n = Span (lsPos st) (advanceText (T.take n (lsInput st)) (lsPos st))

-- ---------------------------------------------------------------------------
-- Driver

-- | Lex a whole source file.
lexSource :: Text -> LexResult
lexSource = lexSourceWith []

-- | Lex a source file with extensions given from outside (the @-X@ options
-- of the command line), written as in a @LANGUAGE@ pragma.  The file header
-- is applied after them.
lexSourceWith :: [Text] -> Text -> LexResult
lexSourceWith given src = finish (run st0)
  where
    st0 = LS { lsInput = src, lsPos = startPos, lsToks = [], lsCount = 0, lsStack = []
             , lsTrivia = [], lsWs = True, lsNl = True, lsFixity = False, lsForall = IS.empty
             , lsPrev = Nothing, lsPrevFieldDot = False, lsPrevAfterDot = False
             , lsMatch = IM.empty, lsMismatch = IS.empty, lsCondClose = IS.empty, lsView = IS.empty
             , lsDiags = [], lsTabWarned = False
             , lsExts = applySwitches (map extensionSwitch given) S.empty, lsHeader = True }
    run st | T.null (lsInput st) = st
           | otherwise = run (step st)

step :: LS -> LS
step st = case T.uncons inp of
  Nothing -> st
  Just (c, _)
    | c == '\n' -> (trivia TrNewline 1 st) { lsNl = True }
    | isHSpace c -> whitespace st
    | "{-#" `T.isPrefixOf` inp -> pragma st
    | c == '#', extOn "CPP" st, posCol (lsPos st) == 1, Just n <- cppDirectiveLength inp -> cppDirective n st
    | Just n <- rawBlockLength inp -> rawBlock n st
    | c == '[', thQuotesOn st, Just n <- thOpeningLength inp -> emitTok TkThOpen n st
    | c == '[', extOn "QuasiQuotes" st, Just n <- quasiOpeningLength inp -> quasiQuote n st
    | c == '(', unboxedOn st, "(#" `T.isPrefixOf` inp -> emitTok TkOpenUnboxed 2 st
    | isSymChar c -> symbol st
    | isIdentStart c -> identifier st
    | isDigit c -> number st
    | c == '"', extOn "MultilineStrings" st, "\"\"\"" `T.isPrefixOf` inp -> multilineString st
    | c == '"' -> stringLit st
    | c == '\'' -> tickOrChar st
    | c == '`' -> backtick st
    | c == '(' -> emitTok TkOpenParen 1 st
    | c == ')' -> emitTok TkCloseParen 1 st
    | c == '[' -> emitTok TkOpenBracket 1 st
    | c == ']' -> emitTok TkCloseBracket 1 st
    | c == '{' -> emitTok TkOpenBrace 1 st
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
  -- Inside a pragma with curly content, `#-}` closes it.
  | closesPragma, T.null s = emitTok TkPragmaClose 3 st
  -- The stack top is an angle bracket: cut one '>' and relex the rest.
  | topIsAngle st, T.head s == '>' =
      let st1 | len > 1, lsWs st = addDiag (mkWarning "lex/gt-operator-in-type-args" (spanOfLen st len)
                  ("`" <> s <> "` inside a type argument list is split into the closing bracket `>` and `" <> T.drop 1 s
                   <> "`; a type operator starting with `>` inside an argument list needs parentheses, e.g. `F<(a " <> s <> " b)>`")) st
              | otherwise = st
      in emitTok TkCloseAngle 1 st1
  -- Directly after '{', a symbol string starting with "..." yields the spread token.
  | Just p <- lsPrev st, tokKind p == TkOpenBrace, "..." `T.isPrefixOf` s = emitTok TkSpread 3 st
  -- comments
  | len >= 2, T.all (== '/') s = lineComment (if len == 3 then TrDocLine else TrLineComment) st
  | s == "//^" = lineComment TrDocAfter st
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
               ("`" <> s <> "` is not an operator (emitted as is, GHC would take it for a comment); to subtract a negative number write `a - -x`")) st
  | s == "<", not (lsWs st), maybe False allowsTightLt (lsPrev st) = emitTok TkTightLt 1 st
  -- closers of Template Haskell brackets and unboxed parentheses
  | thQuotesOn st, s `elem` ["|", "||"], "]" `T.isPrefixOf` after = emitTok TkThClose (len + 1) st
  | unboxedOn st, s == "#", ")" `T.isPrefixOf` after = emitTok TkCloseUnboxed 2 st
  -- a label, an implicit parameter, a splice
  | s == "#", extOn "OverloadedLabels" st, startsName after =
      if tight
        then emitTok TkVarSym len $ addDiag (mkError "lex/tight-label" (spanOfLen st 1)
               "with OverloadedLabels on, `#` directly between two operands is ambiguous: for the operator put whitespace on both sides (`a # b`); pass a label as an argument with `a(#name)`") st
        else emitTok TkLabel (1 + T.length (T.takeWhile isIdentChar after)) st
  | s == "?", extOn "ImplicitParams" st, startsVar after =
      if tight
        then emitTok TkVarSym len $ addDiag (mkError "lex/tight-implicit-param" (spanOfLen st 1)
               "with ImplicitParams on, `?` directly between two operands is ambiguous: for the operator put whitespace on both sides (`a ? b`); pass an implicit parameter as an argument with `a(?name)`") st
        else emitTok TkImplicitParam (1 + T.length (T.takeWhile isIdentChar after)) st
  -- also with the quotations alone: inside one a splice is allowed (the parser checks where it stands)
  | s `elem` ["$", "$$"], thQuotesOn st, opensOperand after, not tight = emitTok TkSplice len st
  | extOn "Arrows" st, s `elem` ["-<", ">-", "-<<", ">>-"] =
      emitTok TkVarSym len $ addDiag (mkError "lex/extension-keyword" (spanOfLen st len)
        ("`" <> s <> "` is reserved by the Arrows extension, which this file switches on; arrow notation is written in a raw block `[hs| … |]`")) st
  | extOn "UnicodeSyntax" st, Just ascii <- lookup s unicodeSyntax =
      emitTok TkVarSym len $ addDiag (mkError "lex/unicode-syntax" (spanOfLen st len)
        ("`" <> s <> "` is the `UnicodeSyntax` spelling of " <> ascii <> ", and this file switches that extension on; curly reads only the ASCII spellings of reserved symbols: write " <> ascii <> " (operators with Unicode names are fine)")) st
  | s `elem` reservedOps = emitTok TkReservedOp len st
  | T.head s == ':' = emitTok TkConSym len st
  | otherwise = emitTok TkVarSym len st
  where
    run = T.takeWhile isSymChar (lsInput st)
    -- the symbol run ends in the `#-` of a `#-}` that closes the open pragma
    closesPragma = inContentPragma st && "#-" `T.isSuffixOf` run
                   && "}" `T.isPrefixOf` T.drop (T.length run) (lsInput st)
    s = if closesPragma then T.dropEnd 2 run else run
    len = T.length s
    after = T.drop len (lsInput st)
    tight = not (lsWs st) && maybe False (\p -> isClosingToken p && not (hasHashSuffix p)) (lsPrev st)
    startsName t = maybe False (isIdentStart . fst) (T.uncons t)
    startsVar t = maybe False (\(ch, _) -> isLower ch || ch == '_') (T.uncons t)

inContentPragma :: LS -> Bool
inContentPragma st = any ((== TkPragmaOpen) . oKind) (lsStack st)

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
      kind | "/**" `T.isPrefixOf` text, T.take 1 (T.drop 3 text) /= "/" = TrDocBlock
           | otherwise = TrBlockComment
      st1 | closed = st
          | otherwise = addDiag (mkError "lex/unterminated-comment" (spanOfLen st 2)
                          "block comment `/*` has no matching `*/`") st
      st2 = trivia kind n st1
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
-- Pragmas and raw blocks

pragma :: LS -> LS
pragma st
  | T.null rest =
      emitTok TkPragma (T.length inp) $
        addDiag (mkError "lex/unterminated-pragma" (spanOfLen st 3) "pragma `{-#` has no matching `#-}`") st
  -- content in curly notation: only the opening is the token
  | Just n <- isContentPragma inp = emitTok TkPragmaOpen n st
  | otherwise =
      let n = T.length body + 6
          st' = emitTok TkPragma n st
      -- a pragma of the file header switches the lexical modes for what follows
      in if lsHeader st then st' { lsExts = applySwitches (extensionSwitches (T.take n inp)) (lsExts st') } else st'
  where
    inp = lsInput st
    (body, rest) = T.breakOn "#-}" (T.drop 3 inp)

-- ---------------------------------------------------------------------------
-- Quasi-quotes, Template Haskell brackets, preprocessor directives

-- @[|@, @[||@, @[e|@, @[e||@, @[d|@, @[t|@, @[p|@
thOpeningLength :: Text -> Maybe Int
thOpeningLength t
  | "[||" `T.isPrefixOf` t = Just 3
  | "[|" `T.isPrefixOf` t = Just 2
  | "[e||" `T.isPrefixOf` t = Just 4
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
  in if T.null rest
       then emitTok TkQuasiQuote (T.length inp) $
              addDiag (mkError "lex/unterminated-quasi-quote" (spanOfLen st openLen)
                ("quasi-quote `" <> T.take openLen inp <> "` has no matching `|]`")) st
       else emitTok TkQuasiQuote (openLen + T.length body + 2) st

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

-- A directive stands where a line break separates items (N1); anywhere else
-- it cannot be translated.
cppDirective :: Int -> LS -> LS
cppDirective n st
  | n1 = emitTok TkCppDirective n st
  | otherwise = emitTok TkError n $ addDiag (mkError "cpp/directive-position" (spanOfLen st n)
      "a preprocessor directive can only stand between declarations, statements or alternatives, not inside an expression or a bracket; each branch of a conditional must contain complete items") st
  where
    n1 = case dropWhile ((== TkTightLt) . oKind) (lsStack st) of
      [] -> True
      (o : _) -> oLines o

-- @[hs|@ or @[hs:TAG|@: the length of the opening delimiter and the closer to look for.
rawOpening :: Text -> Maybe (Int, Text)
rawOpening t
  | "[hs|" `T.isPrefixOf` t = Just (4, "|]")
  | "[hs:" `T.isPrefixOf` t =
      let tag = T.takeWhile isIdentChar (T.drop 4 t)
      in if not (T.null tag) && T.take 1 (T.drop (4 + T.length tag) t) == "|"
           then Just (5 + T.length tag, "|" <> tag <> "]")
           else Nothing
  | otherwise = Nothing

rawBlockLength :: Text -> Maybe Int
rawBlockLength t = fst <$> rawOpening t

rawBlock :: Int -> LS -> LS
rawBlock openLen st =
  let inp = lsInput st
      closer = maybe "|]" snd (rawOpening inp)
      (body, rest) = T.breakOn closer (T.drop openLen inp)
  in if T.null rest
       then emitTok TkRawHs (T.length inp) $
              addDiag (mkError "lex/unterminated-raw" (spanOfLen st openLen)
                ("raw block has no matching `" <> closer <> "`")) st
       else emitTok TkRawHs (openLen + T.length body + T.length closer) st

-- ---------------------------------------------------------------------------
-- Identifiers, numbers, strings, characters, backticks

identifier :: LS -> LS
identifier st =
  let (kind0, n0) = scanIdent (lsInput st)
      -- MagicHash: a name may end in `#`s; `let#` is a name too
      hashes | extOn "MagicHash" st, kind0 `notElem` [TkQDo, TkUnderscore, TkQVarSym, TkQConSym] =
                 T.length (T.takeWhile (== '#') (T.drop n0 (lsInput st)))
             | otherwise = 0
      kind = if hashes > 0 && kind0 == TkKeyword then TkVarId else kind0
      n = n0 + hashes
      text = T.take n (lsInput st)
      reservedBy = [ ext | kind == TkVarId, (w, ext) <- extensionKeywords, w == text, extOn ext st ]
      st1 | kind == TkVarId, Just ds <- T.stripPrefix "__arg" text, not (T.null ds), T.all isDigit ds =
              addDiag (mkError "lex/reserved-identifier" (spanOfLen st n)
                ("identifiers of the form `__arg` followed by digits are reserved for the emitter; choose another name")) st
          | (ext : _) <- reservedBy =
              addDiag (mkError "lex/extension-keyword" (spanOfLen st n)
                ("`" <> text <> "` is a keyword of the " <> ext <> " extension, which this file switches on, so it cannot be a name here (escaping it does not help); the construct it belongs to is written in a raw block `[hs| … |]`")) st
          | otherwise = st
  in emitTok kind n st1

-- Words that are keywords in Haskell only under an extension.  The
-- constructs they belong to are written in raw blocks.
extensionKeywords :: [(Text, Text)]
extensionKeywords =
  [("proc", "Arrows"), ("static", "StaticPointers"), ("by", "TransformListComp"), ("using", "TransformListComp")]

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
      | qual = (if comp == "do" then TkQDo else TkQVarId, n)
      | comp == "_" = (TkUnderscore, n)
      | comp `elem` hardKeywords = (TkKeyword, n)
      | otherwise = (TkVarId, n)

number :: LS -> LS
number st =
  let (kind, n) = scanNumber (lsInput st)
      hashes | extOn "MagicHash" st = T.length (T.takeWhile (== '#') (T.take 2 (T.drop n (lsInput st))))
             | otherwise = 0
  in emitTok kind (n + hashes) st

-- One `#` after a character or string literal under MagicHash.
literalHash :: LS -> Int -> Int
literalHash st n
  | extOn "MagicHash" st, T.take 1 (T.drop n (lsInput st)) == "#" = n + 1
  | otherwise = n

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

stringLit :: LS -> LS
stringLit st = go 1 (T.drop 1 (lsInput st))
  where
    unterminated n = emitTok TkString n $
      addDiag (mkError "lex/unterminated-string" (spanOfLen st 1) "string literal has no closing `\"`") st
    go !n t = case T.uncons t of
      Nothing -> unterminated n
      Just ('"', _) -> emitTok TkString (literalHash st (n + 1)) st
      Just ('\n', _) -> unterminated n
      Just ('\\', r) -> case T.uncons r of
        Just (c, r')
          | isSpace c ->                                 -- string gap: \ whitespace \
              let gap = T.takeWhile isSpace r
                  after = T.drop (T.length gap) r
              in if "\\" `T.isPrefixOf` after
                   then go (n + 2 + T.length gap) (T.drop 1 after)
                   else unterminated (n + 1)
          | otherwise -> go (n + 2) r'
        Nothing -> unterminated (n + 1)
      Just (_, r) -> go (n + 1) r

-- A multiline string (MultilineStrings): from `"""` to the next `"""`,
-- copied as it stands.
multilineString :: LS -> LS
multilineString st = go 3 (T.drop 3 (lsInput st))
  where
    go !n t
      | "\"\"\"" `T.isPrefixOf` t = emitTok TkString (n + 3) st
      | otherwise = case T.uncons t of
          Nothing -> emitTok TkString n $
            addDiag (mkError "lex/unterminated-string" (spanOfLen st 3) "multiline string literal has no closing `\"\"\"`") st
          Just ('\\', r) | Just (_, r') <- T.uncons r -> go (n + 2) r'
          Just (_, r) -> go (n + 1) r

-- Try a character literal first, otherwise it is a tick.
tickOrChar :: LS -> LS
tickOrChar st = case charLiteralLength inp of
  Just n ->
    let body = T.take (n - 2) (T.drop 1 inp)
        after = T.drop n inp
        suspicious = topIsAngle st && T.length body == 1 && T.all isUpper body
                     && (",'" `T.isPrefixOf` after || ">" `T.isPrefixOf` after)
        st1 | suspicious = addDiag (mkWarning "lex/char-in-type-args" (spanOfLen st n)
                ("`'" <> body <> "'` here is read as a character literal, not a promoted constructor; leave a space after the comma: `'"
                 <> body <> ", '…`")) st
            | otherwise = st
    in emitTok TkChar (literalHash st n) st1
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
  , tokOcc = OccNone, tokMatch = -1, tokLam = False, tokView = False, tokCond = False
  , tokMismatched = False, tokAuto = False }

-- Pop the angle brackets on top of the stack and mark them mismatched.
popAngles :: LS -> LS
popAngles st = case lsStack st of
  (o : rest) | oKind o == TkTightLt ->
    popAngles (setStack rest st) { lsMismatch = IS.insert (oIndex o) (lsMismatch st) }
  _ -> st

-- Replace the stack; forall binder lists of popped levels are abandoned.
setStack :: [Open] -> LS -> LS
setStack stack st = st { lsStack = stack, lsForall = IS.filter (<= length stack) (lsForall st) }

-- N2: can the previous token end a statement?
endsStatement :: LS -> Token -> Bool
endsStatement st a = case tokKind a of
  TkVarId -> True; TkConId -> True; TkQVarId -> True; TkQConId -> True; TkUnderscore -> True
  TkInteger -> True; TkFloat -> True; TkChar -> True; TkString -> True
  TkCloseParen -> not (IS.member (tokIndex a) (lsCondClose st))
  TkCloseBracket -> True; TkCloseBrace -> True; TkCloseAngle -> True
  TkRawHs -> True; TkPragma -> True; TkPragmaClose -> True
  TkQuasiQuote -> True; TkLabel -> True; TkImplicitParam -> True
  TkThClose -> True; TkCloseUnboxed -> True
  TkBacktick -> lsFixity st || lsPrevAfterDot st
  TkVarSym -> lsFixity st; TkConSym -> lsFixity st
  TkQVarSym -> lsFixity st; TkQConSym -> lsFixity st
  _ -> False

-- N3: does this token continue the statement of the previous line?
continuesStatement :: TokenKind -> Text -> Occurrence -> Bool
continuesStatement kind text occ = case kind of
  TkVarSym -> not (occ == OccPrefix && text `elem` ["-", "!", "~"])
  TkReservedOp -> not (occ == OccPrefix && text == "@")
  TkConSym -> True; TkQVarSym -> True; TkQConSym -> True
  TkComma -> True; TkSemi -> True; TkSpread -> True
  TkBacktick -> True
  TkCloseParen -> True; TkCloseBracket -> True; TkCloseBrace -> True; TkCloseAngle -> True
  TkPragmaClose -> True; TkThClose -> True; TkCloseUnboxed -> True
  TkKeyword -> text `elem` ["else", "where", "deriving"]
  _ -> False

emitTok :: TokenKind -> Int -> LS -> LS
emitTok kind0 n stIn =
  let (text, rest) = T.splitAt n (lsInput stIn)
      start = lsPos stIn
      end = advanceText text start
      prev = lsPrev stIn
      nl = lsNl stIn
      tightBefore = not (lsWs stIn) && maybe False (\p -> isClosingToken p && not (hasHashSuffix p)) prev
      occ0 | kind0 == TkSplice = OccPrefix
           | kind0 `elem` [TkVarSym, TkReservedOp], text `elem` sensitiveSymbols =
               if opensOperand rest then (if tightBefore then OccTight else OccPrefix) else OccLoose
           | otherwise = OccNone
      afterHash = occ0 == OccPrefix && kind0 /= TkSplice && not (lsWs stIn) && maybe False hasHashSuffix prev
      -- once reported, the symbol is read as the infix operator that was probably meant
      occ = if afterHash then OccLoose else occ0
      stH | afterHash = addDiag (mkError "lex/after-magic-hash" (Span start end)
              ("`" <> text <> "` directly after a name or literal that ends in `#` is ambiguous: leave a space or parenthesise, as in `x# - 1` or `(p#).f`")) stIn
          | otherwise = stIn
      (st0, leading) = splitTrivia stH
      -- N1: a declaration keyword at the start of a line closes open angle brackets.
      st1 | nl, kind0 == TkKeyword, text `elem` declKeywords = popAngles st0
          | otherwise = st0
      -- An automatic semicolon between the previous token and this one?
      outer = dropWhile ((== TkTightLt) . oKind) (lsStack st1)
      n1 = case outer of
        [] -> True
        (o : _) -> oLines o
      -- a preprocessor directive is separated from its neighbours unconditionally
      lastIsSemi = case lsToks st1 of
        (p : _) -> tokKind p == TkSemi
        [] -> True
      afterDirective = maybe False (tokIs TkCppDirective) prev
      -- directly after the bracket that opens a list of items nothing is to be separated
      opensItems p = tokKind p == TkOpenBrace || (tokKind p == TkThOpen && tokText p == "[d|")
      wantSemi
        | kind0 == TkCppDirective = not lastIsSemi && not (maybe False opensItems prev)
        | afterDirective = not lastIsSemi && kind0 /= TkSemi
        | otherwise = nl && n1 && maybe False (endsStatement st1) prev
                      && not (continuesStatement kind0 text occ)
      st2 | wantSemi =
              let stp = popAngles st1                  -- transparent angle brackets are mismatched
                  at = maybe start (spanEnd . tokSpan) prev
                  semi = (mkToken TkSemi "" (pointSpan at) (lsCount stp)) { tokAuto = True }
              in stp { lsToks = semi : lsToks stp, lsCount = lsCount stp + 1
                     , lsForall = IS.delete (length (lsStack stp)) (lsForall stp) }
          | otherwise = st1
      st3 = if nl then st2 { lsFixity = False } else st2
      depth = length (lsStack st3)
      -- The first '.' after 'forall' on the same bracket level ends the binder list.
      forallDot = kind0 == TkVarSym && text == "." && IS.member depth (lsForall st3)
      kind = if forallDot then TkReservedOp else kind0
      idx = lsCount st3
      prevIsCondKw = maybe False (\p -> tokIsKw "if" p || tokIsKw "match" p) prev
      tok = (mkToken kind text (Span start end) idx)
              { tokLeading = leading, tokWsBefore = lsWs stIn, tokFirstOnLine = nl, tokOcc = occ
              , tokCond = kind == TkOpenParen && prevIsCondKw }
      st4 = bracketEffects tok prevIsCondKw (if forallDot then st3 { lsForall = IS.delete depth (lsForall st3) } else st3)
      isFieldDot = kind0 == TkVarSym && text == "." && occ `elem` [OccTight, OccPrefix] && not forallDot
  in st4 { lsInput = rest, lsPos = end, lsToks = tok : lsToks st4, lsCount = idx + 1
         , lsWs = False, lsNl = False, lsPrev = Just tok
         , lsHeader = lsHeader stIn && kind `elem` [TkPragma, TkSemi, TkCppDirective]
         , lsPrevFieldDot = isFieldDot, lsPrevAfterDot = lsPrevFieldDot stIn }

-- What a token does to the bracket stack and the other prescan state.
bracketEffects :: Token -> Bool -> LS -> LS
bracketEffects tok prevIsCondKw st = case tokKind tok of
  TkOpenParen -> push (Open TkOpenParen False idx prevIsCondKw False (tokSpan tok) "(")
  TkOpenBracket -> push (Open TkOpenBracket False idx False False (tokSpan tok) "[")
  TkOpenBrace -> push (Open TkOpenBrace True idx False False (tokSpan tok) "{")
  TkTightLt -> push (Open TkTightLt False idx False False (tokSpan tok) "<")
  -- the rules of a RULES pragma are separated like statements
  TkPragmaOpen -> push (Open TkPragmaOpen (pragmaWord (tokText tok) == "RULES") idx False False (tokSpan tok) "{-#")
  TkPragmaClose -> close TkPragmaOpen
  -- the declarations of `[d| … |]` are separated like those of a module
  TkThOpen -> push (Open TkThOpen (tokText tok == "[d|") idx False False (tokSpan tok) (tokText tok))
  TkThClose -> close TkThOpen
  TkOpenUnboxed -> push (Open TkOpenUnboxed False idx False False (tokSpan tok) "(#")
  TkCloseUnboxed -> close TkOpenUnboxed
  TkCloseAngle -> case lsStack st of
    (o : rest) -> pair o (setStack rest st)
    [] -> st
  TkCloseParen -> close TkOpenParen
  TkCloseBracket -> close TkOpenBracket
  TkCloseBrace -> close TkOpenBrace
  TkSemi -> let st' = popAngles st
            in st' { lsFixity = False, lsForall = IS.delete (length (lsStack st')) (lsForall st') }
  TkKeyword
    | tokText tok == "forall" -> st { lsForall = IS.insert depth (lsForall st) }
    | tokText tok `elem` ["infix", "infixl", "infixr"] -> st { lsFixity = True }
  TkReservedOp
    | tokText tok == ":" -> case lsStack st of
        (o : rest) -> st { lsStack = o { oSawColon = True } : rest }
        [] -> st
    | tokText tok == "->" ->
        let st' = st { lsForall = IS.delete depth (lsForall st) }
        in case lsStack st of
             (o : _) | oKind o == TkOpenParen, not (oSawColon o) -> st' { lsView = IS.insert (oIndex o) (lsView st') }
             _ -> st'
  _ -> st
  where
    idx = tokIndex tok
    depth = length (lsStack st)
    push o = st { lsStack = o : lsStack st }
    pair o s = s { lsMatch = IM.insert (oIndex o) idx (IM.insert idx (oIndex o) (lsMatch s))
                 , lsCondClose = if oCond o then IS.insert idx (lsCondClose s) else lsCondClose s }
    -- A closer first pops mismatched angle brackets.  A '}' may close through
    -- unclosed '(' and '['; a ')' or ']' never crosses a '{'.  The end of a
    -- pragma closes through everything opened in the pragma, and nothing
    -- inside a pragma closes a bracket outside of it.
    close want =
      let st1 = popAngles st
          (above, found) = break ((== want) . oKind) (lsStack st1)
          crosses k = any ((== k) . oKind) above
          crossable = want == TkPragmaOpen
                      || not (crosses TkPragmaOpen) && (want == TkOpenBrace || not (crosses TkOpenBrace))
      in case found of
           (o : rest) | crossable -> pair o (setStack rest (foldr unclosed st1 above))
           _ -> addDiag (mkError "lex/unmatched-bracket" (tokSpan tok)
                  ("`" <> tokText tok <> "` has no matching opening bracket")) st1
    unclosed o s
      | oKind o == TkTightLt = s { lsMismatch = IS.insert (oIndex o) (lsMismatch s) }
      | otherwise = reportUnclosed o s

reportUnclosed :: Open -> LS -> LS
reportUnclosed o
  | oKind o == TkPragmaOpen = addDiag (mkError "lex/unterminated-pragma" (oSpan o) "pragma `{-#` has no matching `#-}`")
  | otherwise = addDiag (mkError "lex/unclosed-bracket" (oSpan o) ("`" <> oText o <> "` has no matching closing bracket"))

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
             , tokView = tokKind t == TkOpenParen && IS.member (tokIndex t) (lsView st2)
             , tokLam = tokKind t == TkOpenParen && maybe False (tokIsSym "=>") afterClose
             , tokWsAfter = if tokAuto t then False else maybe True tokWsBefore nxt }
      realAfter i
        | i >= count = Nothing
        | tokAuto (arr0 ! i) = realAfter (i + 1)
        | otherwise = Just (arr0 ! i)
  in LexResult
       { lexTokens = listArray (0, count - 1) (zipWith (curry fill) toks0 nextReal)
       , lexDiagnostics = sortDiagnostics (reverse (lsDiags st2))
       , lexExtensions = lsExts st2 }
  where
    unclosedAtEof o s
      | oKind o == TkTightLt = s
      | otherwise = reportUnclosed o s
