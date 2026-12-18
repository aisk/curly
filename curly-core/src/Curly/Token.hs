-- |
-- Module      : Curly.Token
-- Description : Tokens and trivia of the curly lexer
--
-- The token type shared by the lexer, the syntax tree and the parser.
-- A token stream is /lossless/: every character of the
-- source belongs to exactly one token text or one piece of trivia, and
-- concatenating @leading trivia ++ text ++ trailing trivia@ of all tokens in
-- order gives back the source ('tokenSource').
--
-- Trivia attachment: the trivia that follows a token up to and including the
-- first newline is its /trailing/ trivia; everything else up to the next
-- token is the /leading/ trivia of that next token.  Automatic semicolons
-- are zero-width tokens without text and without trivia.
module Curly.Token
  ( -- * Tokens
    TokenKind (..)
  , Occurrence (..)
  , Token (..)
  , Trivia (..)
  , TriviaKind (..)
    -- * Reconstruction
  , tokenSource
  , tokensSource
    -- * Classification helpers
  , isSymbolKind
  , isIdentKind
  , isLiteralKind
  , isCloser
  , isOpener
  , tokIs
  , tokIsSym
  , tokIsKw
  , pragmaName
  , backtickBody
  , hardKeywords
  , contextKeywords
  ) where

import Data.Text (Text)
import qualified Data.Text as T

import Curly.Position
import Curly.Pragma (pragmaWord)

data TokenKind
  = TkVarId          -- ^ @x@, @foldl'@
  | TkConId          -- ^ @Just@
  | TkQVarId         -- ^ @M.foo@
  | TkQConId         -- ^ @M.Con@, also module names @Data.Map@
  | TkQVarSym        -- ^ @M.+@
  | TkQConSym        -- ^ @M.:|@
  | TkKeyword        -- ^ a hard keyword
  | TkUnderscore     -- ^ a lone @_@
  | TkInteger
  | TkFloat
  | TkChar
  | TkString         -- ^ also in triple quotes; a literal with @${e}@ is the three kinds below
  | TkStrOpen        -- ^ from the opening quote to the first @${@
  | TkStrMid         -- ^ from a @}@ to the next @${@; closes and opens
  | TkStrClose       -- ^ from the last @}@ to the closing quote
  | TkVarSym         -- ^ operator not starting with @:@ (including @-@, @.@, @!@, @~@)
  | TkConSym         -- ^ operator starting with @:@
  | TkReservedOp     -- ^ @=  :  |  <-  ->  =>  \@  \\  ..@
  | TkBacktick       -- ^ @\`name\`@
  | TkTick           -- ^ @'@ or @''@ that is not part of a character literal
  | TkPragma         -- ^ @{-\# ... \#-}@; only @OPTIONS_GHC@ in the file header is accepted
  | TkQuasiQuote     -- ^ @[name| ... |]@, contents opaque
  | TkSplice         -- ^ the @$@ of a splice @$( ... )@
  | TkThOpen         -- ^ @[|@ or @[t|@ (and the forms Haskell has besides, which the parser refuses)
  | TkThClose        -- ^ @|]@ or @||]@
  | TkOpenParen | TkCloseParen
  | TkOpenBracket | TkCloseBracket
  | TkOpenBrace | TkCloseBrace
  | TkTightLt        -- ^ generic open bracket
  | TkCloseAngle     -- ^ generic close bracket, cut by the lexer
  | TkComma
  | TkSemi           -- ^ explicit or automatic (see 'tokAuto')
  | TkSpread         -- ^ @...@ after @{@, @[@ or a comma
  | TkBindMark       -- ^ a @?@ that touches the operand in front of it: the result of that action
  | TkError          -- ^ characters that cannot start a token
  | TkEOF            -- ^ end of input; carries the final trivia
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | How a whitespace-sensitive symbol occurs.  Only computed for the
-- symbols @- ! \@ . $@; every other token has 'OccNone'.
data Occurrence = OccNone | OccPrefix | OccTight | OccLoose
  deriving (Eq, Ord, Show)

data TriviaKind
  = TrWhitespace     -- ^ spaces, tabs, carriage returns, other Unicode space
  | TrNewline        -- ^ a single @\\n@
  | TrLineComment    -- ^ @// text@
  | TrBlockComment   -- ^ @/* text */@, nested
  | TrDocLine        -- ^ @/// text@ (Haddock, documents what follows)
  | TrInvalid        -- ^ text skipped after a lexical error (e.g. a @--@ comment)
  deriving (Eq, Ord, Show)

data Trivia = Trivia
  { triviaKind :: !TriviaKind
  , triviaText :: !Text
  , triviaSpan :: !Span
  } deriving (Eq, Show)

data Token = Token
  { tokKind        :: !TokenKind
  , tokText        :: !Text       -- ^ exact source spelling (empty for automatic @;@ and EOF)
  , tokSpan        :: !Span
  , tokLeading     :: [Trivia]
  , tokTrailing    :: [Trivia]
  , tokIndex       :: !Int        -- ^ index in the token array
  , tokWsBefore    :: !Bool       -- ^ preceded by whitespace, newline or comment, or first in file
  , tokWsAfter     :: !Bool       -- ^ followed by whitespace, newline or comment, or last in file
  , tokFirstOnLine :: !Bool       -- ^ a newline lies between the previous token and this one
  , tokOcc         :: !Occurrence
  , tokMatch       :: !Int        -- ^ index of the matching bracket, or -1
  , tokLam         :: !Bool       -- ^ @LAM@: a @(@ whose matching @)@ is followed by @=>@
  , tokCond        :: !Bool       -- ^ @COND@: a @(@ preceded by @if@ or @match@, or its matching @)@
  , tokMismatched  :: !Bool       -- ^ a 'TkTightLt' without a closing @>@
  , tokAuto        :: !Bool       -- ^ an automatic semicolon
  } deriving (Eq, Show)

-- | The source text covered by a token together with its trivia.
tokenSource :: Token -> Text
tokenSource t = T.concat (map triviaText (tokLeading t) ++ tokText t : map triviaText (tokTrailing t))

-- | Concatenation of 'tokenSource'; equals the lexer's input.
tokensSource :: [Token] -> Text
tokensSource = T.concat . map tokenSource

isSymbolKind :: TokenKind -> Bool
isSymbolKind k = k `elem` [TkVarSym, TkConSym, TkReservedOp, TkQVarSym, TkQConSym]

isIdentKind :: TokenKind -> Bool
isIdentKind k = k `elem` [TkVarId, TkConId, TkQVarId, TkQConId]

isLiteralKind :: TokenKind -> Bool
isLiteralKind k = k `elem` [TkInteger, TkFloat, TkChar, TkString]

isCloser :: TokenKind -> Bool
isCloser k = k `elem` [TkStrClose, TkCloseParen, TkCloseBracket, TkCloseBrace, TkCloseAngle, TkThClose]

isOpener :: TokenKind -> Bool
isOpener k = k `elem` [TkStrOpen, TkStrMid, TkOpenParen, TkOpenBracket, TkOpenBrace, TkTightLt, TkThOpen]

tokIs :: TokenKind -> Token -> Bool
tokIs k t = tokKind t == k

-- | A symbol token (ordinary or reserved) with exactly this spelling.
tokIsSym :: Text -> Token -> Bool
tokIsSym s t = isSymbolKind (tokKind t) && tokText t == s

tokIsKw :: Text -> Token -> Bool
tokIsKw s t = tokKind t == TkKeyword && tokText t == s

-- | The upper-cased first word of a pragma token: @LANGUAGE@, @OPTIONS_GHC@, ...
pragmaName :: Token -> Text
pragmaName = pragmaWord . tokText

-- | The name inside a backtick token.
backtickBody :: Token -> Text
backtickBody t = T.dropEnd 1 (T.drop 1 (tokText t))

-- | Hard keywords.
hardKeywords :: [Text]
hardKeywords = T.words
  "case class data default deriving do else fn forall foreign if import in infix infixl infixr \
  \instance let match module newtype of pattern return then type where while"

-- | Contextual keywords; lexed as ordinary identifiers.
contextKeywords :: [Text]
contextKeywords = T.words
  "as hiding family via stock anyclass export opaque"
