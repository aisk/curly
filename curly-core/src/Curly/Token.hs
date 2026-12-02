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
  | TkQDo            -- ^ @M.do@
  | TkKeyword        -- ^ a hard keyword
  | TkUnderscore     -- ^ a lone @_@
  | TkInteger
  | TkFloat
  | TkChar
  | TkString
  | TkVarSym         -- ^ operator not starting with @:@ (including @-@, @.@, @!@, @~@)
  | TkConSym         -- ^ operator starting with @:@, including the cons @::@
  | TkReservedOp     -- ^ @=  :  |  <-  ->  =>  \@  \\  ..@ and the dot that ends a @forall@ binder list
  | TkBacktick       -- ^ @\`name\`@
  | TkTick           -- ^ @'@ or @''@ that is not part of a character literal
  | TkPragma         -- ^ @{-\# ... \#-}@, copied as it stands
  | TkPragmaOpen     -- ^ @{-\# SPECIALIZE@: the opening of a pragma whose content is curly tokens
  | TkPragmaClose    -- ^ the @\#-}@ that closes a 'TkPragmaOpen'
  | TkRawHs          -- ^ @[hs| ... |]@ or @[hs:TAG| ... |TAG]@, contents opaque
  | TkQuasiQuote     -- ^ @[name| ... |]@ under @QuasiQuotes@, contents opaque
  | TkLabel          -- ^ @\#name@ under @OverloadedLabels@
  | TkImplicitParam  -- ^ @?name@ under @ImplicitParams@
  | TkSplice         -- ^ a prefix @$@ or @$$@ under @TemplateHaskell@
  | TkThOpen         -- ^ @[|@, @[e|@, @[d|@, @[t|@, @[p|@, @[||@ under @TemplateHaskellQuotes@
  | TkThClose        -- ^ @|]@ or @||]@
  | TkOpenUnboxed    -- ^ @(\#@ under @UnboxedTuples@ or @UnboxedSums@
  | TkCloseUnboxed   -- ^ @\#)@
  | TkCppDirective   -- ^ a preprocessor directive line under @CPP@, without its newline
  | TkOpenParen | TkCloseParen
  | TkOpenBracket | TkCloseBracket
  | TkOpenBrace | TkCloseBrace
  | TkTightLt        -- ^ generic open bracket
  | TkCloseAngle     -- ^ generic close bracket, cut by the lexer
  | TkComma
  | TkSemi           -- ^ explicit or automatic (see 'tokAuto')
  | TkSpread         -- ^ @...@ directly after @{@
  | TkError          -- ^ characters that cannot start a token
  | TkEOF            -- ^ end of input; carries the final trivia
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | How a whitespace-sensitive symbol occurs.  Only computed for the
-- symbols @- ! ~ \@ $ $$ . % ? #@; every other token has 'OccNone'.
data Occurrence = OccNone | OccPrefix | OccTight | OccLoose
  deriving (Eq, Ord, Show)

data TriviaKind
  = TrWhitespace     -- ^ spaces, tabs, carriage returns, other Unicode space
  | TrNewline        -- ^ a single @\\n@
  | TrLineComment    -- ^ @// text@
  | TrBlockComment   -- ^ @/* text */@, nested
  | TrDocLine        -- ^ @/// text@ (Haddock, documents what follows)
  | TrDocAfter       -- ^ @//^ text@ (Haddock, documents what precedes)
  | TrDocBlock       -- ^ @/** text */@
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
  , tokView        :: !Bool       -- ^ @VIEW@: a @(@ with a level-0 @->@ and no level-0 @:@ before it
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
isCloser k = k `elem` [TkCloseParen, TkCloseBracket, TkCloseBrace, TkCloseAngle, TkPragmaClose, TkThClose, TkCloseUnboxed]

isOpener :: TokenKind -> Bool
isOpener k = k `elem` [TkOpenParen, TkOpenBracket, TkOpenBrace, TkTightLt, TkPragmaOpen, TkThOpen, TkOpenUnboxed]

tokIs :: TokenKind -> Token -> Bool
tokIs k t = tokKind t == k

-- | A symbol token (ordinary or reserved) with exactly this spelling.
tokIsSym :: Text -> Token -> Bool
tokIsSym s t = isSymbolKind (tokKind t) && tokText t == s

tokIsKw :: Text -> Token -> Bool
tokIsKw s t = tokKind t == TkKeyword && tokText t == s

-- | The upper-cased first word of a pragma token ('TkPragma' or
-- 'TkPragmaOpen'): @LANGUAGE@, @INLINE@, ...
pragmaName :: Token -> Text
pragmaName = pragmaWord . tokText

-- | The name inside a backtick token.
backtickBody :: Token -> Text
backtickBody t = T.dropEnd 1 (T.drop 1 (tokText t))

-- | Hard keywords.
hardKeywords :: [Text]
hardKeywords = T.words
  "case class data default deriving do else fn forall foreign if import in infix infixl infixr \
  \instance let match mdo module newtype of pattern rec then type where"

-- | Contextual keywords; lexed as ordinary identifiers.
contextKeywords :: [Text]
contextKeywords = T.words
  "as qualified hiding safe family role via stock anyclass export ccall capi prim javascript unsafe interruptible"
