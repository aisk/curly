-- |
-- Module      : Curly.Emit.Monad
-- Description : The state of the tree walk
--
-- The walk produces pieces in output order.  It may take the tokens of the
-- source in any order and write a token more than once; what it must not do
-- is forget one, which is checked at the end.  Haddock comments belong to the
-- token they precede and are written the first time that token is met.
module Curly.Emit.Monad
  ( E
  , EmitEnv (..)
  , Jump (..)
  , runE
  , asks
  , local
    -- * Tokens
  , tok
  , tokAs
  , tokWith
  , dropTok
  , dropNode
  , nameTok
  , conTok
  , respell
  , docsBefore
  , sectionTitle
    -- * Synthesized text
  , lead
  , trail
  , emitPiece
  , anchoredAt
  , parens
    -- * State
  , inSignature
  , withoutDocs
  , report
  , needHelper
  , fresh
  , freshMark
  , emitExprNode
  , tokenPos
  ) where

import Control.Monad (unless, when)
import Data.Array (Array, bounds, (!))
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Diagnostic
import Curly.Emit.Piece
import Curly.Lexer (isSymChar)
import Curly.Position
import Curly.StringLit
import Curly.Token

data EmitEnv = EmitEnv
  { envTokens :: Array Int Token
  , envExpr   :: Node -> E ()
    -- ^ the walk over an expression, for the places where the walk over a
    -- type meets one (a splice)
  , envTyVars :: S.Set Text
    -- ^ the type variables in scope
  , envSections :: !Bool
    -- ^ section titles are written where they stand (the module has no
    -- export list they could go into)
  , envBreak    :: Maybe Jump
  , envContinue :: Maybe Jump
    -- ^ in the body of a loop: what @break@ and @continue@ do
  , envAcc      :: Maybe Text
    -- ^ in the body of a collecting loop: the name of the list so far
  , envJumpAt   :: Maybe (Int, Int)
    -- ^ while the code of a @break@ or a @continue@ is written: where the
    -- word stands.  What the jump synthesizes is written there, and not at a
    -- place in front of the statement.
  , envRegion   :: !Int
    -- ^ how many @try@ the statements that are being written stand in, up to
    -- the function: what leaves them goes through that many
  , envProtected :: !Bool
    -- ^ in the block of a @try@: what @return@ gives is evaluated there
  , envMarks    :: IM.IntMap Text
    -- ^ the marks whose actions have been run: the index of the @?@ token,
    -- and the name of the result
  , envDepth    :: !Int
    -- ^ numbers the synthesized names
  , envGuards   :: !Int
    -- ^ how many of the guards that are always true the code that is being
    -- written stands behind ('Curly.Emit.Tree.alwaysTrue')
  , envColumns  :: !Bool
    -- ^ columns are kept ('Curly.Emit.Layout.PositionsFull'): where a type
    -- can only have its column inside parentheses, they are written
  , envHelpers  :: S.Set Text
    -- ^ the helper functions the module needs, known from a first run
  }

-- | Where control goes next: the code that goes there, and the variables it
-- reads.
data Jump = Jump
  { jumpCode :: E ()
  , jumpLive :: S.Set Text
  }

data St = St
  { stPieces  :: [Piece]            -- reversed
  , stSeen    :: !IS.IntSet
  , stDocs    :: !IS.IntSet         -- tokens whose comments have been written
  , stLastDoc :: !(Maybe Int)       -- the line of the last doc comment, if nothing was written since
  , stSig     :: !Bool
  , stNoDocs  :: !Bool
  , stDiags   :: [Diagnostic]
  , stHelpers :: !(S.Set Text)
  , stFresh   :: !Int               -- the last number given out by 'fresh'
  , stMark    :: !Int               -- the last number given out by 'freshMark'
  }

newtype E a = E { unE :: EmitEnv -> St -> (a, St) }

instance Functor E where
  fmap f (E g) = E (\env st -> let (a, st') = g env st in (f a, st'))

instance Applicative E where
  pure a = E (\_ st -> (a, st))
  E f <*> E g = E (\env st -> let (h, st1) = f env st; (a, st2) = g env st1 in (h a, st2))

instance Monad E where
  E g >>= k = E (\env st -> let (a, st1) = g env st in unE (k a) env st1)

get :: E St
get = E (\_ st -> (st, st))

modify :: (St -> St) -> E ()
modify f = E (\_ st -> ((), f st))

-- | Run a walk.  Returns the pieces in output order and the diagnostics:
-- those the walk reported, plus an internal error if the walk did not visit
-- every token; and the helper functions it used.
runE :: EmitEnv -> E () -> ([Piece], [Diagnostic], S.Set Text)
runE env walk =
  let ((), st) = unE walk env (St [] IS.empty IS.empty Nothing False False [] S.empty 0 0)
      (lo, hi) = bounds (envTokens env)
      missing = [i | i <- [lo .. hi], not (IS.member i (stSeen st))]
      internal what i =
        let t = envTokens env ! i
        in mkError "internal/token-coverage" (tokSpan t)
             ("emitter internal error: token " <> T.pack (show (tokText t)) <> " " <> what <> "; please report this issue")
      coverage = map (internal "was not handled") (take 3 missing)
  in (reverse (stPieces st), reverse (stDiags st) ++ coverage, stHelpers st)

asks :: (EmitEnv -> a) -> E a
asks f = E (\env st -> (f env, st))

local :: (EmitEnv -> EmitEnv) -> E a -> E a
local f (E g) = E (\env st -> g (f env) st)

-- | Emit an expression node from outside the expression walk.
emitExprNode :: Node -> E ()
emitExprNode n = E (\env st -> unE (envExpr env n) env st)

report :: Diagnostic -> E ()
report d = modify (\st -> st { stDiags = d : stDiags st })

-- | Note that the output needs a helper function (or the import behind it).
needHelper :: Text -> E ()
needHelper h = modify (\st -> st { stHelpers = S.insert h (stHelpers st) })

-- | A number for a synthesized name that no other such name of the file
-- has.  Names numbered by 'envDepth' are told apart by their nesting; this
-- is for names whose scope does not follow it.
fresh :: E Int
fresh = do
  modify (\st -> st { stFresh = stFresh st + 1 })
  stFresh <$> get

-- | A name for the result of an action that is taken with @?@.  No other
-- name of the file is the same, so that none shadows another where the code
-- of one statement is written inside that of another.
freshMark :: E Text
freshMark = do
  modify (\st -> st { stMark = stMark st + 1 })
  (\st -> "curly'b" <> T.pack (show (stMark st))) <$> get

tokenPos :: Token -> (Int, Int)
tokenPos t = let p = spanStart (tokSpan t) in (posLine p, posCol p)

-- ---------------------------------------------------------------------------
-- Pieces

-- | Append a piece.  Inside 'inSignature' it is marked as signature text.
emitPiece :: Piece -> E ()
emitPiece p = modify (\st -> st { stPieces = p { pcSig = pcSig p || stSig st } : stPieces st, stLastDoc = Nothing })

-- | Synthesized text written directly before the next anchored piece.
lead :: Text -> E ()
lead t = emitPiece (leadPiece t)

-- | Synthesized text written directly after what precedes it.
trail :: Text -> E ()
trail t = emitPiece (trailPiece t)

-- | Synthesized text that stands for a source position.
anchoredAt :: (Int, Int) -> Text -> E ()
anchoredAt pos t = emitPiece (piece t pos)

-- | Synthesized parentheses around a part of the output.
parens :: E a -> E a
parens body = do
  lead "("
  a <- body
  trail ")"
  pure a

-- | Pieces produced by the action belong to a synthesized signature.
inSignature :: E a -> E a
inSignature body = do
  old <- get
  modify (\st -> st { stSig = True })
  a <- body
  modify (\st -> st { stSig = stSig old })
  pure a

-- | Haddock comments inside are not written.
withoutDocs :: E a -> E a
withoutDocs body = do
  old <- get
  modify (\st -> st { stNoDocs = True })
  a <- body
  modify (\st -> st { stNoDocs = stNoDocs old })
  pure a

-- ---------------------------------------------------------------------------
-- Tokens

-- | The spelling of a token in Haskell.
respell :: Token -> Text
respell t = case tokKind t of
  TkReservedOp | tokText t == ":" -> "::"
  TkVarSym | tokText t == "!=" -> "/="
  TkQVarSym | ".!=" `T.isSuffixOf` tokText t -> T.dropEnd 2 (tokText t) <> "/="
  TkBacktick | symbolic (backtickBody t) -> backtickBody t
  TkString -> T.concat (haskellStrings [tokText t])
  _ -> tokText t
  where
    -- a possibly qualified operator: the part after the last module qualifier
    symbolic body = case T.unsnoc body of
      Just (_, c) -> isSymChar c
      Nothing -> False

-- | Copy a token.
tok :: Token -> E ()
tok = tokWith id

-- | Copy a token under another spelling.
tokAs :: Text -> Token -> E ()
tokAs text = tokWith (\p -> p { pcText = text })

-- | A name in a non-expression position: a backtick escape is written bare.
nameTok :: Token -> E ()
nameTok t
  | tokKind t == TkBacktick = tokAs (backtickBody t) t
  | otherwise = tok t

-- | The name of a type or a constructor where it is used: `Unit` is `()`.
-- Where columns are kept it is as wide as the source, for the end of a span
-- GHC reports.
conTok :: Token -> E ()
conTok t
  | isUnitName t = asks envColumns >>= \columns -> tokAs (if columns then "(  )" else "()") t
  | otherwise = nameTok t

-- | Copy a token, adjusting the piece made for it.
tokWith :: (Piece -> Piece) -> Token -> E ()
tokWith f t = visit t $ unless (tokKind t `elem` [TkSemi, TkEOF]) $ do
  when (tokKind t == TkBacktick && backtickBody t `elem` haskellKeywords) $
    report (mkError "emit/escaped-keyword" (tokSpan t)
      ("`" <> backtickBody t <> "` is a reserved word in Haskell too and still cannot be used as a name after escaping; choose another name"))
  emitPiece (f (tokenPiece t))

-- Words that are reserved in Haskell 2010: escaping them in curly does not
-- make them usable as names.
haskellKeywords :: [Text]
haskellKeywords =
  [ "case", "class", "data", "default", "deriving", "do", "else", "foreign", "if", "import", "in"
  , "infix", "infixl", "infixr", "instance", "let", "module", "newtype", "of", "then", "type", "where" ]

-- | A token that leaves no text in the output.  Its Haddock comments are
-- still written.
dropTok :: Token -> E ()
dropTok t = visit t (pure ())

dropNode :: Node -> E ()
dropNode = mapM_ dropTok . nodeTokens

tokenPiece :: Token -> Piece
tokenPiece t =
  let p = piece (respell t) (tokenPos t)
  in case tokOcc t of
       OccPrefix -> p { pcPrefix = True, pcGlueNext = True }
       OccTight -> p { pcGlue = True, pcGlueNext = True }
       OccLoose -> p { pcSepNext = tokWsAfter t }
       OccNone -> case tokKind t of
         TkTick -> p { pcGlueNext = True }
         -- verbatim text over several lines stays where it is
         TkQuasiQuote -> p { pcForce = T.any (== '\n') (tokText t) }
         _ -> p

-- Mark the token as handled and write the Haddock comments in front of it.
visit :: Token -> E () -> E ()
visit t body = do
  modify (\s -> s { stSeen = IS.insert (tokIndex t) (stSeen s) })
  docsBefore t
  body

-- | Write the Haddock comments in front of a token, unless they have been
-- written already.
docsBefore :: Token -> E ()
docsBefore t = do
  st <- get
  before <- asks (\env -> [envTokens env ! (tokIndex t - 1) | tokIndex t > 0])
  before2 <- asks (\env -> [envTokens env ! (tokIndex t - 2) | tokIndex t > 1])
  -- an automatic semicolon stands between the previous token and its trivia
  let previous = if any tokAuto before then before2 else before
      comments = concatMap tokTrailing previous ++ tokLeading t
  unless (stNoDocs st || IS.member (tokIndex t) (stDocs st) || tokAuto t) $ do
    modify (\s -> s { stDocs = IS.insert (tokIndex t) (stDocs s) })
    mapM_ docComment comments

-- Doc comments: a run of `///` lines becomes `-- |` followed by `--` lines.
docComment :: Trivia -> E ()
docComment tr
  | triviaKind tr /= TrDocLine = pure ()
  | Just title <- sectionTitle tr = do
      here <- asks envSections
      when here $ emitPiece (line ("-- " <> title))
  | otherwise = do
      st <- get
      emitPiece (line ((if stLastDoc st == Just (posLine p - 1) then "--" else "-- |") <> body))
      modify (\s -> s { stLastDoc = Just (posLine p) })
  where
    p = spanStart (triviaSpan tr)
    body = T.dropWhileEnd (== '\r') (T.drop 3 (triviaText tr))
    line text = (piece text (posLine p, posCol p)) { pcEndsLine = True }

-- | The title of a section of the module's documentation: @\/\/\/ * Title@,
-- with more stars for a subsection.  The result includes the stars.
sectionTitle :: Trivia -> Maybe Text
sectionTitle tr
  | triviaKind tr == TrDocLine, not (T.null stars), " " `T.isPrefixOf` rest = Just (T.strip text)
  | otherwise = Nothing
  where
    text = T.dropWhile (== ' ') (T.drop 3 (triviaText tr))
    (stars, rest) = T.span (== '*') text
