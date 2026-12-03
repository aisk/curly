-- |
-- Module      : Curly.Emit.Monad
-- Description : State of the tree walk and the token-level primitives
--
-- The tree walk visits every token of the syntax tree exactly once and says
-- what becomes of it: copied ('tok'), respelled ('tokAs'), or dropped
-- ('dropTok').  The primitives in this module turn that into 'Piece's and
-- take care of everything that hangs on a token rather than on a construct:
--
-- * the fixed respellings (@:@ and @::@ swapped, a symbolic name in
--   backticks written bare), and the escaped names that are reserved words
--   of Haskell too;
-- * the lexical constraints of the sensitive symbols (E4), taken from
--   the occurrence class the lexer recorded;
-- * Haddock comments in the token's trivia, which are written at
--   their own position; ordinary comments are not written at all;
-- * the separator after a raw declaration block (rule 5 of "Curly.Emit.Raw").
--
-- 'runE' checks afterwards that no token was skipped or visited twice: a
-- construct the walk handles wrongly shows up as an @internal/...@
-- diagnostic instead of as silently missing code.
module Curly.Emit.Monad
  ( E
  , runE
  , EmitEnv (..)
    -- * Tokens
  , tok
  , tokAs
  , tokWith
  , dropTok
  , nameTok
  , respell
    -- * Synthesized text
  , lead
  , trail
  , emitPiece
  , anchoredAt
  , parens
    -- * Scopes and state
  , inSignature
  , withoutDocs
  , freshArg
  , report
  , recursiveDoOn
  , cppOn
  , emitExprNode
  , setRawSeparator
  , RawSeparator (..)
  , tokenPos
  ) where

import Control.Monad (when)
import Data.Array (Array, bounds, (!))
import qualified Data.IntSet as IS
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst (Node)
import Curly.Diagnostic
import Curly.Emit.Piece
import Curly.Lexer (isSymChar)
import Curly.Position
import Curly.Token

data EmitEnv = EmitEnv
  { envTokens      :: Array Int Token
  , envRecursiveDo :: !Bool
    -- ^ @RecursiveDo@ is on in the generated file: @mdo@ and @rec@ are
    -- keywords in its raw blocks
  , envCpp         :: !Bool
    -- ^ @CPP@ is on: a raw block can hold preprocessor directives
  , envExpr        :: Node -> E ()
    -- ^ the walk over an expression, for the places where the walk over a
    -- type meets one (a splice)
  }

-- | What the walk has to know to place the @;@ after a raw declaration block
-- whose text leaves an implicit layout block open (rule 5 of "Curly.Emit.Raw").
data RawSeparator = RawSeparator
  { rsBaseCol   :: !Int          -- ^ the base column @c@ of the block
  , rsEndLine   :: !Int          -- ^ the line the block's closing delimiter is on
  , rsCloseOwn  :: !(Maybe Int)  -- ^ the column of the closing delimiter if it stands alone on its line
  , rsSpan      :: !Span
  }

data St = St
  { stPieces  :: [Piece]            -- reversed
  , stArg     :: !Int
  , stSeen    :: !IS.IntSet
  , stTwice   :: [Int]
  , stPending :: [Trivia]           -- trailing Haddock comments of the last token, not yet written
  , stLastDoc :: !(Maybe (TriviaKind, Int))
  , stSig     :: !Bool
  , stNoDocs  :: !Bool
  , stRawSep  :: !(Maybe RawSeparator)
  , stDiags   :: [Diagnostic]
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
-- every token exactly once.
runE :: EmitEnv -> E () -> ([Piece], [Diagnostic])
runE env walk =
  let ((), st) = unE (walk >> flushPending) env (St [] 0 IS.empty [] [] Nothing False False Nothing [])
      (lo, hi) = bounds (envTokens env)
      missing = [i | i <- [lo .. hi], not (IS.member i (stSeen st))]
      internal what i =
        let t = envTokens env ! i
        in mkError "internal/token-coverage" (tokSpan t)
             ("emitter internal error: token " <> T.pack (show (tokText t)) <> " " <> what <> "; please report this issue")
      coverage = map (internal "was not handled") (take 3 missing) ++ map (internal "was handled twice") (take 3 (reverse (stTwice st)))
  in (reverse (stPieces st), reverse (stDiags st) ++ coverage)

recursiveDoOn :: E Bool
recursiveDoOn = E (\env st -> (envRecursiveDo env, st))

cppOn :: E Bool
cppOn = E (\env st -> (envCpp env, st))

-- | Emit an expression node from outside the expression walk.
emitExprNode :: Node -> E ()
emitExprNode n = E (\env st -> unE (envExpr env n) env st)

report :: Diagnostic -> E ()
report d = modify (\st -> st { stDiags = d : stDiags st })

tokenPos :: Token -> (Int, Int)
tokenPos t = let p = spanStart (tokSpan t) in (posLine p, posCol p)

-- ---------------------------------------------------------------------------
-- Pieces

-- | Append a piece.  Inside 'inSignature' it is marked as signature text.
emitPiece :: Piece -> E ()
emitPiece p = modify (\st -> st { stPieces = p { pcSig = pcSig p || stSig st } : stPieces st })

-- | Synthesized text written directly before the next anchored piece.
lead :: Text -> E ()
lead t = clearRawSep >> emitPiece (leadPiece t)

-- | Synthesized text written directly after what precedes it.
trail :: Text -> E ()
trail t = clearRawSep >> emitPiece (trailPiece t)

-- | Synthesized text that stands for a source position.
anchoredAt :: (Int, Int) -> Text -> E ()
anchoredAt pos t = clearRawSep >> emitPiece (piece t pos)

-- | Synthesized parentheses around a part of the output.
parens :: E a -> E a
parens body = do
  lead "("
  a <- body
  trail ")"
  pure a

clearRawSep :: E ()
clearRawSep = modify (\st -> st { stRawSep = Nothing })

setRawSeparator :: RawSeparator -> E ()
setRawSeparator rs = modify (\st -> st { stRawSep = Just rs })

-- | Pieces produced by the action belong to a synthesized signature: the
-- layout pass may move the mapped line backwards for them (E1), and Haddock
-- comments between them are not written.
inSignature :: E a -> E a
inSignature body = do
  old <- get
  modify (\st -> st { stSig = True, stNoDocs = True })
  a <- body
  modify (\st -> st { stSig = stSig old, stNoDocs = stNoDocs old })
  pure a

withoutDocs :: E a -> E a
withoutDocs body = do
  old <- get
  modify (\st -> st { stNoDocs = True })
  a <- body
  modify (\st -> st { stNoDocs = stNoDocs old })
  pure a

-- | The next placeholder parameter (E7): numbered through the whole file.
freshArg :: E Text
freshArg = do
  modify (\st -> st { stArg = stArg st + 1 })
  st <- get
  pure ("__arg" <> T.pack (show (stArg st)))

-- ---------------------------------------------------------------------------
-- Tokens

-- | The spelling of a token in Haskell.
respell :: Token -> Text
respell t = case tokKind t of
  TkReservedOp | tokText t == ":" -> "::"
  TkConSym | tokText t == "::" -> ":"
  TkBacktick | symbolic (backtickBody t) -> backtickBody t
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

-- | Copy a token, adjusting the piece made for it.
tokWith :: (Piece -> Piece) -> Token -> E ()
tokWith f t = visit t $ case tokKind t of
  TkSemi -> semicolon t
  TkEOF -> pure ()
  _ -> do
    recursiveDo <- recursiveDoOn
    when (tokKind t == TkBacktick && backtickBody t `elem` haskellKeywords) $
      report (mkError "emit/escaped-keyword" (tokSpan t)
        ("`" <> backtickBody t <> "` is a reserved word in Haskell too and still cannot be used as a name after escaping; choose another name"))
    -- `mdo` and `rec` are ordinary names in Haskell unless RecursiveDo is on
    when (tokKind t == TkBacktick && recursiveDo && backtickBody t `elem` ["mdo", "rec"]) $
      report (mkError "emit/escaped-keyword" (tokSpan t)
        ("`" <> backtickBody t <> "` is a reserved word in Haskell where `RecursiveDo` is on, and this file switches it on (by using `mdo` or `rec`, or in its header), so it cannot be used as a name here even after escaping; choose another name"))
    clearRawSep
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

tokenPiece :: Token -> Piece
tokenPiece t =
  let p = piece (respell t) (tokenPos t)
  in case tokOcc t of
       OccPrefix -> p { pcPrefix = True, pcGlueNext = True }
       OccTight -> p { pcGlue = True, pcGlueNext = True }
       OccLoose -> p { pcSepNext = tokWsAfter t }
       OccNone -> case tokKind t of
         TkTick -> p { pcGlueNext = True }
         -- a label or an implicit parameter must not touch an operand before
         -- it, and `#)` must not become the hash of a MagicHash name
         TkLabel -> p { pcPrefix = True }
         TkImplicitParam -> p { pcPrefix = True }
         TkCloseUnboxed -> p { pcPrefix = True }
         -- verbatim text over several lines stays where it is
         TkQuasiQuote -> p { pcForce = T.any (== '\n') (tokText t) }
         -- a directive is a line of its own
         TkCppDirective -> p { pcOwnLine = True, pcEndsLine = True }
         _ -> p

-- Mark the token as handled and write the Haddock comments around it.
visit :: Token -> E () -> E ()
visit t body = do
  st <- get
  let i = tokIndex t
  modify (\s -> if IS.member i (stSeen s) then s { stTwice = i : stTwice s } else s { stSeen = IS.insert i (stSeen s) })
  -- an automatic semicolon goes in front of the comments that trail the
  -- token before it, or `x -- ^ doc;` would lose the semicolon
  if tokAuto t
    then body >> flushPending
    else do
      flushPending
      mapM_ docComment (docs (tokLeading t))
      -- a `//^` line continues the one above it only when no token stands
      -- between the two: after a token it documents another item
      modify (\s -> s { stLastDoc = Nothing })
      body
      modify (\s -> s { stPending = if stNoDocs st then [] else docs (tokTrailing t) })
  where
    docs = filter (\tr -> triviaKind tr `elem` [TrDocLine, TrDocAfter, TrDocBlock])

flushPending :: E ()
flushPending = do
  st <- get
  modify (\s -> s { stPending = [] })
  mapM_ docComment (stPending st)

-- Doc comments: `///` runs become `-- |` followed by `--` lines, `//^` becomes
-- `-- ^`, `/** */` becomes `{-| -}`.
docComment :: Trivia -> E ()
docComment tr = do
  st <- get
  let p = spanStart (triviaSpan tr)
      text = triviaText tr
      continues k = stLastDoc st == Just (k, posLine p - 1)
      lineDoc marker k =
        let body = T.dropWhileEnd (== '\r') (T.drop 3 text)
        in (piece ((if continues k then "--" else marker) <> body) (posLine p, posCol p)) { pcEndsLine = True }
      out = case triviaKind tr of
        TrDocLine -> Just (lineDoc "-- |" TrDocLine)
        TrDocAfter -> Just (lineDoc "-- ^" TrDocAfter)
        TrDocBlock -> Just (piece ("{-|" <> blockBody (T.dropEnd 2 (T.drop 3 text)) <> "-}") (posLine p, posCol p))
        _ -> Nothing
  if stNoDocs st then pure () else case out of
    Nothing -> pure ()
    Just pc -> do
      emitPiece pc
      modify (\s -> s { stLastDoc = Just (triviaKind tr, posLine (spanEnd (triviaSpan tr))) })
  where
    -- the body must neither end the comment early nor nest: literal Haskell
    -- comment brackets are broken up, curly's nested brackets are translated
    blockBody = T.replace "*/" "-}" . T.replace "/*" "{-" . guardEnd . T.replace "-}" "- }" . T.replace "{-" "{ -"
    guardEnd b = if "-" `T.isSuffixOf` b then b <> " " else b

-- An explicit semicolon is an ordinary token; an automatic one is written
-- directly after the previous token.  After a raw declaration block that
-- leaves a layout block open, the semicolon has to be the first token of a
-- line, at or left of the block's base column (rule 5 of "Curly.Emit.Raw").
semicolon :: Token -> E ()
semicolon t = do
  st <- get
  env <- E (\e s -> (e, s))
  let before = envTokens env ! max (fst (bounds (envTokens env))) (tokIndex t - 1)
  case stRawSep st of
    -- the separator after a preprocessor directive: the one before the
    -- directive has ended the item, and the line of the directive is taken
    _ | tokAuto t, tokKind before == TkCppDirective -> clearRawSep
    Nothing
      | tokAuto t -> emitPiece (trailPiece ";")
      | otherwise -> emitPiece (piece ";" (tokenPos t))
    Just rs -> do
      clearRawSep
      let toks = envTokens env
          next = toks ! min (snd (bounds toks)) (tokIndex t + 1)
          firstDoc = [ spanStart (triviaSpan tr) | tr <- tokLeading next
                     , triviaKind tr `elem` [TrDocLine, TrDocAfter, TrDocBlock] ]
          (nl, nc) = case firstDoc of
            (p : _) | not (stNoDocs st) -> (posLine p, posCol p)
            _ -> tokenPos next
          closes = tokKind next `elem` [TkCloseBrace, TkEOF]
      case rsCloseOwn rs of
        Just col -> emitPiece (piece ";" (rsEndLine rs, min col (rsBaseCol rs))) { pcForce = True }
        Nothing
          | nl > rsEndLine rs ->
              emitPiece (piece ";" (nl, max 1 (min (rsBaseCol rs) (nc - 1)))) { pcForce = True, pcForceNext = True }
          | closes -> pure ()
          | otherwise -> report (mkError "raw/code-after-block" (rsSpan rs)
              "the content of the raw block has an unclosed layout block (no explicit braces after `where`, `do`, `of` or `let`), so no code may follow its `|]` on the same line: put the `|]` on a line of its own, or break the line after it")
