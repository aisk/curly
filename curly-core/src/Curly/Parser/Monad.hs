-- |
-- Module      : Curly.Parser.Monad
-- Description : The parser's state monad, tree building and error recovery
--
-- Infrastructure of the hand-written recursive descent parser.
-- It knows nothing about curly's grammar, except for the context of
-- @yield@ that it carries:
--
-- * a cursor over the token array with bounded lookahead (no backtracking);
-- * tree building in the "checkpoint" style: parse functions append children
--   to the current frame, 'node' opens a frame, 'wrapFrom' turns the children
--   added since a 'mark' into a node (used for postfix chains and for
--   constructs whose kind is only known after their first part);
-- * error reporting with panic mode: after a syntax error further syntax
--   errors are suppressed until the parser resynchronises at a statement
--   boundary or at the closer of the bracket group it is in;
-- * recovery: skipped tokens are wrapped in 'KError' nodes, so the tree always
--   covers the whole input.
--
-- Bracket groups rely on the matching table the lexer computed: the
-- body of a group can never consume its closer, and whatever the body leaves
-- over is skipped up to that closer.
module Curly.Parser.Monad
  ( -- * Monad
    P
  , runP
  , Last (..)
    -- * Cursor
  , cur
  , peek
  , prevToken
  , tokensBefore
  , lookahead
  , position
  , atLimit
  , bump
  , bumpAs
  , bumpKeyword
    -- * Tree building
  , Mark
  , node
  , mark
  , wrapFrom
  , lastChild
  , relabelLast
  , lastNode
  , lastNodeBefore
    -- * Diagnostics
  , syntaxError
  , syntaxErrorAt
  , softError
  , reported
  , skipDeeperLines
  , itemColumn
  , softWarning
  , inPanic
  , clearPanic
  , diagnosticCount
  , setLast
  , getLast
    -- * Context
  , YieldCtx (..)
  , getYield
  , withYield
    -- * Groups, sequences, recovery
  , group
  , groupOpen
  , inBrackets
  , pSeqWith
  , skipToSync
  , skipGroupAsError
  ) where

import Control.Monad (unless, when)
import Data.Array (Array, bounds, (!))
import Data.Text (Text)

import Curly.Cst
import Curly.Diagnostic
import Curly.Position
import Curly.Token

-- | What the parser has just finished reading; used to pick targeted messages
-- for an unexpected token.
data Last = LNone | LExpr | LPat | LType
  deriving (Eq, Show)

data PS = PS
  { psPos      :: !Int
  , psFrame    :: [Child]      -- children of the node being built, reversed
  , psFrameLen :: !Int
  , psFrames   :: [([Child], Int)]
  , psDiags    :: [Diagnostic] -- reversed
  , psDiagN    :: !Int
  , psPanic    :: !Bool
  , psLimit    :: !Int         -- index of the closer of the innermost bracket group (or of EOF)
  , psInBrackets :: !Bool      -- the innermost group is ( ) or [ ] rather than { }
  , psLast     :: !Last
  , psYield    :: !YieldCtx
  }

newtype P a = P { unP :: Array Int Token -> PS -> (a, PS) }

instance Functor P where
  fmap f (P g) = P $ \e s -> case g e s of (a, s') -> (f a, s')

instance Applicative P where
  pure a = P $ \_ s -> (a, s)
  P f <*> P g = P $ \e s -> case f e s of
    (h, s1) -> case g e s1 of (a, s2) -> (h a, s2)

instance Monad P where
  P g >>= k = P $ \e s -> case g e s of (a, s1) -> unP (k a) e s1

-- | Run a parser over a token array that ends with 'TkEOF'.  Returns the
-- children of the root and the diagnostics in the order reported.
runP :: Array Int Token -> P a -> (a, [Child], [Diagnostic])
runP toks p =
  let s0 = PS { psPos = 0, psFrame = [], psFrameLen = 0, psFrames = [], psDiags = [], psDiagN = 0
              , psPanic = False, psLimit = snd (bounds toks), psInBrackets = False, psLast = LNone
              , psYield = YieldNone }
  in case unP (absorbErrors >> p) toks s0 of
       (a, s) -> (a, reverse (psFrame s), reverse (psDiags s))

get :: P PS
get = P $ \_ s -> (s, s)

modify :: (PS -> PS) -> P ()
modify f = P $ \_ s -> ((), f s)

tokens :: P (Array Int Token)
tokens = P $ \e s -> (e, s)

-- ---------------------------------------------------------------------------
-- Cursor

tokenAt :: Array Int Token -> Int -> Token
tokenAt arr i = arr ! max 0 (min (snd (bounds arr)) i)

-- | The current token.  Never a 'TkError' token: those are moved into the
-- tree as they are passed.
cur :: P Token
cur = P $ \e s -> (tokenAt e (psPos s), s)

-- | The token @k@ places after the current one (@peek 0 == cur@), skipping
-- lexical error tokens.
peek :: Int -> P Token
peek k0 = P $ \e s -> (go e (psPos s) k0, s)
  where
    go e i k
      | i >= snd (bounds e) = tokenAt e i
      | tokKind (e ! i) == TkError = go e (i + 1) k
      | k <= 0 = e ! i
      | otherwise = go e (i + 1) (k - 1)

-- | The token before the current one, if any (automatic semicolons included).
prevToken :: P (Maybe Token)
prevToken = P $ \e s -> (if psPos s > 0 then Just (e ! (psPos s - 1)) else Nothing, s)

-- | At most that many tokens in front of the cursor, the nearest first.
tokensBefore :: Int -> P [Token]
tokensBefore k = P $ \e s -> ([e ! i | i <- [psPos s - 1, psPos s - 2 .. max (fst (bounds e)) (psPos s - k)]], s)

-- | The tokens from the cursor up to the limit of the enclosing group (lazy).
lookahead :: P [Token]
lookahead = P $ \e s -> ([e ! i | i <- [psPos s .. min (psLimit s) (snd (bounds e)) - 1]], s)

position :: P Int
position = psPos <$> get

-- | Is the cursor at the closer of the enclosing group, or at end of input?
atLimit :: P Bool
atLimit = P $ \e s -> (psPos s >= psLimit s || tokKind (tokenAt e (psPos s)) == TkEOF, s)

pushChild :: Child -> PS -> PS
pushChild c s = s { psFrame = c : psFrame s, psFrameLen = psFrameLen s + 1 }

-- Move lexical error tokens at the cursor into the tree.
absorbErrors :: P ()
absorbErrors = P $ \e s -> ((), go e s)
  where
    go e s
      | psPos s < snd (bounds e), tokKind t == TkError =
          go e (pushChild (CNode (Node KError [CTok t])) s) { psPos = psPos s + 1 }
      | otherwise = s
      where t = e ! psPos s

-- | Append the current token to the tree and advance.  The end-of-input token
-- is never consumed this way.
bump :: P ()
bump = do
  P $ \e s ->
    let t = tokenAt e (psPos s)
    in if tokKind t == TkEOF then ((), s)
       else ((), (pushChild (CTok t) s) { psPos = psPos s + 1, psLast = LNone })
  absorbErrors

-- | Consume the current token wrapped in a node of its own.
bumpAs :: NodeKind -> P ()
bumpAs k = node k bump

-- | Take a word that is a keyword only in this place, as one.
bumpKeyword :: P ()
bumpKeyword = do
  t <- cur
  P $ \_ s -> ((), (pushChild (CTok t { tokKind = TkKeyword }) s) { psPos = psPos s + 1, psLast = LNone })
  absorbErrors

-- ---------------------------------------------------------------------------
-- Tree building

-- | Build a node from everything the body appends.
node :: NodeKind -> P a -> P a
node k (P f) = P $ \e s ->
  let s1 = s { psFrame = [], psFrameLen = 0, psFrames = (psFrame s, psFrameLen s) : psFrames s }
  in case f e s1 of
       (a, s2) -> case psFrames s2 of
         ((parent, len) : rest) ->
           (a, s2 { psFrame = CNode (Node k (reverse (psFrame s2))) : parent
                  , psFrameLen = len + 1, psFrames = rest })
         [] -> (a, s2)

newtype Mark = Mark Int

-- | Remember the current end of the frame.
mark :: P Mark
mark = Mark . psFrameLen <$> get

-- | Wrap the children appended since the mark into one node.
wrapFrom :: Mark -> NodeKind -> P ()
wrapFrom (Mark m) k = modify $ \s ->
  let n = psFrameLen s - m
      (inner, outer) = splitAt n (psFrame s)
  in s { psFrame = CNode (Node k (reverse inner)) : outer, psFrameLen = m + 1 }

-- | The child appended last.
lastChild :: P (Maybe Child)
lastChild = (\s -> case psFrame s of (c : _) -> Just c; [] -> Nothing) <$> get

-- | The child appended last, if it is a node.
lastNode :: P (Maybe Node)
lastNode = (\c -> case c of Just (CNode n) -> Just n; _ -> Nothing) <$> lastChild

-- | The node appended last, with tokens behind it or not.
lastNodeBefore :: P (Maybe Node)
lastNodeBefore = (\s -> case [n | CNode n <- psFrame s] of (n : _) -> Just n; [] -> Nothing) <$> get

-- | Change the kind of the node appended last.
relabelLast :: NodeKind -> P ()
relabelLast k = modify $ \s -> case psFrame s of
  (CNode n : rest) -> s { psFrame = CNode n { nodeKind = k } : rest }
  _ -> s

-- ---------------------------------------------------------------------------
-- Diagnostics

-- | Report a syntax error at a span and enter panic mode; ignored while in
-- panic mode.
syntaxErrorAt :: Text -> Span -> Text -> P ()
syntaxErrorAt rule sp msg = modify $ \s ->
  if psPanic s then s
  else s { psDiags = mkError rule sp msg : psDiags s, psDiagN = psDiagN s + 1, psPanic = True }

-- | Enter panic mode without a diagnostic: for what the lexer has reported
-- already.
reported :: P ()
reported = modify $ \s -> s { psPanic = True }

-- | 'syntaxErrorAt' the current token.
syntaxError :: Text -> Text -> P ()
syntaxError rule msg = do
  t <- cur
  before <- prevToken
  -- at the end of the file, point at the end of the last token rather than
  -- at the empty line after it
  let sp = case before of
        Just b | tokKind t == TkEOF -> pointSpan (spanEnd (tokSpan b))
        _ -> tokSpan t
  syntaxErrorAt rule sp msg

-- | Report an error that does not disturb parsing (a post-parse check): it is
-- reported even in panic mode and does not start one.
softError :: Text -> Span -> Text -> P ()
softError rule sp msg = modify $ \s -> s { psDiags = mkError rule sp msg : psDiags s, psDiagN = psDiagN s + 1 }

softWarning :: Text -> Span -> Text -> P ()
softWarning rule sp msg = modify $ \s -> s { psDiags = mkWarning rule sp msg : psDiags s, psDiagN = psDiagN s + 1 }

inPanic :: P Bool
inPanic = psPanic <$> get

clearPanic :: P ()
clearPanic = modify $ \s -> s { psPanic = False }

-- | Number of diagnostics reported so far.
diagnosticCount :: P Int
diagnosticCount = psDiagN <$> get

setLast :: Last -> P ()
setLast l = modify $ \s -> s { psLast = l }

getLast :: P Last
getLast = psLast <$> get

-- | What a @yield@ at the cursor would belong to.  The one piece of context
-- the parser carries: @yield@ is a keyword only in the body of a loop whose
-- value is used.
data YieldCtx
  = YieldNone           -- ^ no loop around it
  | YieldStatementLoop  -- ^ a loop that is a statement, and has no value
  | YieldBranchLoop     -- ^ a loop that is a branch of a statement
  | YieldLoop           -- ^ the body of a collecting loop
  | YieldFunction       -- ^ a function inside the body of a collecting loop
  | YieldBlock          -- ^ a block of its own inside the body of a collecting loop
  deriving (Eq, Show)

getYield :: P YieldCtx
getYield = psYield <$> get

-- | Run a parser with another context for @yield@.
withYield :: (YieldCtx -> YieldCtx) -> P a -> P a
withYield f body = do
  old <- getYield
  modify $ \s -> s { psYield = f old }
  a <- body
  modify $ \s -> s { psYield = old }
  pure a

-- ---------------------------------------------------------------------------
-- Groups, sequences, recovery

-- | Is the innermost enclosing group a @( )@, @[ ]@ or @\< >@ (as opposed to
-- a @{ }@ or the top level)?
inBrackets :: P Bool
inBrackets = psInBrackets <$> get

-- | Parse a bracket group.  The cursor must be on the opener.  The body is
-- parsed with the matching closer as its limit; tokens it leaves over are
-- reported once (by @leftover@) and skipped into a 'KError' node.  An opener
-- without a match (the lexer has already reported it) gets no limit and no
-- closer.
group :: P () -> P a -> P a
group leftover body = do
  closed <- (tokMatch <$> cur)
  a <- groupOpen leftover body
  when (closed >= 0) bump
  pure a

-- | 'group' without reading the closer.
groupOpen :: P () -> P a -> P a
groupOpen leftover body = do
  open <- cur
  bump
  s0 <- get
  let m = tokMatch open
      bracketed = tokKind open /= TkOpenBrace
  if m < 0
    then do
      modify $ \s -> s { psInBrackets = bracketed }
      a <- body
      modify $ \s -> s { psInBrackets = psInBrackets s0 }
      pure a
    else do
      modify $ \s -> s { psLimit = m, psInBrackets = bracketed }
      a <- body
      p <- position
      when (p < m) $ do
        leftover
        skipRange m
      modify $ \s -> s { psLimit = psLimit s0, psInBrackets = psInBrackets s0, psPanic = False }
      pure a

-- Wrap the tokens from the cursor up to (not including) index @m@ in a KError node.
skipRange :: Int -> P ()
skipRange m = do
  toks <- tokens
  modify $ \s ->
    if psPos s >= m then s
    else (pushChild (CNode (Node KError [CTok (toks ! i) | i <- [psPos s .. m - 1]])) s) { psPos = m }
  absorbErrors

-- | Skip to the next synchronisation point: a @;@ on this level, the limit of
-- the enclosing group, or end of input.  Matched bracket groups are skipped
-- as a whole.  The skipped tokens become one 'KError' node.
skipToSync :: P ()
skipToSync = do
  toks <- tokens
  s <- get
  let lim = psLimit s
      go i
        | i >= lim = i
        | otherwise =
            let t = toks ! i
            in case tokKind t of
                 TkSemi -> i
                 TkEOF -> i
                 _ | isOpener (tokKind t), tokMatch t > i, tokMatch t < lim -> go (tokMatch t + 1)
                   | otherwise -> go (i + 1)
  skipRange (go (psPos s))

-- | After an item that could not be parsed: skip what is left of it, and
-- the lines after it that start further to the right than the given
-- column.  They are taken for the rest of the item, as the lines of a
-- Haskell @case@ or @where@ are, and get no diagnostics of their own.
skipDeeperLines :: Int -> P ()
skipDeeperLines col = do
  toks <- tokens
  s <- get
  let lim = psLimit s
      sync i
        | i >= lim = i
        | otherwise =
            let t = toks ! i
            in case tokKind t of
                 TkSemi -> i
                 TkEOF -> i
                 _ | isOpener (tokKind t), tokMatch t > i, tokMatch t < lim -> sync (tokMatch t + 1)
                   | otherwise -> sync (i + 1)
      semis i | i < lim, tokKind (toks ! i) == TkSemi = semis (i + 1)
              | otherwise = i
      deeper t = tokKind t /= TkEOF && tokFirstOnLine t && posCol (spanStart (tokSpan t)) > col
      go i = let j = semis i
             in if j > i && j < lim && deeper (toks ! j) then go (sync j) else i
      end = go (sync (psPos s))
  when (end > psPos s) (skipRange end)

-- | The column at which the item under the cursor starts: that of the
-- first token after the last @;@ of this level in front of the cursor.
itemColumn :: P Int
itemColumn = do
  toks <- tokens
  s <- get
  let (lo, _) = bounds toks
      back i
        | i < lo = lo
        | otherwise =
            let t = toks ! i
            in if tokKind t == TkSemi then i + 1
               else if tokMatch t >= lo && tokMatch t < i then back (tokMatch t - 1)
               else back (i - 1)
  pure (posCol (spanStart (tokSpan (toks ! back (psPos s - 1)))))

-- | Skip the bracket group starting at the cursor (opener through its matching
-- closer) into a 'KError' node; does nothing if the opener has no match.
skipGroupAsError :: P ()
skipGroupAsError = do
  t <- cur
  when (tokMatch t > tokIndex t) $ skipRange (tokMatch t + 1)

-- | A sequence of items separated by semicolons, up to the limit
-- of the enclosing group.  Each item starts outside panic mode.  After an
-- item, anything before the next @;@ is reported by @leftover@ and skipped.
-- The item parser threads a state through the sequence.
pSeqWith :: P () -> (s -> P s) -> s -> P s
pSeqWith leftover item = loop
  where
    loop st = do
      skipSemis
      end <- atLimit
      if end then pure st
      else do
        clearPanic
        st' <- item st
        t <- cur
        stop <- atLimit
        unless (stop || tokKind t == TkSemi) $ do
          leftover
          skipToSync
        loop st'
    skipSemis = do
      t <- cur
      end <- atLimit
      when (not end && tokKind t == TkSemi) (bump >> skipSemis)
