-- |
-- Module      : Curly.Parser.Monad
-- Description : The parser's state monad, tree building and error recovery
--
-- Infrastructure of the hand-written recursive descent parser.
-- It knows nothing about curly's grammar:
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
  , extOn
  , inQuotation
  , quoted
  , Last (..)
    -- * Cursor
  , cur
  , peek
  , prevToken
  , lookahead
  , position
  , atLimit
  , bump
  , bumpAs
    -- * Tree building
  , Mark
  , node
  , mark
  , wrapFrom
  , lastChild
  , relabelLast
    -- * Diagnostics
  , syntaxError
  , syntaxErrorAt
  , softError
  , softWarning
  , inPanic
  , clearPanic
  , diagnosticCount
  , setLast
  , getLast
    -- * Groups, sequences, recovery
  , group
  , inBrackets
  , pSeqWith
  , skipToSync
  , skipGroupAsError
  ) where

import Control.Monad (unless, when)
import Data.Array (Array, bounds, (!))
import qualified Data.Set as S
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
  , psExts     :: !(S.Set Text)  -- the extensions the lexer found switched on
  , psQuotes   :: !Int           -- the number of quotation brackets around the position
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
runP :: S.Set Text -> Array Int Token -> P a -> (a, [Child], [Diagnostic])
runP exts toks p =
  let s0 = PS { psPos = 0, psFrame = [], psFrameLen = 0, psFrames = [], psDiags = [], psDiagN = 0
              , psPanic = False, psLimit = snd (bounds toks), psInBrackets = False, psLast = LNone, psExts = exts, psQuotes = 0 }
  in case unP (absorbErrors >> p) toks s0 of
       (a, s) -> (a, reverse (psFrame s), reverse (psDiags s))

get :: P PS
get = P $ \_ s -> (s, s)

-- | Is the extension on in this file (by its header or from outside)?
extOn :: Text -> P Bool
extOn e = S.member e . psExts <$> get

-- | Is the position inside a quotation bracket?
inQuotation :: P Bool
inQuotation = (> 0) . psQuotes <$> get

-- | Run a parser for the content of a quotation bracket.
quoted :: P a -> P a
quoted p = do
  modify (\s -> s { psQuotes = psQuotes s + 1 })
  r <- p
  modify (\s -> s { psQuotes = psQuotes s - 1 })
  pure r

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
  open <- cur
  bump
  s0 <- get
  let m = tokMatch open
      -- the declarations of `[d| … |]` are separated like those in braces
      bracketed = not (tokKind open == TkOpenBrace || (tokKind open == TkThOpen && tokText open == "[d|"))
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
      bump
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
      t0 <- cur
      if end then pure st
      -- a preprocessor directive stands between items, whatever the items are
      else if tokKind t0 == TkCppDirective then bumpAs KDCpp >> loop st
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
