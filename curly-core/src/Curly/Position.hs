-- |
-- Module      : Curly.Position
-- Description : Source positions and spans
--
-- Positions follow GHC's convention:
-- lines and columns are 1-based, a column counts code points, and a tab moves
-- to the next column of the form @8k+1@.  Every position also carries the
-- 0-based code point offset into the source text, which is what the emitter
-- and the formatter slice the source with.
module Curly.Position
  ( Pos (..)
  , Span (..)
  , startPos
  , advanceChar
  , advanceText
  , pointSpan
  , spanUnion
  , spanLength
  ) where

import Data.Text (Text)
import qualified Data.Text as T

-- | A position in the source text.
data Pos = Pos
  { posLine   :: !Int  -- ^ 1-based line
  , posCol    :: !Int  -- ^ 1-based column (code points; tab stops at 8k+1)
  , posOffset :: !Int  -- ^ 0-based offset in code points
  } deriving (Eq, Ord, Show)

-- | A half-open range @[spanStart, spanEnd)@.
data Span = Span
  { spanStart :: !Pos
  , spanEnd   :: !Pos
  } deriving (Eq, Ord, Show)

startPos :: Pos
startPos = Pos 1 1 0

-- | Advance a position over one character.
advanceChar :: Char -> Pos -> Pos
advanceChar c (Pos l col o) = case c of
  '\n' -> Pos (l + 1) 1 (o + 1)
  '\t' -> Pos l (((col - 1) `div` 8 + 1) * 8 + 1) (o + 1)
  _    -> Pos l (col + 1) (o + 1)

-- | Advance a position over a piece of text.
advanceText :: Text -> Pos -> Pos
advanceText t p = T.foldl' (flip advanceChar) p t

-- | The empty span at a position.
pointSpan :: Pos -> Span
pointSpan p = Span p p

-- | The smallest span covering both arguments.
spanUnion :: Span -> Span -> Span
spanUnion (Span a b) (Span c d) = Span (min a c) (max b d)

-- | Length of a span in code points.
spanLength :: Span -> Int
spanLength (Span a b) = posOffset b - posOffset a
