-- |
-- Module      : Curly.Emit.Piece
-- Description : The interface between the tree walk and the layout pass
--
-- The emitter works in two steps:
--
-- 1. the tree walk ("Curly.Emit.Tree") turns the syntax tree into a flat list
--    of 'Piece's: every source token once (copied, respelled or dropped) with
--    synthesized text in between;
-- 2. the layout pass ("Curly.Emit.Layout") writes the pieces out, putting
--    every anchored piece on its source line (E1) and column (E2) and keeping
--    tokens from gluing together (E3, E4).
--
-- A piece therefore says /what/ is written and which lexical constraints it
-- has; it never contains padding or position pragmas.
module Curly.Emit.Piece
  ( Piece (..)
  , Attach (..)
  , piece
  , leadPiece
  , trailPiece
  ) where

import Data.Text (Text)

-- | Where an unanchored piece goes.
data Attach
  = Trail   -- ^ written at once, directly after what precedes it
  | Lead    -- ^ kept back and written directly before the next anchored piece
  deriving (Eq, Show)

data Piece = Piece
  { pcText      :: !Text
  , pcAnchor    :: !(Maybe (Int, Int))
    -- ^ the source line and column the first character must be reported at
  , pcAttach    :: !Attach     -- ^ only for pieces without an anchor
  , pcGlue      :: !Bool
    -- ^ must directly follow the previous output character: no blank and no
    -- pragma in between (a tight symbol, the operand of a prefix symbol; E4)
  , pcGlueNext  :: !Bool       -- ^ the next piece is glued to this one
  , pcPrefix    :: !Bool
    -- ^ a prefix occurrence of a sensitive symbol: must not directly follow a
    -- closing character (E4); a pragma in between is enough
  , pcSepNext   :: !Bool
    -- ^ a loose symbol that had whitespace after it: the next piece must not
    -- touch it
  , pcNoPragma  :: !Bool
    -- ^ no pragma directly before this piece: the @{@ after a layout keyword
    -- (E2); its column is allowed to drift
  , pcSig       :: !Bool
    -- ^ part of a synthesized signature (E1): the only place where the mapped
    -- line may go backwards
  , pcForce     :: !Bool
    -- ^ restore the column in every position mode: required for correctness,
    -- not just for diagnostics (multi-line raw blocks)
  , pcForceNext :: !Bool       -- ^ the next anchored piece is forced
  , pcEndsLine  :: !Bool       -- ^ a line comment: nothing may follow on the same physical line
  , pcOwnLine   :: !Bool
    -- ^ a preprocessor directive: it starts in the first column of a
    -- physical line, whatever has been written on that line before
  } deriving (Eq, Show)

-- | A piece anchored at a source position.
piece :: Text -> (Int, Int) -> Piece
piece t pos = Piece
  { pcText = t, pcAnchor = Just pos, pcAttach = Trail, pcGlue = False, pcGlueNext = False
  , pcPrefix = False, pcSepNext = False, pcNoPragma = False, pcSig = False, pcForce = False
  , pcForceNext = False, pcEndsLine = False, pcOwnLine = False }

leadPiece, trailPiece :: Text -> Piece
leadPiece t = (piece t (0, 0)) { pcAnchor = Nothing, pcAttach = Lead }
trailPiece t = (piece t (0, 0)) { pcAnchor = Nothing, pcAttach = Trail }
