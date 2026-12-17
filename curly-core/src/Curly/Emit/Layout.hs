-- |
-- Module      : Curly.Emit.Layout
-- Description : The layout pass: lines, columns and separators
--
-- Turns the piece list of the tree walk into text.  Nothing in here knows
-- about syntactic constructs, and the pieces may come in any order: the pass
-- follows the position GHC assigns to the next character and corrects it
-- when the next piece comes from somewhere else.
--
-- * The first physical line is the @LINE@ pragma of the file.  An anchored
--   piece is written on its source line: forward by newlines, backward by a
--   @LINE@ pragma on a physical line of its own.
--
-- * An anchored piece is written at its source column: by padding when the
--   output is to the left of it, by @{-\# COLUMN n \#-}@ when the output has
--   drifted to the right.
--
-- * The unit is the glued group (@r.x@, @-x@, @!x@, @x\@p@): no pragma and no
--   line break is written inside of one, nor between a layout keyword and
--   its @{@.  Those pieces drift.
--
-- [E3] Two pieces never touch when their adjacent characters would lex as
--      one token or as a comment delimiter.
--
-- [E4] A glued piece touches its predecessor; a prefix symbol never follows
--      a closing character directly; a loose symbol that was followed by
--      whitespace still is.  Pragmas count as whitespace on both sides.
--
-- Pieces without an anchor are written where the output stands ('Trail') or
-- directly in front of the next anchored piece ('Lead'), so that synthesized
-- parentheses and lambda heads use up the room the deleted source tokens
-- left behind before any pragma is needed.
module Curly.Emit.Layout
  ( LayoutOptions (..)
  , Positions (..)
  , LayoutStats (..)
  , layoutPieces
  ) where

import Data.Char (isAlphaNum, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as B

import Curly.Emit.Piece
import Curly.Lexer (isSymChar)

-- | Which position pragmas are written (@--positions@).
data Positions
  = PositionsFull    -- ^ the file header, every @COLUMN@, and @LINE@ inside synthesized signatures
  | PositionsHeader  -- ^ the file header only: columns are approximate
  deriving (Eq, Show)

data LayoutOptions = LayoutOptions
  { loLinePath  :: !Text       -- ^ the path written into every @LINE@ pragma, verbatim
  , loPositions :: !Positions
  , loLanguage  :: ![Text]     -- ^ extensions of the automatic @LANGUAGE@ pragma
  , loCpp       :: !Bool
    -- ^ the output goes through the C preprocessor: lines are set with
    -- @\#line@ directives, which survive it, instead of @LINE@ pragmas
  }

data LayoutStats = LayoutStats
  { lsColumnPragmas :: !Int
  , lsLinePragmas   :: !Int   -- ^ without the file header
  , lsDrifted       :: !Int   -- ^ anchored pieces that are not at their column
  } deriving (Eq, Show)

data L = L
  { lOut   :: !B.Builder
  , lLine  :: !Int       -- mapped line of the next character
  , lCol   :: !Int       -- virtual column of the next character
  , lLast  :: !Char      -- last character written; ' ' after a pragma, '\n' at a line start
  , lPend  :: [Piece]    -- leads waiting for the next anchored piece
  , lGlue  :: !Bool
  , lSep   :: !Bool
  , lForce :: !Bool
  , lBreak :: !Bool      -- a line comment was written: break the line before anything else
  , lStats :: !LayoutStats
  }

layoutPieces :: LayoutOptions -> [Piece] -> (Text, LayoutStats)
layoutPieces opts pieces =
  let l0 = L mempty 1 1 '\n' [] False False False False (LayoutStats 0 0 0)
      l1 | loCpp opts, null (loLanguage opts) = raw (linePragma 1 <> "\n") l0 { lLine = 0 }
         -- the automatic pragma on a line of its own in front of the directive
         | loCpp opts = raw (language <> "\n" <> linePragma 1 <> "\n") l0 { lLine = -1 }
         | otherwise = (raw (linePragma 1 <> "\n" <> language) l0 { lLine = 0 })
                         { lLast = if null (loLanguage opts) then '\n' else ' ' }
      l2 = flush (foldl step l1 pieces)
      l3 = if lLast l2 == '\n' then l2 else raw "\n" l2
  in (TL.toStrict (B.toLazyText (lOut l3)), lStats l3)
  where
    full = loPositions opts == PositionsFull

    linePragma :: Int -> Text
    linePragma n
      | loCpp opts = "#line " <> T.pack (show n) <> " \"" <> loLinePath opts <> "\""
      | otherwise = "{-# LINE " <> T.pack (show n) <> " \"" <> loLinePath opts <> "\" #-}"

    language
      | null (loLanguage opts) = ""
      | otherwise = "{-# LANGUAGE " <> T.intercalate ", " (loLanguage opts) <> " #-}"

    step l p = case pcAnchor p of
      Just (ln, _) | pcOwnLine p -> ownLine l p ln
      Just pos | full || not (pcSig p) -> place l p pos
      _ | pcAttach p == Lead, pcAnchor p == Nothing, not (lGlue l) -> l { lPend = lPend l ++ [p] }
        | otherwise -> trail l p

    flush l = foldl trail l { lPend = [] } (lPend l)
    -- A preprocessor directive: what is pending is written first, then the
    -- directive at the start of a physical line that is its source line.
    ownLine l0 p ln =
      let l = breakLine (flush l0)
          atStart = lCol l == 1 && lLast l == '\n'
          l' | atStart && lLine l == ln = l
             | ln > lLine l = raw (T.replicate (ln - lLine l) "\n") l
             | otherwise =
                 let moved = raw (linePragma ln <> "\n") (if atStart then l else raw "\n" l)
                 in moved { lLine = ln, lCol = 1, lLast = '\n'
                          , lStats = (lStats moved) { lsLinePragmas = lsLinePragmas (lStats moved) + 1 } }
      in after p (raw (pcText p) l')

    -- A piece without a position of its own: written where the output stands.
    trail l0 p =
      let l = breakLine (if null (lPend l0) then l0 else flush l0)
          text = pcText p
          n | T.null text = 0
            | lGlue l || pcGlue p = 0
            | otherwise = prettySep l (T.head text) (pcPrefix p)
      in after p (raw text (spaces n l))

    place l0 p (ln, c) =
      let leads = lPend l0
          -- a glued piece stays with its neighbour, wherever the source had it
          l | (pcGlue p || lGlue l0) && null (lPend l0) = breakLine l0 { lPend = [] }
            | otherwise = toLine (breakLine l0 { lPend = [] }) ln
          leadText = joinLeads leads
          w = T.length leadText
          text = pcText p
          first = if T.null text then ' ' else T.head text
          glued = pcGlue p || lGlue l
          pragmaOk = not glued && not (pcNoPragma p) && (full || pcForce p || lForce l)
          put st = (after p (raw text (if lCol st == c then st else drift st))) { lForce = pcForceNext p }
      in if T.null leadText
           then
             let s = minSep l first (pcPrefix p)
             in if glued then put l
                else if lCol l + s <= c then put (spaces (c - lCol l) l)
                else if pragmaOk then put (column c l)
                else put (spaces (prettySep l first (pcPrefix p)) l)
           else
             let s0 = minSep l (T.head leadText) False
                 s1 = if glued then 0 else charSep (T.last leadText) first (pcPrefix p)
                 withLeads st = raw leadText st
             in if lCol l + s0 + w + s1 <= c
                  then put (spaces s1 (withLeads (spaces (c - lCol l - w - s1) l)))
                  else
                    let l' = withLeads (spaces (prettySep l (T.head leadText) False) l)
                    in if pragmaOk then put (column c l')
                       else put (spaces (if glued then 0 else max s1 (leadGap (T.last leadText) first)) l')

    drift st = st { lStats = (lStats st) { lsDrifted = lsDrifted (lStats st) + 1 } }

    -- E1: forward with newlines, backward with a LINE pragma on its own line.
    toLine l ln
      | ln == lLine l = l
      | ln > lLine l = raw (T.replicate (ln - lLine l) "\n") l
      | not full = l
      | otherwise =
          let l' = raw (linePragma ln <> "\n") (if lLast l == '\n' then l else raw "\n" l)
          in l' { lLine = ln, lCol = 1, lLast = '\n'
                , lStats = (lStats l') { lsLinePragmas = lsLinePragmas (lStats l') + 1 } }

    breakLine l
      | lBreak l = (raw "\n" l) { lBreak = False }
      | otherwise = l

    column c l =
      let l' = raw ("{-# COLUMN " <> T.pack (show c) <> " #-}") l
      in l' { lCol = c, lLast = ' ', lStats = (lStats l') { lsColumnPragmas = lsColumnPragmas (lStats l') + 1 } }

    after p l = l { lGlue = pcGlueNext p, lSep = pcSepNext p, lBreak = pcEndsLine p
                  , lForce = lForce l || pcForceNext p }

    spaces n l
      | n <= 0 = l
      | otherwise = raw (T.replicate n " ") l

    raw text l = T.foldl' put l { lOut = lOut l <> B.fromText text } text
      where
        put st ch = case ch of
          '\n' -> st { lLine = lLine st + 1, lCol = 1, lLast = '\n', lBreak = False }
          '\t' -> st { lCol = ((lCol st - 1) `div` 8 + 1) * 8 + 1, lLast = ch }
          _ -> st { lCol = lCol st + 1, lLast = ch }

    -- The least number of blanks between the output and a piece (E3, E4).
    minSep l next prefix
      | isSpace (lLast l) = 0
      | lSep l = 1
      | otherwise = charSep (lLast l) next prefix

    -- What a reader would like to see once the column is lost anyway.
    prettySep l next prefix
      | isSpace (lLast l) = 0
      | lSep l = 1
      | otherwise = max (charSep (lLast l) next prefix) (leadGap (lLast l) next)

-- | Must a blank separate two adjacent output characters?
charSep :: Char -> Char -> Bool -> Int
charSep a b prefix
  | isSpace a = 0
  | wordChar a && wordChar b = 1
  | isSymChar a && isSymChar b = 1                 -- would lex as one operator (E3)
  | a == '{' && b == '-' = 1                       -- "{-"
  | a == '-' && b == '}' = 1                       -- "-}"
  | prefix && closingChar a = 1                    -- prefix must not become tight (E4)
  | a == '(' && b == '#' = 1                       -- "(#" opens an unboxed tuple
  | otherwise = 0
  where
    wordChar ch = isAlphaNum ch || ch == '_' || ch == '\'' || ch == '"'
    closingChar ch = isAlphaNum ch || ch `elem` ("_'\")]}" :: String)

-- A blank for readability, where it costs nothing.
leadGap :: Char -> Char -> Int
leadGap a b
  | isSpace a || a `elem` ("([\\" :: String) = 0
  | b `elem` (")],;" :: String) = 0
  | otherwise = 1

joinLeads :: [Piece] -> Text
joinLeads = foldl add "" . map pcText
  where
    add acc t
      | T.null acc = t
      | T.null t = acc
      | otherwise = acc <> T.replicate (max (charSep (T.last acc) (T.head t) False) (leadGap (T.last acc) (T.head t))) " " <> t
