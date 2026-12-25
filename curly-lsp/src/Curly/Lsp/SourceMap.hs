-- |
-- Module      : Curly.Lsp.SourceMap
-- Description : Between positions of a curly source and of its Haskell
--
-- The generated Haskell carries @LINE@ and @COLUMN@ pragmas, which is how
-- GHC reports positions in the curly source.  A language server works on
-- the text of a document as well as on what GHC says about it, and many of
-- its features are lost where the two disagree.  The server for Haskell is
-- therefore given the generated text without these pragmas, and this module
-- converts its positions.
--
-- The map is made from the generated text with the pragmas.  "Curly.HsLex"
-- lexes it and counts positions the way GHC does, so for every token both
-- the place in the source and the place in the text without pragmas are
-- known.  The emitter writes some tokens more than once, and others that
-- are not in the source at all: a token /stands for/ the source at its
-- place if the source has the same text there.  Positions are converted
-- with the tokens that do, and fall back to the others.
module Curly.Lsp.SourceMap
  ( SourceMap
  , sourceMap
  , plainText
  , generatedLexOptions
  , toGenerated
  , toSource
  , rangeToSource
  , spanToSource
  ) where

import Data.Array (Array, bounds, elems, listArray, (!))
import Data.Char (isAlphaNum, isSpace)
import Data.List (minimumBy)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.HsLex
import Curly.Lsp.Position
import Curly.Pragma (extensionSwitches, switchedOn)

-- | A token of the generated text.
data Place = Place
  { plOffset :: !Int        -- ^ in the text without pragmas
  , plText   :: !Text
  , plLine   :: !Int        -- ^ in the source, from 1
  , plCol    :: !Int        -- ^ from 1, as GHC counts
  , plExact  :: !Bool       -- ^ the source has this text there
  , plName   :: !Bool
  }

data SourceMap = SourceMap
  { smPlain  :: !Text
  , smIndex  :: LineIndex
  , smPlaces :: Array Int Place          -- in the order of the text
  , smLines  :: M.Map Int [Place]        -- by the line of the source
  , smSource :: M.Map Int Text
  }

-- | The map for a curly source and the Haskell generated from it.
sourceMap :: Text -> Text -> SourceMap
sourceMap source text = SourceMap
  { smPlain = plain
  , smIndex = lineIndex plain
  , smPlaces = listArray (0, length places - 1) places
  , smLines = M.fromListWith (flip (++)) [(plLine p, [p]) | p <- places]
  , smSource = sourceLines
  }
  where
    tokens = hsLex (generatedLexOptions text) text
    sourceLines = M.fromDistinctAscList (zip [1 ..] (documentLines source))

    -- what goes: the pragmas, a `LINE` pragma with its line.  A pragma
    -- between two tokens is also the blank between them.
    gone =
      [ (from, to, blank)
      | t <- tokens, isPosition t
      , let from = hsOffset t
            rest = T.drop (hsEndOffset t) text
            to = hsEndOffset t + (if isLine t && "\n" `T.isPrefixOf` rest then 1 else 0)
            blank = if from > 0 && not (isSpace (T.index text (from - 1))) && not (T.null rest) && not (isSpace (T.head rest)) then 1 else 0 ]
    plain = T.concat (pieces 0 gone)
    pieces from cuts = case cuts of
      [] -> [T.drop from text]
      ((a, b, blank) : rest) -> T.take (a - from) (T.drop from text) : T.replicate blank " " : pieces b rest
    -- the offsets without what is gone in front of them
    places = go 0 gone [t | t <- tokens, not (hsIsTrivia t), hsKind t /= HsPragma]
    go :: Int -> [(Int, Int, Int)] -> [HsToken] -> [Place]
    go _ _ [] = []
    go !before ((a, b, blank) : rest) ts@(t : _) | a < hsOffset t = go (before + b - a - blank) rest ts
    -- `Unit` is written as wide as it is, `(  )`, and is one token of the source
    go before cuts (t : close : ts)
      | hsText t == "(", hsText close == ")", hsEndOffset close - hsOffset t == 4, "Unit" `T.isPrefixOf` sourceAt t =
          (place (hsOffset t - before) t) { plText = "Unit", plExact = True, plName = True } : go before cuts ts
    go before cuts (t : ts) = place (hsOffset t - before) t : go before cuts ts
    isPosition t = hsKind t == HsPragma && any (`T.isPrefixOf` hsText t) ["{-# LINE ", "{-# COLUMN "]
    isLine t = "{-# LINE " `T.isPrefixOf` hsText t
    place offset t = Place
      { plOffset = offset, plText = hsText t, plLine = hsLine t, plCol = hsCol t
      , plExact = hsText t `T.isPrefixOf` sourceAt t
      , plName = hsKind t `elem` [HsVarId, HsConId, HsKeyword] }
    -- what the source has at the place of a token
    sourceAt t = T.drop (columnIndex line (hsCol t)) line
      where line = fromMaybe "" (M.lookup (hsLine t) sourceLines)

-- | How to lex a generated text, with or without position pragmas: by the
-- extensions its header switches on.
generatedLexOptions :: Text -> HsLexOptions
generatedLexOptions text = defaultHsLexOptions
  { hsQuasiQuotes = switchedOn "QuasiQuotes" switches, hsThQuotes = switchedOn "TemplateHaskell" switches }
  where
    switches = concat
      [ extensionSwitches (hsText t)
      | t <- takeWhile (\t -> hsKind t == HsPragma || hsIsTrivia t) (hsLex defaultHsLexOptions text)
      , hsKind t == HsPragma ]

-- The code points in front of a column.
columnIndex :: Text -> Int -> Int
columnIndex = columnToCharacter Utf32

-- | The generated text without position pragmas.
plainText :: SourceMap -> Text
plainText = smPlain

plEnd, plEndCol :: Place -> Int
plEnd p = plOffset p + T.length (plText p)
plEndCol p = plCol p + T.length (plText p)

-- | The place in the generated text (line and character from 0) for a line
-- and column of the source (both from 1, a column as GHC counts it).
--
-- The language server compares the characters of most requests with the
-- columns of GHC, which are code points, although the protocol wants UTF-16
-- units; where it looks into the text it does count those.
toGenerated :: Encoding -> SourceMap -> (Int, Int) -> (Int, Int)
toGenerated enc sm (line, column) = offsetToLsp enc (smIndex sm) offset
  where
    here = fromMaybe [] (M.lookup line (smLines sm))
    sourceLine = fromMaybe "" (M.lookup line (smSource sm))
    (left, right) = T.splitAt (columnIndex sourceLine column) sourceLine
    front = T.takeWhileEnd nameChar left
    word = front <> T.takeWhile nameChar right
    nameChar c = isAlphaNum c || c == '_' || c == '\''
    touching = [p | p <- here, plCol p <= column, column <= plEndCol p]
    inside p = plOffset p + (column - plCol p)
    -- in a token or at its end: a word that is being typed ends at the cursor
    offset = case [p | p <- touching, plExact p, plName p] ++ [p | p <- touching, plExact p] ++ touching of
      (p : _) | plExact p -> inside p
      -- a name that the translation moved, like those of an export list
      _ | not (T.null word), (p : _) <- [p | p <- elems (smPlaces sm), plText p == word, plExact p] -> plOffset p + T.length front
      (p : _) -> inside p
      [] -> case [p | p <- here, plExact p] of
        -- between two tokens: the end of the one before, or the start of the next
        exact@(_ : _)
          | before@(_ : _) <- [p | p <- exact, plEndCol p < column] ->
              let p = minimumBy (comparing (\x -> column - plEndCol x)) before
                  end = plEnd p
                  blanks = T.length (T.takeWhile (== ' ') (T.drop end (smPlain sm)))
              in end + min blanks (column - plEndCol p)
          | p : _ <- exact -> plOffset p
        _ -> case M.lookupLT line (smLines sm) of
          Just (_, above) -> plEnd (last above)
          Nothing -> 0

-- | The line (from 0) and column (from 1) of the source for a place in the
-- generated text (line and character from 0, code points).
toSource :: SourceMap -> (Int, Int) -> (Int, Int)
toSource sm at = fst (rangeToSource sm (at, at))

-- | The range of the source for a range of the generated text.
rangeToSource :: SourceMap -> ((Int, Int), (Int, Int)) -> ((Int, Int), (Int, Int))
rangeToSource sm (from, to) = offsetsToSource sm (offset from, offset to)
  where offset = positionToOffset Utf32 (smIndex sm)

-- | The same for a place as GHC writes it in a message, about the generated
-- text and about the source: lines and columns from 1, code points.
spanToSource :: SourceMap -> ((Int, Int), (Int, Int)) -> ((Int, Int), (Int, Int))
spanToSource sm (from, to) = (up s, up e)
  where
    (s, e) = offsetsToSource sm (offset from, offset to)
    offset (l, c) = positionToOffset Utf32 (smIndex sm) (l - 1, c - 1)
    up (l, c) = (l + 1, c)

offsetsToSource :: SourceMap -> (Int, Int) -> ((Int, Int), (Int, Int))
offsetsToSource sm (a, b) = (start, max start end)
  where
    places = smPlaces sm
    (lo, hi) = bounds places
    -- the first token that ends behind the offset
    search o = bisect lo (hi + 1)
      where bisect l h | l >= h = l
                       | plEnd (places ! m) > o = bisect l m
                       | otherwise = bisect (m + 1) h
              where m = (l + h) `div` 2
    first = search a
    final = max first (search (max a (b - 1)))
    covered = [p | i <- [first .. min hi final], let p = places ! i, plOffset p < max b (a + 1)]
    -- the tokens of the range that are in the source; if there is none, the
    -- closest one in front of it
    real = case filter plExact covered of
      [] | covered' : _ <- covered -> [covered']
         | otherwise -> take 1 ([p | i <- [first - 1, first - 2 .. lo], let p = places ! i, plExact p] ++ [places ! i | i <- [lo .. hi]])
      ps -> ps
    start = case real of
      [] -> (0, 1)
      ps -> let p = minimumBy (comparing (\x -> (plLine x, plCol x))) ps
            in (plLine p - 1, plCol p + within p a)
    end = case real of
      [] -> (0, 1)
      ps -> let p = minimumBy (comparing (\x -> (negate (plLine x), negate (plEndCol x)))) ps
            in (plLine p - 1, if b > plOffset p && b < plEnd p then plCol p + (b - plOffset p)
                              else if a == b then snd start else plEndCol p)
    within p o | o > plOffset p && o <= plEnd p = o - plOffset p
               | otherwise = 0
