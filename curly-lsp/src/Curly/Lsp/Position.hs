-- |
-- Module      : Curly.Lsp.Position
-- Description : From curly's positions to LSP positions
--
-- curly ("Curly.Position") counts lines and columns from
-- 1, a column is a code point, and a tab moves to the next column @8k+1@.
-- LSP counts from 0 and its @character@ is an offset into the line, in
-- UTF-16 code units unless the client agreed to @utf-32@ (code points); a
-- tab is one unit in both.  A line ends at @\\n@, @\\r\\n@ or @\\r@ in LSP
-- and only at @\\n@ in curly.
--
-- Three conversions: 'offsetToLsp' starts from the code point offset every
-- curly position carries and is exact for all of the above; the server uses
-- it for curly's own diagnostics.  'columnToCharacter' starts from a line
-- and column, which is all there is in a diagnostic of GHC.
-- 'positionToOffset' goes the other way, for a position the editor sends,
-- and 'characterToColumn' turns such a position into a column of GHC.
module Curly.Lsp.Position
  ( Encoding (..)
  , encodingName
  , LineIndex
  , lineIndex
  , documentLines
  , offsetToLsp
  , positionToOffset
  , columnToCharacter
  , characterToColumn
  , units
  ) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T

-- | What the @character@ of an LSP position counts.
data Encoding = Utf16 | Utf32
  deriving (Eq, Show)

encodingName :: Encoding -> Text
encodingName Utf16 = "utf-16"
encodingName Utf32 = "utf-32"

-- | The length of a text in the units of an encoding.
units :: Encoding -> Text -> Int
units Utf32 t = T.length t
units Utf16 t = T.foldl' (\n c -> if c > '\xFFFF' then n + 2 else n + 1) 0 t

-- | The lines of a document as LSP sees them: from the code point offset of
-- the start of each line to its number (from 0) and its text without the
-- line terminator.
newtype LineIndex = LineIndex (M.Map Int (Int, Text))

lineIndex :: Text -> LineIndex
lineIndex = LineIndex . M.fromDistinctAscList . go 0 0
  where
    go :: Int -> Int -> Text -> [(Int, (Int, Text))]
    go !n !start t =
      let (line, rest) = T.break (\c -> c == '\n' || c == '\r') t
          terminator
            | "\r\n" `T.isPrefixOf` rest = 2
            | T.null rest = 0
            | otherwise = 1
      in (start, (n, line)) : if terminator == 0
           then []
           else go (n + 1) (start + T.length line + terminator) (T.drop terminator rest)

-- | The lines of a document as LSP sees them, without their terminators.
documentLines :: Text -> [Text]
documentLines t = let LineIndex m = lineIndex t in map snd (M.elems m)

-- | The code point offset of an LSP position.  A character past the end of
-- its line is the end of the line, a line past the end of the document is
-- the end of the document, and a position inside a surrogate pair is the
-- character it is in.
positionToOffset :: Encoding -> LineIndex -> (Int, Int) -> Int
positionToOffset enc (LineIndex m) (line, character) =
  case [(start, t) | (start, (n, t)) <- M.toAscList m, n == line] of
    ((start, t) : _) -> start + go 0 0 (T.unpack t)
    [] -> maybe 0 (\(start, (_, t)) -> start + T.length t) (M.lookupMax m)
  where
    go :: Int -> Int -> String -> Int
    go !n _ [] = n
    go !n !u (c : cs)
      | u + width > character = n
      | otherwise = go (n + 1) (u + width) cs
      where width | enc == Utf16 && c > '\xFFFF' = 2
                  | otherwise = 1

-- | The LSP position (line, character) of a code point offset into the
-- document.  An offset inside a line terminator is the end of that line; one
-- past the end of the document is the end of the document.
offsetToLsp :: Encoding -> LineIndex -> Int -> (Int, Int)
offsetToLsp enc (LineIndex m) offset = case M.lookupLE offset m of
  Just (start, (n, line)) -> (n, units enc (T.take (offset - start) line))
  Nothing -> (0, 0)

-- | The LSP character of a curly (or GHC) column in a line.  A column inside
-- the width of a tab is the tab; one past the end of the line is the end of
-- the line.
columnToCharacter :: Encoding -> Text -> Int -> Int
columnToCharacter enc line column = go 1 0 (T.unpack line)
  where
    go :: Int -> Int -> String -> Int
    go _ !n [] = n
    go !col !n (c : cs)
      | next > column = n
      | otherwise = go next (n + width) cs
      where
        next | c == '\t' = ((col - 1) `div` 8 + 1) * 8 + 1
             | otherwise = col + 1
        width | enc == Utf16 && c > '\xFFFF' = 2
              | otherwise = 1

-- | The curly (or GHC) column of an LSP character in a line: the inverse of
-- 'columnToCharacter'.  A character inside a surrogate pair is the code
-- point it belongs to; one past the end of the line counts on from the end,
-- one column for each unit.
characterToColumn :: Encoding -> Text -> Int -> Int
characterToColumn enc line character = go 1 0 (T.unpack line)
  where
    go :: Int -> Int -> String -> Int
    go !col !n [] = col + max 0 (character - n)
    go !col !n (c : cs)
      | n + width > character = col
      | otherwise = go next (n + width) cs
      where
        next | c == '\t' = ((col - 1) `div` 8 + 1) * 8 + 1
             | otherwise = col + 1
        width | enc == Utf16 && c > '\xFFFF' = 2
              | otherwise = 1
