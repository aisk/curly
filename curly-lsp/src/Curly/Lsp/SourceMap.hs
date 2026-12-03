-- |
-- Module      : Curly.Lsp.SourceMap
-- Description : From a position in a curly source to the place in its generated file
--
-- The generated Haskell carries @LINE@ and @COLUMN@ pragmas, so everything
-- GHC says about it is in the lines and columns of the curly source, and a
-- position can be handed to a Haskell tool as it is.  The one exception is
-- a tool that reads the /text/ of the generated file at a position, as a
-- completion does to find the word in front of the cursor: it needs the
-- physical line and column, which differ from the mapped ones after every
-- pragma.
--
-- The map is made from the generated text alone.  "Curly.HsLex" lexes it and
-- counts positions the way GHC does, pragmas included, so every token is
-- known with its mapped position and with its offset in the text.  A source
-- position inside a token, or at its end, is the same distance into that
-- token in the generated file.  Between tokens there is no exact answer
-- (the punctuation that stood there in the source is gone), and the result
-- is a place in the white space between the neighbours.
module Curly.Lsp.SourceMap
  ( SourceMap
  , sourceMap
  , physicalOffset
  , physicalPosition
  ) where

import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.HsLex
import Curly.Lsp.Position
import Curly.Pragma (extensionSwitches, switchedOn)

-- | The tokens of a generated file by the line they are mapped to, in the
-- order of the text, and the text itself.
data SourceMap = SourceMap
  { smLines :: M.Map Int [HsToken]
  , smText  :: !Text
  , smIndex :: LineIndex
  }

-- | The map for a generated text.  The set is the extensions that are on in
-- the source ('Curly.Parser.parseExtensions'): they select the lexical modes
-- of the output as they do for the source.
sourceMap :: S.Set Text -> Text -> SourceMap
sourceMap extensions text = SourceMap
  { smLines = M.fromListWith (flip (++)) [(hsLine t, [t]) | t <- tokens, not (hsIsTrivia t), hsKind t /= HsPragma]
  , smText = text
  , smIndex = lineIndex text
  }
  where
    on e = S.member e extensions
    options = defaultHsLexOptions
      { hsCpp = on "CPP", hsQuasiQuotes = on "QuasiQuotes"
      , hsThQuotes = on "TemplateHaskell" || on "TemplateHaskellQuotes"
      , hsUnboxed = on "UnboxedTuples" || on "UnboxedSums", hsMultiline = on "MultilineStrings"
      , hsMagicHash = on "MagicHash" }
    -- which words are reserved is decided by the header of the output itself
    switches = concat
      [ extensionSwitches (hsText t)
      | t <- takeWhile (\t -> hsKind t == HsPragma || hsIsTrivia t) (hsLex options text)
      , hsKind t == HsPragma ]
    tokens = hsLex options { hsRecursiveDo = switchedOn "RecursiveDo" switches, hsArrows = switchedOn "Arrows" switches } text

-- | The code point offset in the generated text that corresponds to a line
-- and column of the source (both from 1, a column as GHC counts it).
physicalOffset :: SourceMap -> (Int, Int) -> Int
physicalOffset sm (line, column) = case M.lookup line (smLines sm) of
  Just tokens
    -- in a token or at its end: a word that is being typed ends at the cursor
    | (t : _) <- filter word touching ++ touching -> hsOffset t + (column - hsCol t)
    | (t : _) <- [t | t <- tokens, hsCol t >= column] ->
        let gap = hsCol t - column
            between = T.take gap (T.drop (hsOffset t - gap) (smText sm))
        in if hsOffset t >= gap && T.all (== ' ') between then hsOffset t - gap else hsOffset t
    | otherwise ->
        let t = last tokens
        in min (endOfLine (hsEndOffset t)) (hsEndOffset t + (column - endColumn t))
  -- a line without a token: as far below the last line that has one as it is in the source
  _ -> case M.lookupLT line (smLines sm) of
    Just (above, tokens) -> inLine (hsPhysLine (last tokens) + (line - above))
    Nothing -> inLine (line + 1)
  where
    touching = [t | t <- maybe [] id (M.lookup line (smLines sm)), hsCol t < column, column <= endColumn t]
    -- a name before a symbol: the `::` of a generated signature can stand
    -- at the columns of a parameter
    word t = hsKind t `elem` [HsVarId, HsConId, HsKeyword]
    endColumn t = hsCol t + T.length (hsText t)
    endOfLine offset = offset + T.length (T.takeWhile (/= '\n') (T.drop offset (smText sm)))
    physical = T.splitOn "\n" (smText sm)
    -- column - 1 code points into a physical line (from 1), or its end
    inLine n =
      let before = take (n - 1) physical
          start = sum (map ((+ 1) . T.length) before)
      in if length before < n - 1 then T.length (smText sm)
         else start + min (column - 1) (maybe 0 T.length (lookup n (zip [1 ..] physical)))

-- | 'physicalOffset' as a position in the generated text: the line from 0
-- and the offset into it in UTF-16 code units, which is what a language
-- server for Haskell expects for a document it holds.
physicalPosition :: SourceMap -> (Int, Int) -> (Int, Int)
physicalPosition sm = offsetToLsp Utf16 (smIndex sm) . physicalOffset sm
