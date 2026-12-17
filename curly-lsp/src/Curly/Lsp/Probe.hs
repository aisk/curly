-- |
-- Module      : Curly.Lsp.Probe
-- Description : A text that asks haskell-language-server to complete one word
--
-- haskell-language-server (HLS) answers a completion request from two
-- things: the module as it was type checked last, and the word in front of
-- the cursor in the text it has now.  The text it has now need not parse.
-- What kind of names it offers, it decides by the place of the cursor in the
-- module that was checked: types inside a signature, values inside a
-- binding, module names inside an import, everything where there is no
-- declaration.
--
-- A curly text that does not translate has no Haskell to give to HLS, but
-- the last one that did is still there, checked.  A /probe/ is that Haskell
-- with one line replaced by the word to complete, placed so that the cursor
-- behind it is inside a declaration of the wanted kind (an /anchor/), or
-- with the word on a new line behind the module.  It is sent, the completion
-- is asked for at that place, and the text is put back.
--
-- The first line of a probe starts with a @LANGUAGE@ pragma that names no
-- extension.  HLS reports it, so the diagnostics of a probe can be told from
-- those of the module ('probeDiagnostic') and are never shown; and it stops
-- reading the text there, so a probe is not type checked and does not
-- replace the module the next answer is made from.
module Curly.Lsp.Probe
  ( Context (..)
  , Anchors
  , anchors
  , probe
  , probeMarker
  , probeDiagnostic
  ) where

import Data.List (minimumBy)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.HsLex
import Curly.Lsp.Position

-- | What the place of the cursor says to HLS.
data Context
  = AtValue     -- ^ inside a binding: no types
  | AtType      -- ^ inside a signature: types only
  | AtImport    -- ^ inside an import, in front of its list: modules
  | AtNothing   -- ^ outside every declaration: everything
  deriving (Eq, Show)

-- | The columns of a line (both from 0) at which a cursor is inside a
-- declaration, the last one included.
data Region = Region
  { rLine :: !Int
  , rFrom :: !Int
  , rTo   :: !Int
  } deriving (Eq, Show)

-- | Where the declarations of a generated module are that a probe can use.
data Anchors = Anchors
  { anValues  :: [Region]
  , anTypes   :: [Region]
  , anImports :: [Region]
  } deriving (Eq, Show)

-- | The anchors of a generated module: the text without position pragmas,
-- lexed with the given options.  The emitter writes a module as
-- @module M (..) where { declaration; ... }@, so the declarations are what
-- stands between the semicolons of the outermost braces.  The first line is
-- left out: it is the one the marker goes on.
anchors :: HsLexOptions -> Text -> Anchors
anchors options text = Anchors
  { anValues = [r | (Value, r) <- found]
  , anTypes = [r | (Signature, r) <- found]
  , anImports = [r | (Import, r) <- found]
  }
  where
    index = lineIndex text
    tokens = [t | t <- hsLex options text, not (hsIsTrivia t), hsKind t /= HsPragma]
    body = drop 1 (dropWhile (not . special "{") (dropWhile (not . keyword "where") tokens))
    found = [(kind, r) | item <- items (0 :: Int) [] body, Just (kind, r) <- [classify item], rLine r > 0, rFrom r <= rTo r]

    special s t = hsKind t == HsSpecial && hsText t == s
    keyword s t = hsKind t == HsKeyword && hsText t == s
    reserved s t = hsKind t == HsReservedOp && hsText t == s
    opens t = hsKind t == HsSpecial && (hsText t `elem` ["(", "[", "{", "(#"] || ("[" `T.isPrefixOf` hsText t && "|" `T.isSuffixOf` hsText t))
    closes t = hsKind t == HsSpecial && hsText t `elem` [")", "]", "}", "#)", "|]", "||]"]

    -- the declarations, each with the depth of brackets of its tokens
    items _ acc [] = [reverse acc | not (null acc)]
    items depth acc (t : ts)
      | depth == 0 && special ";" t = [reverse acc | not (null acc)] ++ items 0 [] ts
      | depth == 0 && closes t = [reverse acc | not (null acc)]
      | opens t = items (depth + 1) ((depth, t) : acc) ts
      | closes t = items (depth - 1) ((depth - 1, t) : acc) ts
      | otherwise = items depth ((depth, t) : acc) ts

    place t = offsetToLsp Utf32 index (hsOffset t)
    classify item = case item of
      ((_, first) : rest)
        | keyword "import" first ->
            -- up to the list of names, where the names of that module would be offered
            let before = takeWhile (\(_, t) -> not (special "(" t) && hsText t /= "hiding") onLine
            in Just (Import, region (map snd before))
        | hsKind first == HsVarId, not (T.any (== '.') (hsText first)) -> case rest of
            ((_, second) : _) | reserved "::" second -> Just (Signature, region (map snd onLine))
            _ | any (\(depth, t) -> depth == 0 && reserved "=" t) rest -> Just (Value, region (map snd onLine))
            _ -> Nothing
        | otherwise -> Nothing
        where
          (line, column) = place first
          onLine = takeWhile (\(_, t) -> fst (place t) == line) item
          -- a declaration that goes on below covers the rest of its first line
          region ts
            | length ts < length item && length ts == length onLine = Region line (column + 1) maxBound
            | otherwise = case reverse ts of
                (final : _) -> Region line (column + 1) (snd (place final) + T.length (hsText final) - 1)
                [] -> Region line 1 0
      [] -> Nothing

data Kind = Value | Signature | Import
  deriving Eq

-- | What a probe starts with.
probeMarker :: Text
probeMarker = "{-# LANGUAGE " <> markerName <> " #-}"

markerName :: Text
markerName = "CurlyLspCompletion"

-- | Whether the message of a diagnostic is about a probe.
probeDiagnostic :: Text -> Bool
probeDiagnostic = T.isInfixOf markerName

-- | The probe for a word: the text, and the place of the cursor behind the
-- word (line and character from 0).  'Nothing' if the module has no
-- declaration of the wanted kind that the word fits into; 'AtNothing' always
-- has an answer.
probe :: Anchors -> Text -> Context -> Text -> Maybe (Text, (Int, Int))
probe as haskell context word = case context of
  AtNothing ->
    let kept = if take 1 (reverse ls) == [""] then init ls else ls
    in Just (T.intercalate "\n" (marked (kept ++ [word, ""])), (length kept, need))
  AtValue -> placed (anValues as)
  AtType -> placed (anTypes as)
  AtImport -> placed (anImports as)
  where
    ls = T.splitOn "\n" haskell
    need = T.length word
    marked (first : rest) = (probeMarker <> first) : rest
    marked [] = [probeMarker]
    -- the cursor as far to the left as the word allows: at the start of a
    -- binding nothing local is in scope
    placed regions = case [(r, c) | r <- regions, let c = max (rFrom r) need, c <= rTo r, rLine r < length ls] of
      [] -> Nothing
      fits ->
        let (r, c) = minimumBy (comparing (\(x, y) -> y - rFrom x)) fits
            line = T.replicate (c - need) " " <> word
        in Just (T.intercalate "\n" (marked (take (rLine r) ls ++ [line] ++ drop (rLine r + 1) ls)), (rLine r, c))
