-- |
-- Module      : Curly.Lsp.Build
-- Description : From the output of a build to diagnostics for the editor
--
-- The language server can run the build of the project and show what GHC
-- reports.  This module is the pure part of that: the settings, the request
-- for a build and its result as data, the conversion of the diagnostics in
-- the output to LSP ranges, and what happens to them when a document is
-- edited afterwards.  "Curly.Lsp.Runner" runs the command.
--
-- The generated Haskell carries @LINE@ and @COLUMN@ pragmas, so the output
-- already has the lines and columns of the @.curly@ files and no source map
-- is needed.  Three conversions remain:
--
-- * The path is looked up from the directory the build ran in and in the
--   packages below it ("Curly.Ghc.Locate").
-- * A column of GHC is a count of code points from 1 in which a tab moves
--   to the next column @8k+1@; an LSP character is an offset from 0 in
--   UTF-16 code units (or code points) in which a tab is one.  The
--   conversion needs the text of the line.
-- * The end of a range is exclusive in LSP.  "Curly.Ghc.Output" has made
--   the ends that the output gives exclusive too.  Without @-ferror-spans@
--   a span over several lines is cut off at the end of its first line, and
--   a diagnostic without an excerpt has no end at all: its range is then
--   the curly token at the position.
module Curly.Lsp.Build
  ( -- * Settings
    Settings (..)
  , defaultSettings
  , defaultCommand
  , updateSettings
    -- * A build
  , BuildRequest (..)
  , BuildResult (..)
  , outputFiles
    -- * Its diagnostics
  , Item (..)
  , FileItems (..)
  , fileItems
  , itemToJson
  , remap
  ) where

import Data.List (nub)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst (nodeTokens)
import Curly.Ghc.Hint
import Curly.Ghc.Locate
import Curly.Ghc.Output
import Curly.Ghc.Rewrite
import Curly.Json
import Curly.Lsp.Position
import Curly.Parser
import Curly.Position
import Curly.Token

-- ---------------------------------------------------------------------------
-- Settings

-- | What the client configures, in @initializationOptions@ and with
-- @workspace\/didChangeConfiguration@.
data Settings = Settings
  { setBuild     :: !Bool
    -- ^ run the build command; off unless the client or the command line
    -- of the server switches it on
  , setCommand   :: !Text           -- ^ a shell command
  , setDirectory :: !(Maybe Text)   -- ^ where to run it, relative to the workspace root
  , setRawMessages :: !Bool
    -- ^ show GHC's messages as GHC wrote them, without rewriting their
    -- types into curly notation ("Curly.Ghc.Rewrite")
  } deriving (Eq, Show)

-- | Translate, then compile: the generated-directory layout of a package at
-- the workspace root.
defaultCommand :: Text
defaultCommand = "curly build && cabal build"

defaultSettings :: Settings
defaultSettings = Settings False defaultCommand Nothing False

-- | Apply a settings object.  It is @{ "build": { "enable": true, "command":
-- "...", "directory": "...", "rawMessages": false } }@, alone or as the member @curly@ of a
-- larger object; members that are absent or of the wrong type change
-- nothing.
updateSettings :: Value -> Settings -> Settings
updateSettings v s = case field "build" section of
  Just build -> s
    { setBuild = case field "enable" build of
        Just (JBool b) -> b
        _ -> setBuild s
    , setCommand = case field "command" build >>= asText of
        Just c | not (T.null (T.strip c)) -> c
        _ -> setCommand s
    , setDirectory = case field "directory" build of
        Just (JString d) -> if T.null d then Nothing else Just d
        Just JNull -> Nothing
        _ -> setDirectory s
    , setRawMessages = case field "rawMessages" build of
        Just (JBool b) -> b
        _ -> setRawMessages s
    }
  Nothing -> s
  where section = fromMaybe v (field "curly" v)

-- ---------------------------------------------------------------------------
-- A build

data BuildRequest = BuildRequest
  { reqGeneration :: !Int        -- ^ comes back in the result; a newer request overtakes an older one
  , reqCommand    :: !Text
  , reqDirectory  :: !FilePath   -- ^ absolute
  } deriving (Eq, Show)

data BuildResult = BuildResult
  { resGeneration :: !Int
  , resDirectory  :: !FilePath
  , resExit       :: !(Either Text Int)
    -- ^ the exit code, or why the command could not be run
  , resOutput     :: !Text                    -- ^ standard output and standard error together
  , resPackages   :: [Package]                -- ^ the packages below the directory
  , resFiles      :: M.Map FilePath Text
    -- ^ the content of the files the output names, as far as they exist:
    -- of every path in 'outputFiles'
  } deriving (Eq, Show)

-- | The files whose content is needed to place the diagnostics of an output.
outputFiles :: FilePath -> [Package] -> Text -> [FilePath]
outputFiles dir packages = nub . concatMap (candidates dir packages) . parseBuildOutput

-- ---------------------------------------------------------------------------
-- Diagnostics

-- | A diagnostic from the build: its range in the text the build saw (LSP
-- lines and characters) and the rest of the LSP diagnostic.
data Item = Item
  { itemStart  :: !(Int, Int)
  , itemEnd    :: !(Int, Int)
  , itemOwn    :: !Bool               -- ^ a diagnostic of curly itself, printed by @curly build@
  , itemFields :: [(Text, Value)]
  } deriving (Eq, Show)

-- | The diagnostics of one file.
data FileItems = FileItems
  { fiBase  :: !Text   -- ^ the text of the file when it was built
  , fiItems :: [Item]
  } deriving (Eq, Show)

-- | The diagnostics of a build result by file, in the order of the output.
-- A diagnostic about a file that does not exist (any more) is dropped.
-- The flag asks for GHC's messages as they are; without it their types are
-- written in curly notation.
fileItems :: Encoding -> [Text] -> Bool -> BuildResult -> M.Map FilePath FileItems
fileItems enc exts raw result = M.mapWithKey items byFile
  where
    byFile = M.fromListWith (flip (++))
      [ (file, [d])
      | d <- parseBuildOutput (resOutput result)
      , Just file <- [locate (`M.member` resFiles result) (resDirectory result) (resPackages result) d] ]
    items file ds =
      let text = fromMaybe "" (M.lookup file (resFiles result))
          parsed = parseModuleWith exts text
          textLines = M.fromDistinctAscList (zip [1 ..] (documentLines text))
      in FileItems text (map (item enc raw parsed textLines) ds)

item :: Encoding -> Bool -> ParseResult -> M.Map Int Text -> GhcDiagnostic -> Item
item enc raw parsed textLines d = Item start end (isJust (ghcRule d)) fields
  where
    lineText n = fromMaybe "" (M.lookup n textLines)
    position (l, c) = (l - 1, columnToCharacter enc (lineText l) c)
    (line, col) = ghcStart d
    start = position (line, col)
    lineEnd = (line - 1, units enc (lineText line))
    end = atLeastOne $ case ghcEnd d of
      Just _ | ghcOpenEnd d -> lineEnd
      Just e -> position e
      Nothing -> maybe start position tokenEnd
    -- the end of the curly token that starts at the position
    tokenEnd = listToMaybe
      [ (posLine e, posCol e)
      | t <- nodeTokens (parseTree parsed), let Span s e = tokSpan t
      , (posLine s, posCol s) == (line, col), tokKind t /= TkEOF, not (tokAuto t) ]
    -- a range must not be empty or backwards
    atLeastOne e
      | e > start = e
      | otherwise = let next = (fst start, snd start + units enc (T.take 1 (T.drop (codePoints start) (lineText line))))
                    in if next > start then next else start
    codePoints (_, character) = length (takeWhile (< character) (scanl (+) 0 (map (units enc . T.singleton) (T.unpack (lineText line)))))

    hints = ghcHints parsed d
    -- curly's own messages are in curly notation already
    message
      | raw || isJust (ghcRule d) = ghcMessage d
      | otherwise = rewriteMessage (ghcMessage d)
    fields =
      [ ("severity", JInt (if ghcSeverity d == GhcError then 1 else 2)) ]
      ++ code ++
      [ ("source", JString (if isJust (ghcRule d) then "curly" else "ghc"))
      , ("message", JString (T.intercalate "\n\n" (message : map renderHint hints))) ]
      ++ [("tags", JArray (map JInt tags)) | not (null tags)]
    code = case (ghcRule d, ghcCode d, ghcFlags d) of
      (Just rule, _, _) -> [("code", JString rule)]
      (_, Just n, _) ->
        [ ("code", JString (ghcCodeText n))
        , ("codeDescription", JObject [("href", JString ("https://errors.haskell.org/messages/" <> ghcCodeText n <> "/"))]) ]
      (_, _, flag : _) -> [("code", JString ("-W" <> flag))]
      _ -> []
    -- DiagnosticTag: 1 unnecessary, 2 deprecated
    tags = [1 | any ("unused-" `T.isPrefixOf`) (ghcFlags d)]
        ++ [2 | any (`elem` ["deprecations", "warnings-deprecations", "deprecated-flags"]) (ghcFlags d)]

itemToJson :: Item -> Value
itemToJson i = JObject (("range", JObject [("start", position (itemStart i)), ("end", position (itemEnd i))]) : itemFields i)
  where position (l, c) = JObject [("line", JInt (toInteger l)), ("character", JInt (toInteger c))]

-- | The diagnostics of a build for the text as it is now.  The build saw
-- another text if the document was edited since; its diagnostics stay where
-- the lines they are on are unchanged: those above the edit as they are,
-- those below it moved by the number of lines the edit added or removed.
-- A diagnostic that touches a changed line is dropped until the next build.
remap :: Text -> Text -> [Item] -> [Item]
remap base current items
  | base == current = items
  | otherwise = concatMap move items
  where
    old = documentLines base
    new = documentLines current
    prefix = length (takeWhile id (zipWith (==) old new))
    suffix = min (min (length old) (length new) - prefix)
                 (length (takeWhile id (zipWith (==) (reverse old) (reverse new))))
    delta = length new - length old
    move i
      | fst (itemEnd i) < prefix = [i]
      | fst (itemStart i) >= length old - suffix =
          [i { itemStart = (fst (itemStart i) + delta, snd (itemStart i)), itemEnd = (fst (itemEnd i) + delta, snd (itemEnd i)) }]
      | otherwise = []
