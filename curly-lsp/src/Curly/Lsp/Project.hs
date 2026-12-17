-- |
-- Module      : Curly.Lsp.Project
-- Description : The curly modules of a workspace and their generated files
--
-- In the generated-directory layout every @src\/Foo.curly@ of a package has
-- a @gen\/Foo.hs@ that @curly build@ wrote and that the cabal file compiles.
-- A tool that works on the Haskell side, such as a language server for
-- Haskell, knows the second file only; this module finds the pairs.
--
-- It follows @curly build@.  For every package below the workspace root
-- (every directory with a @.cabal@ file, and the root itself):
--
-- * the manifest of the output directory, @gen\/.curly-manifest@, names the
--   outputs with their sources, whatever the source directories of the
--   build were;
-- * a @.curly@ file below a source directory that the manifest does not
--   name (the build has not seen it yet) belongs to the output with the same
--   relative path and the extension @.hs@.
--
-- Nothing is written.  A pair whose generated file does not exist is
-- reported as such, and it is for @curly build@ to create it.
module Curly.Lsp.Project
  ( Layout (..)
  , defaultLayout
  , ScanRequest (..)
  , Scan (..)
  , Module (..)
  , scanProject
  , manifestEntries
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf, nub, sort)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath

import Curly.Config (Config, cfgOverloadedStrings, configFor)
import Curly.Ghc.Locate (collapse, findPackages)

-- | Where @curly build@ reads and writes, relative to a package root: its
-- @-o@ option and its arguments.
data Layout = Layout
  { layOutDir     :: !FilePath
  , laySourceDirs :: [FilePath]
  } deriving (Eq, Show)

-- | @curly build@ without arguments: from @src@ to @gen@.
defaultLayout :: Layout
defaultLayout = Layout "gen" ["src"]

data ScanRequest = ScanRequest
  { scanRoot   :: !FilePath   -- ^ the workspace root, absolute
  , scanLayout :: !Layout
  } deriving (Eq, Show)

-- | A curly module of the workspace.
data Module = Module
  { modSource :: !FilePath       -- ^ the @.curly@ file, absolute
  , modOutput :: !FilePath       -- ^ its generated file, absolute
  , modExists :: !Bool           -- ^ the generated file exists
  , modText   :: !(Maybe Text)   -- ^ the content of the source, if it can be read and is UTF-8
  , modOverloadedStrings :: !Bool  -- ^ the setting of the @curly.toml@ that applies to it
  } deriving (Eq, Show)

newtype Scan = Scan { scanModules :: [Module] }
  deriving (Eq, Show)

-- | The curly modules below a workspace root, sorted by source path.
scanProject :: ScanRequest -> IO Scan
scanProject (ScanRequest root layout) = do
  packages <- findPackages root
  let roots = nub (collapse root : sort (map (collapse . snd) packages))
  pairs <- fmap concat $ forM roots $ \dir -> do
    let out = dir </> layOutDir layout
    manifest <- either (const []) manifestEntries <$> readText (out </> ".curly-manifest")
    let listed = [(collapse (dir </> source), collapse (out </> output)) | (output, source) <- manifest]
    found <- fmap concat $ forM (laySourceDirs layout) $ \sourceDir -> do
      files <- curlyFiles (dir </> sourceDir)
      pure [(collapse (dir </> sourceDir </> f), collapse (out </> f -<.> "hs")) | f <- files]
    pure (listed ++ found)
  -- the first pair of a source wins: the manifest of its package before a guess
  let bySource = M.fromListWith (\_ first -> first) pairs
  modules <- forM (M.toAscList bySource) $ \(source, output) -> do
    exists <- doesFileExist output
    text <- readText source
    -- a file with a mistake in it counts as none: `curly build` reports it
    settings <- try (configFor source) :: IO (Either IOException (Either String Config))
    pure (Module source output exists (either (const Nothing) Just text)
                 (either (const False) (either (const False) cfgOverloadedStrings) settings))
  pure (Scan [m | m <- modules, modExists m || modText m /= Nothing])
  where
    readText file = do
      bytes <- try (BS.readFile file) :: IO (Either IOException BS.ByteString)
      pure (case bytes of
        Left e -> Left (show e)
        Right b -> either (Left . show) Right (TE.decodeUtf8' b))

-- | The (output, source) pairs of a manifest: the output relative to the
-- output directory, the source relative to the package root.  Entries that
-- would lead out of either are skipped, as is everything in a file that is
-- not a manifest.
manifestEntries :: Text -> [(FilePath, FilePath)]
manifestEntries content = case map (T.dropWhileEnd (== '\r')) (T.lines content) of
  ("curly-manifest 1" : rest) -> concatMap entry rest
  _ -> []
  where
    entry l = case T.splitOn "\t" l of
      ["file", _, output, source] | safe (T.unpack output), safe (T.unpack source) -> [(T.unpack output, T.unpack source)]
      _ -> []
    safe p = not (null p) && isRelative p && ".." `notElem` splitDirectories p

-- The .curly files below a directory, relative to it; directories whose
-- name starts with a dot are skipped, as curly build skips them.
curlyFiles :: FilePath -> IO [FilePath]
curlyFiles top = go ""
  where
    go rel = do
      names <- either (\e -> const [] (e :: IOException)) sort <$> try (listDirectory (top </> rel))
      fmap concat $ forM names $ \name -> do
        let file = rel </> name
        isDir <- doesDirectoryExist (top </> file)
        if isDir
          then if "." `isPrefixOf` name then pure [] else go file
          else pure [file | takeExtension name == ".curly"]
