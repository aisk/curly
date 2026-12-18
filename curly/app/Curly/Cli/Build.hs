-- |
-- Module      : Curly.Cli.Build
-- Description : @curly build@: the generated-directory workflow
--
-- @curly build@ translates every @.curly@ file below the source directories
-- into a @.hs@ file at the same relative path below the output directory.
-- It keeps a manifest of what it generated, so that
--
-- * an output whose source was deleted or renamed is removed (and only files
--   the manifest lists are ever removed);
-- * a file is rewritten only if its content changes, so GHC does not
--   recompile what did not change;
-- * @--check@ can tell, without writing anything, whether the directory is
--   what a fresh run would produce.
--
-- With @--watch@ the command keeps running after the build and translates
-- the files that change ("Curly.Cli.Watch" says when to look).
--
-- Every generated file ends with a comment line carrying a hash of its
-- source.  A stale output directory is otherwise silent: GHC happily
-- recompiles the old @.hs@.
--
-- The manifest is a text file, one record per line, fields separated by
-- tabs:
--
-- > curly-manifest 1
-- > version 0.1.0.0
-- > options line-path=relative line-target=source positions=full
-- > file <source hash> <output, relative to the output directory> <source, relative to the root>
module Curly.Cli.Build
  ( buildCommand
  , buildArgumentsProblem
  , runBuild
  , curlyFiles
  , sourceHash
  , outputHash
  , Manifest (..)
  , readManifest
  , manifestPath
  ) where

import Control.Exception (IOException, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf, nub, sort)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Version (showVersion)
import Data.Word (Word64)
import Numeric (showHex)
import System.Directory
import Data.Time.Clock (UTCTime)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)

import Curly.Check (sourceHashPrefix)
import Curly.Cli.Common
import Curly.Cli.Watch
import Curly.Config (Config (..), configFor, defaultConfig, findConfig)
import Curly.Emit
import Curly.Lint
import Paths_curly (version)

data LinePath = LineRelative | LineAbsolute deriving Eq
data LineTarget = TargetSource | TargetSelf deriving Eq

data Options = Options
  { optSourceDirs  :: [FilePath]
  , optOutDir      :: FilePath
  , optCheck       :: Bool        -- ^ @--check@: compare, write nothing
  , optWatch       :: Bool        -- ^ @--watch@: build, then rebuild what changes
  , optCheckOutput :: Bool        -- ^ @--check-output@: run the invariant checker on every output
  , optLinePath    :: LinePath
  , optLineTarget  :: LineTarget
  , optPositions   :: Positions
  , optQuiet       :: Bool
  , optLint        :: LintConfig
  }

defaultOptions :: Options
defaultOptions = Options [] "gen" False False False LineRelative TargetSource PositionsFull False defaultLintConfig

usage :: String
usage = unlines $
  [ "usage: curly build [OPTIONS] [SOURCE-DIR...]"
  , ""
  , "Translate the .curly files below the source directories (default: src) to"
  , "Haskell files below the output directory.  Paths are relative to the current"
  , "directory, which should be the package root."
  , ""
  , "  -o, --out-dir DIR        output directory (default: gen)"
  , "      --check              write nothing; fail if the output directory is not up to date"
  , "      --watch              after the build, keep running and translate the files that"
  , "                           change (this build watches by " ++ watchBackend ++ ")"
  , "      --check-output       verify the emission invariants on every generated file"
  , "      --line-path=relative|absolute"
  , "                           path style of the LINE pragmas (default: relative)"
  , "      --line-target=source|self"
  , "                           file the LINE pragmas name: the .curly file (default) or the"
  , "                           generated file itself"
  , "      --positions=full|header"
  , "                           full: exact lines and columns (default); header: only the"
  , "                           LINE pragma at the top (for haddock's hyperlinked source)"
  , "  -q, --quiet              do not list the files written"
  ] ++ lintOptionsHelp

parseOptions :: [String] -> Options -> Either String Options
parseOptions args o = case args of
  [] -> Right o { optSourceDirs = if null (optSourceDirs o) then ["src"] else reverse (optSourceDirs o) }
  ("--check" : r) -> parseOptions r o { optCheck = True }
  ("--watch" : r) -> parseOptions r o { optWatch = True }
  ("--check-output" : r) -> parseOptions r o { optCheckOutput = True }
  ("--quiet" : r) -> parseOptions r o { optQuiet = True }
  ("-q" : r) -> parseOptions r o { optQuiet = True }
  ("-o" : d : r) -> parseOptions r o { optOutDir = d }
  ("--out-dir" : d : r) -> parseOptions r o { optOutDir = d }
  ("--line-path=relative" : r) -> parseOptions r o { optLinePath = LineRelative }
  ("--line-path=absolute" : r) -> parseOptions r o { optLinePath = LineAbsolute }
  ("--line-target=source" : r) -> parseOptions r o { optLineTarget = TargetSource }
  ("--line-target=self" : r) -> parseOptions r o { optLineTarget = TargetSelf }
  ("--positions=full" : r) -> parseOptions r o { optPositions = PositionsFull }
  ("--positions=header" : r) -> parseOptions r o { optPositions = PositionsHeader }
  (a : r)
    | Just d <- stripPrefix' "--out-dir=" a -> parseOptions r o { optOutDir = d }
    | Just result <- lintOption a (optLint o) -> case result of
        Right lint -> parseOptions r o { optLint = lint }
        Left msg -> Left msg
    | "-" `isPrefixOf` a -> Left ("unknown option " ++ a)
    | otherwise -> parseOptions r o { optSourceDirs = a : optSourceDirs o }
  where
    stripPrefix' p s = if p `isPrefixOf` s then Just (drop (length p) s) else Nothing

optionsLine :: Options -> Text
optionsLine o = T.unwords
  [ "line-path=" <> (if optLinePath o == LineRelative then "relative" else "absolute")
  , "line-target=" <> (if optLineTarget o == TargetSource then "source" else "self")
  , "positions=" <> (if optPositions o == PositionsFull then "full" else "header")
  ]

-- ---------------------------------------------------------------------------

buildCommand :: [String] -> IO ()
buildCommand args
  | any (`elem` ["--help", "-h"]) args = putStr usage
  | otherwise = case parseOptions args defaultOptions of
      Left bad -> hPutStrLn stderr usage >> die' ("build: " ++ bad)
      Right opts
        | optWatch opts && optCheck opts -> die' "build: --watch and --check cannot be combined"
        | otherwise -> do
            forM_ (optSourceDirs opts) $ \d -> do
              exists <- doesDirectoryExist d
              unless exists (die' ("build: source directory " ++ d ++ " does not exist"))
            if optWatch opts
              then watch opts
              else do
                ok <- build False opts
                unless ok (exitWith (ExitFailure 1))

-- | What is wrong with these arguments of @curly build@, if anything.
buildArgumentsProblem :: [String] -> Maybe String
buildArgumentsProblem args = either Just (const Nothing) (parseOptions args defaultOptions)

-- | One build with arguments that 'buildArgumentsProblem' accepts, for
-- another command; False if a file failed.
runBuild :: [String] -> IO Bool
runBuild args = either (const (pure False)) (build False) (parseOptions args defaultOptions)

-- | One source file and where it goes.
data Unit = Unit
  { uSource :: FilePath   -- ^ relative to the root, as given
  , uOutput :: FilePath   -- ^ relative to the output directory
  }

-- | The source files below the source directories.  A directory that cannot
-- be listed (it was removed while watching) has none.
listUnits :: Options -> IO [Unit]
listUnits opts = fmap concat $ forM (optSourceDirs opts) $ \d -> do
  files <- try (curlyFiles d) :: IO (Either IOException [FilePath])
  pure [Unit (toPosix (d </> f)) (toPosix (f -<.> "hs")) | f <- either (const []) id files]

-- | Sources that would be written to the same output.
clashes :: [Unit] -> [(FilePath, [FilePath])]
clashes units =
  [ (out, sort srcs)
  | (out, srcs) <- M.toList (M.fromListWith (++) [(uOutput u, [uSource u]) | u <- units]), length srcs > 1 ]

-- | The settings of the files.  A @curly.toml@ with a mistake is reported
-- once.  It ends the program, unless the build is the one of @--watch@:
-- there the files it applies to count as failed (Nothing) until it is
-- corrected.
settings :: Bool -> [Unit] -> IO [(Unit, Maybe Config)]
settings watching units = do
  found <- forM units $ \u -> do
    r <- try (configFor (uSource u)) :: IO (Either IOException (Either String Config))
    pure (u, either (\e -> Left ("curly: " ++ show e)) id r)
  let mistakes = nub [msg | (_, Left msg) <- found]
  mapM_ (hPutStrLn stderr) mistakes
  unless (watching || null mistakes) (exitWith (ExitFailure 1))
  pure [(u, either (const Nothing) Just c) | (u, c) <- found]

-- | One run over all files; False if a file failed or (with @--check@) the
-- output directory is not up to date.  The argument says whether this is the
-- first build of @--watch@.
build :: Bool -> Options -> IO Bool
build watching opts = do
  units <- listUnits opts
  forM_ (clashes units) $ \(out, srcs) ->
    die' ("build: " ++ unwords srcs ++ " would all be written to " ++ optOutDir opts </> out)

  old <- readManifest (optOutDir opts)
  results <- settings watching units >>= mapM (generate opts)
  let failed = length [() | (_, Nothing) <- results]
      generated = [(u, h, text) | (u, Just (h, text)) <- results]
      wanted = M.fromList [(uOutput u, ()) | u <- units]
      -- outputs of an earlier run whose source is gone
      stale = [f | f <- oldOutputs old, not (M.member f wanted)]

  if optCheck opts
    then do
      differing <- fmap concat $ forM generated $ \(u, _, text) -> do
        current <- readIfExists (optOutDir opts </> uOutput u)
        pure $ case current of
          Nothing -> [optOutDir opts </> uOutput u ++ ": missing (source " ++ uSource u ++ ")"]
          Just bytes | bytes /= text -> [optOutDir opts </> uOutput u ++ ": out of date (source " ++ uSource u ++ ")"]
                     | otherwise -> []
      staleNow <- filterM (\f -> doesFileExist (optOutDir opts </> f)) stale
      let problems = differing ++ [optOutDir opts </> f ++ ": stale (its source no longer exists)" | f <- staleNow]
      mapM_ (hPutStrLn stderr) problems
      when (not (null problems)) $
        hPutStrLn stderr ("curly: " ++ optOutDir opts ++ " is not up to date; run `curly build`")
      pure (failed == 0 && null problems)
    else do
      createDirectoryIfMissing True (optOutDir opts)
      written <- writeOutputs opts generated
      removed <- removeOutputs opts stale
      -- a file that failed keeps its previous output and its manifest entry
      let kept = [e | e@(_, out, _) <- oldEntries old, out `elem` [uOutput u | (u, Nothing) <- results]]
      writeManifest opts ([(h, uOutput u, uSource u) | (u, h, _) <- generated] ++ kept)
      unless (optQuiet opts) $ putStrLn $
        "curly: " ++ show (length generated) ++ " file(s) translated, " ++ show written ++ " written, "
        ++ show (length generated - written) ++ " unchanged, " ++ show removed ++ " removed"
        ++ (if failed > 0 then ", " ++ show failed ++ " failed" else "")
      pure (failed == 0)

-- | Write the outputs whose content differs from what is on disk; the number
-- of files written.
writeOutputs :: Options -> [(Unit, Text, BS.ByteString)] -> IO Int
writeOutputs opts generated = fmap (length . filter id) $ forM generated $ \(u, _, text) -> do
  let path = optOutDir opts </> uOutput u
  current <- readIfExists path
  if current == Just text
    then pure False
    else do
      createDirectoryIfMissing True (takeDirectory path)
      writeAtomically path text
      unless (optQuiet opts) (putStrLn (uSource u ++ " -> " ++ path))
      pure True

-- | Remove outputs (paths relative to the output directory) and the
-- directories they leave empty; the number of files removed.
removeOutputs :: Options -> [FilePath] -> IO Int
removeOutputs opts stale = fmap (length . filter id) $ forM stale $ \f -> do
  let path = optOutDir opts </> f
  exists <- doesFileExist path
  when exists $ do
    removeFile path
    removeEmptyParents (optOutDir opts) (takeDirectory path)
    unless (optQuiet opts) (putStrLn ("removed " ++ path))
  pure exists

writeManifest :: Options -> [(Text, FilePath, FilePath)] -> IO ()
writeManifest opts entries = do
  let manifest = renderManifest opts (sort entries)
  current <- readIfExists (manifestPath (optOutDir opts))
  when (current /= Just manifest) (writeAtomically (manifestPath (optOutDir opts)) manifest)

-- | Translate one file with its settings; Nothing if it has errors or if its
-- settings could not be read (that has been printed).
generate :: Options -> (Unit, Maybe Config) -> IO (Unit, Maybe (Text, BS.ByteString))
generate _ (u, Nothing) = pure (u, Nothing)
generate opts (u, Just config) = do
  (bytes, src, valid) <- readSource (uSource u)
  let target = case optLineTarget opts of
        TargetSource -> uSource u
        TargetSelf -> toPosix (optOutDir opts </> uOutput u)
  linePath <- case optLinePath opts of
    LineRelative -> pure target
    LineAbsolute -> toPosix <$> makeAbsolute target
  let emitOpts = (defaultEmitOptions (T.pack linePath)) { eoPositions = optPositions opts, eoOverloadedStrings = cfgOverloadedStrings config }
      hash = outputHash config bytes
  result <- translate (optLint opts) (optCheckOutput opts) (uSource u) emitOpts (src, valid)
  pure $ case result of
    Failed -> (u, Nothing)
    Translated text -> (u, Just (hash, TE.encodeUtf8 (text <> sourceHashPrefix <> hash <> "\n")))

-- ---------------------------------------------------------------------------
-- --watch

-- | What a file looked like: modification time and size.
type FileStamp = (UTCTime, Integer)

-- | What a source file looked like, and the @curly.toml@ that applies to it:
-- a source is translated again when its settings change.
type Stamp = (FileStamp, Maybe (FilePath, FileStamp))

snapshot :: Options -> IO (M.Map FilePath (Unit, Stamp))
snapshot opts = do
  units <- listUnits opts
  stamped <- forM units $ \u -> do
    r <- try (stamp (uSource u)) :: IO (Either IOException FileStamp)
    config <- try (findConfig (uSource u)) :: IO (Either IOException (Maybe FilePath))
    configStamp <- case config of
      Right (Just path) -> either (const Nothing) (\st -> Just (path, st)) <$> (try (stamp path) :: IO (Either IOException FileStamp))
      _ -> pure Nothing
    pure [(uSource u, (u, (st, configStamp))) | Right st <- [r]]
  pure (M.fromList (concat stamped))
  where
    stamp f = (,) <$> getModificationTime f <*> getFileSize f

-- | Build once, then translate the files that change, until the process is
-- killed.  Errors are printed and the loop goes on: neither a file that does
-- not translate nor a file that disappears while it is read ends it.
watch :: Options -> IO ()
watch opts = do
  hSetBuffering stdout LineBuffering
  withWatcher (optSourceDirs opts) $ \watcher -> do
    -- Every directory is watched before the files are looked at, so that
    -- what happens after the look is reported.
    let look = do
          unwatched <- rewatch watcher (sourceDirectories opts)
          if unwatched then look else snapshot opts
    -- taken before the build: a change during the build is seen afterwards
    before <- look
    _ <- build True opts
    putStrLn ("curly: watching " ++ unwords (optSourceDirs opts) ++ " (" ++ watchBackend ++ "); Ctrl-C to stop")
    let loop seen = do
          waitForChange watcher
          now <- look
          r <- try (rebuildChanged opts seen now) :: IO (Either IOException ())
          case r of
            Left e -> warn ("watch: " ++ show e)
            Right () -> pure ()
          loop now
    loop before

-- | The source directories and the directories below them that can hold
-- sources.
sourceDirectories :: Options -> IO [FilePath]
sourceDirectories opts = fmap concat $ forM (optSourceDirs opts) $ \d -> do
  r <- try (go d) :: IO (Either IOException [FilePath])
  pure (either (const []) id r)
  where
    go dir = do
      names <- listDirectory dir
      below <- forM [n | n <- names, not ("." `isPrefixOf` n)] $ \name -> do
        isDir <- doesDirectoryExist (dir </> name)
        if isDir then either (const []) id <$> (try (go (dir </> name)) :: IO (Either IOException [FilePath])) else pure []
      pure (dir : concat below)

-- | Translate the sources that are new or whose stamp changed, remove the
-- outputs of the sources that are gone, and bring the manifest up to date.
rebuildChanged :: Options -> M.Map FilePath (Unit, Stamp) -> M.Map FilePath (Unit, Stamp) -> IO ()
rebuildChanged opts seen now = unless (null changed && null gone) $ do
  let clashing = M.fromList (clashes (map fst (M.elems now)))
      (bad, good) = span' (\u -> M.member (uOutput u) clashing) changed
  forM_ bad $ \u -> warn $
    "build: " ++ unwords (M.findWithDefault [] (uOutput u) clashing) ++ " would all be written to "
    ++ optOutDir opts </> uOutput u ++ "; " ++ uSource u ++ " is not translated"
  configured <- settings True good
  results <- forM configured $ \(u, config) -> do
    r <- try (generate opts (u, config)) :: IO (Either IOException (Unit, Maybe (Text, BS.ByteString)))
    case r of
      Right x -> pure x
      Left e -> warn (uSource u ++ ": " ++ show e) >> pure (u, Nothing)
  let generated = [(u, h, text) | (u, Just (h, text)) <- results]
      failed = length bad + length [() | (_, Nothing) <- results]
      wanted = M.fromList [(uOutput u, ()) | (u, _) <- M.elems now]
  createDirectoryIfMissing True (optOutDir opts)
  written <- writeOutputs opts generated
  old <- readManifest (optOutDir opts)
  removed <- removeOutputs opts [f | f <- oldOutputs old, not (M.member f wanted)]
  let fresh = M.fromList [(uOutput u, (h, uOutput u, uSource u)) | (u, h, _) <- generated]
      kept = M.fromList [(out, e) | e@(_, out, _) <- oldEntries old, M.member out wanted]
  writeManifest opts (M.elems (M.union fresh kept))
  unless (optQuiet opts) $ putStrLn $
    "curly: " ++ show (length changed) ++ " changed, " ++ show written ++ " written, " ++ show removed ++ " removed"
    ++ (if failed > 0 then ", " ++ show failed ++ " failed" else "")
  where
    changed = [u | (src, (u, st)) <- M.toList now, fmap snd (M.lookup src seen) /= Just st]
    gone = [src | src <- M.keys seen, not (M.member src now)]
    span' p xs = (filter p xs, filter (not . p) xs)

-- | The @.curly@ files below a directory, relative to it, sorted.
-- Directories whose name starts with a dot are skipped.
curlyFiles :: FilePath -> IO [FilePath]
curlyFiles root = sort <$> go ""
  where
    go rel = do
      names <- sort <$> listDirectory (root </> rel)
      fmap concat $ forM names $ \name -> do
        let path = rel </> name
        isDir <- doesDirectoryExist (root </> path)
        if isDir
          then if "." `isPrefixOf` name then pure [] else go path
          else pure [path | takeExtension name == ".curly"]

-- | The hash recorded in generated files: FNV-1a, 64 bits, over the bytes of
-- the source.  It detects stale output; it is not a cryptographic hash.
sourceHash :: BS.ByteString -> Text
sourceHash bytes =
  let h = BS.foldl' (\acc b -> (acc `xor` fromIntegral b) * 1099511628211) (14695981039346656037 :: Word64) bytes
      hex = showHex h ""
  in T.pack (replicate (16 - length hex) '0' ++ hex)

-- | The hash recorded in a generated file: the one of its source and of the
-- settings it was translated with, so that an output made before a change of
-- @curly.toml@ is known to be stale.  Without settings it is 'sourceHash'.
outputHash :: Config -> BS.ByteString -> Text
outputHash config bytes
  | config == defaultConfig = sourceHash bytes
  | otherwise = sourceHash (bytes <> BS.pack [0] <> TE.encodeUtf8 (T.pack (show config)))

-- ---------------------------------------------------------------------------
-- Manifest

data Manifest = Manifest
  { oldEntries :: [(Text, FilePath, FilePath)]   -- ^ hash, output, source
  }

oldOutputs :: Manifest -> [FilePath]
oldOutputs m = [out | (_, out, _) <- oldEntries m]

manifestPath :: FilePath -> FilePath
manifestPath out = out </> ".curly-manifest"

renderManifest :: Options -> [(Text, FilePath, FilePath)] -> BS.ByteString
renderManifest opts entries = TE.encodeUtf8 $ T.unlines $
  [ "curly-manifest 1"
  , "version\t" <> T.pack (showVersion version)
  , "options\t" <> optionsLine opts
  ] ++ [T.intercalate "\t" ["file", h, T.pack out, T.pack src] | (h, out, src) <- entries]

-- A missing or unreadable manifest is an empty one: nothing is known to be
-- ours, so nothing is removed.
readManifest :: FilePath -> IO Manifest
readManifest out = do
  content <- readIfExists (manifestPath out)
  pure $ Manifest $ case fmap (T.lines . fst . decodeSource) content of
    Just ("curly-manifest 1" : rest) -> mapMaybe entry rest
    _ -> []
  where
    entry l = case T.splitOn "\t" l of
      ["file", h, o, s] | safe (T.unpack o) -> Just (h, T.unpack o, T.unpack s)
      _ -> Nothing
    -- never follow a manifest out of the output directory
    safe p = isRelative p && ".." `notElem` splitDirectories p

readIfExists :: FilePath -> IO (Maybe BS.ByteString)
readIfExists path = do
  r <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  pure (either (const Nothing) Just r)

writeAtomically :: FilePath -> BS.ByteString -> IO ()
writeAtomically path bytes = do
  let tmp = path ++ ".curly-tmp"
  BS.writeFile tmp bytes
  renameFile tmp path

-- Remove the directories a removed file leaves empty, up to the output
-- directory itself.
removeEmptyParents :: FilePath -> FilePath -> IO ()
removeEmptyParents top dir
  | normalise dir == normalise top || not (normalise top `isPrefixOf` normalise dir) = pure ()
  | otherwise = do
      names <- listDirectory dir
      when (null names) $ do
        removeDirectory dir
        removeEmptyParents top (takeDirectory dir)
