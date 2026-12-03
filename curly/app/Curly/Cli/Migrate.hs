{-# LANGUAGE LambdaCase #-}
-- |
-- Module      : Curly.Cli.Migrate
-- Description : @curly migrate@: from one project layout to the other
--
-- A curly module lives in a package in one of two ways:
--
-- * as @src\/Foo.curly@, with @curly build@ writing @gen\/Foo.hs@ and the
--   manifest @gen\/.curly-manifest@ (the generated directory), or
-- * as @src\/Foo.hs@ that holds the curly source behind the line
--   @{-\# OPTIONS_GHC -F -pgmF curly \#-}@ (the preprocessor).
--
-- @curly migrate --to=pgmf@ and @curly migrate --to=gen@ move the modules
-- below the source directories from one to the other, and say what has to
-- change in the cabal file, which they do not touch.
--
-- The command is careful with what is not its own:
--
-- * Everything is checked before anything is changed.  A file that is in
--   the way (a @Foo.hs@ next to @Foo.curly@, say) stops the run with
--   nothing done.
-- * A source file is never lost: the new file is written first, with the
--   bytes of the old one, and the old one is removed after that.
-- * A generated file is removed only if the manifest lists it and its last
--   line carries the source hash the manifest has for it.  Anything else
--   in the output directory stays, and is taken out of the manifest so that
--   a later @curly build@ leaves it alone as well.
-- * Run again, the command finds nothing to convert and does nothing.
module Curly.Cli.Migrate
  ( migrateCommand
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isSpace)
import Data.List (intercalate, isPrefixOf, nub, sort, stripPrefix)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
import System.Exit (ExitCode (..), exitWith)
import System.FilePath
import System.IO (hPutStrLn, stderr)

import Curly.Check (sourceHashPrefix)
import Curly.Cli.Build
import Curly.Cli.Common
import Curly.Lexer (lexExtensions, lexSourceWith)

data Target = ToPgmF | ToGen deriving Eq

data Options = Options
  { optTarget     :: Maybe Target
  , optSourceDirs :: [FilePath]
  , optOutDir     :: FilePath
  , optDryRun     :: Bool
  }

usage :: String
usage = unlines
  [ "usage: curly migrate --to=pgmf [OPTIONS] [SOURCE-DIR...]"
  , "       curly migrate --to=gen [OPTIONS] [SOURCE-DIR...]"
  , ""
  , "Move the curly modules below the source directories (default: src) from one"
  , "project layout to the other.  Paths are relative to the current directory,"
  , "which should be the package root."
  , ""
  , "  --to=pgmf   from the generated directory to the preprocessor: src/Foo.curly"
  , "              becomes src/Foo.hs with the line {-# OPTIONS_GHC -F -pgmF curly #-}"
  , "              in front, and the files `curly build` generated are removed"
  , "  --to=gen    the other way: a .hs file whose OPTIONS_GHC line makes curly the"
  , "              preprocessor becomes a .curly file without that line, and"
  , "              `curly build` is run"
  , ""
  , "  -o, --out-dir DIR   the output directory of `curly build` (default: gen)"
  , "  -n, --dry-run       change nothing; print what would be done"
  , ""
  , "The cabal file is not changed: the command prints the edits it needs."
  ]

parseOptions :: [String] -> Options -> Either String Options
parseOptions args o = case args of
  [] -> Right o { optSourceDirs = if null (optSourceDirs o) then ["src"] else reverse (optSourceDirs o) }
  ("--to=pgmf" : r) -> parseOptions r o { optTarget = Just ToPgmF }
  ("--to=gen" : r) -> parseOptions r o { optTarget = Just ToGen }
  ("--to" : "pgmf" : r) -> parseOptions r o { optTarget = Just ToPgmF }
  ("--to" : "gen" : r) -> parseOptions r o { optTarget = Just ToGen }
  ("--dry-run" : r) -> parseOptions r o { optDryRun = True }
  ("-n" : r) -> parseOptions r o { optDryRun = True }
  ("-o" : d : r) -> parseOptions r o { optOutDir = d }
  ("--out-dir" : d : r) -> parseOptions r o { optOutDir = d }
  (a : r)
    | Just d <- stripPrefix' "--out-dir=" a -> parseOptions r o { optOutDir = d }
    | "--to" `isPrefixOf` a -> Left ("unknown layout in " ++ a ++ " (known: --to=pgmf, --to=gen)")
    | "-" `isPrefixOf` a -> Left ("unknown option " ++ a)
    | otherwise -> parseOptions r o { optSourceDirs = a : optSourceDirs o }
  where
    stripPrefix' p s = if p `isPrefixOf` s then Just (drop (length p) s) else Nothing

migrateCommand :: [String] -> IO ()
migrateCommand args
  | any (`elem` ["--help", "-h"]) args = putStr usage
  | otherwise = case parseOptions args (Options Nothing [] "gen" False) of
      Left bad -> hPutStrLn stderr usage >> die' ("migrate: " ++ bad)
      Right opts -> do
        forM_ (optSourceDirs opts) $ \d -> do
          exists <- doesDirectoryExist d
          unless exists (die' ("migrate: source directory " ++ d ++ " does not exist"))
        case optTarget opts of
          Nothing -> hPutStrLn stderr usage >> die' "migrate: say which layout to convert to: --to=pgmf or --to=gen"
          Just ToPgmF -> toPgmF opts
          Just ToGen -> toGen opts

-- | Stop with exit code 1 and nothing changed.
refuse :: [String] -> IO a
refuse problems = do
  mapM_ (hPutStrLn stderr) problems
  hPutStrLn stderr "curly: migrate: nothing was changed"
  exitWith (ExitFailure 1)

announce :: Options -> IO ()
announce opts = when (optDryRun opts) (putStrLn "curly: dry run: nothing is changed; this is what would be done")

-- | Do it, or with @--dry-run@ only say it.
step :: Options -> String -> IO () -> IO ()
step opts description action = do
  putStrLn (if optDryRun opts then conditional description else description)
  unless (optDryRun opts) action
  where
    conditional d
      | Just rest <- stripPrefix "removed " d = "would remove " ++ rest
      | Just rest <- stripPrefix "rewrote " d = "would rewrite " ++ rest
      | otherwise = d

-- | The files with this extension below a directory, relative to it,
-- sorted.  Directories whose name starts with a dot are skipped.
filesBelow :: String -> FilePath -> IO [FilePath]
filesBelow extension root = sort <$> go ""
  where
    go rel = do
      names <- sort <$> listDirectory (root </> rel)
      fmap concat $ forM names $ \name -> do
        let path = rel </> name
        isDir <- doesDirectoryExist (root </> path)
        if isDir
          then if "." `isPrefixOf` name then pure [] else go path
          else pure [path | takeExtension name == extension]

-- ---------------------------------------------------------------------------
-- The manifest, as lines: this command only ever takes entries out of it.

data ManifestFile = ManifestFile
  { mfHeader  :: [Text]                        -- ^ the lines that are not entries, as they are
  , mfEntries :: [(Text, FilePath, FilePath)]  -- ^ hash, output, source
  }

readManifestFile :: FilePath -> IO (Maybe ManifestFile)
readManifestFile out = do
  content <- try (BS.readFile (manifestPath out)) :: IO (Either IOException BS.ByteString)
  pure $ case fmap (T.lines . fst . decodeSource) content of
    Right ls@("curly-manifest 1" : _) ->
      Just (ManifestFile [l | l <- ls, entry l == Nothing] [e | Just e <- map entry ls])
    _ -> Nothing
  where
    entry l = case T.splitOn "\t" l of
      ["file", h, o, s] | safe (T.unpack o) -> Just (h, T.unpack o, T.unpack s)
      _ -> Nothing
    safe p = isRelative p && ".." `notElem` splitDirectories p

renderManifestFile :: ManifestFile -> BS.ByteString
renderManifestFile m = TE.encodeUtf8 $ T.unlines $
  mfHeader m ++ [T.intercalate "\t" ["file", h, T.pack o, T.pack s] | (h, o, s) <- mfEntries m]

-- | The options the manifest records, as @-optF@ arguments of the
-- preprocessor, and the ones that have no counterpart there.
manifestOptions :: ManifestFile -> ([Text], [Text])
manifestOptions m = case [T.words (T.drop 8 l) | l <- mfHeader m, "options\t" `T.isPrefixOf` l] of
  (ws : _) -> (concatMap forward ws, [w | w <- ws, w `elem` ["line-path=absolute", "line-target=self"]])
  [] -> ([], [])
  where
    forward w
      | Just es <- T.stripPrefix "extensions=" w = ["-X" <> e | e <- T.splitOn "," es, not (T.null e)]
      | w == "positions=header" = ["--positions=header"]
      | otherwise = []

-- ---------------------------------------------------------------------------
-- To the preprocessor

toPgmF :: Options -> IO ()
toPgmF opts = do
  manifest <- readManifestFile (optOutDir opts)
  let (forwarded, dropped) = maybe ([], []) manifestOptions manifest
      extensions = [e | Just e <- map (T.stripPrefix "-X") forwarded]
      header = BC.pack "{-# OPTIONS_GHC -F -pgmF curly" <> TE.encodeUtf8 (T.concat [" -optF " <> a | a <- forwarded]) <> BC.pack " #-}\n"
  sources <- fmap concat $ forM (optSourceDirs opts) $ \d -> map (toPosix . (d </>)) <$> filesBelow ".curly" d
  examined <- forM sources $ \source -> do
    (bytes, text, valid) <- readSource source
    let target = source -<.> "hs"
    taken <- doesPathExist target
    pure $ if not valid then Left (source ++ ": not converted: the file is not valid UTF-8")
      else if S.member "CPP" (lexExtensions (lexSourceWith extensions text))
        then Left (source ++ ": not converted: the file uses CPP, which the preprocessor layout does not support")
      else if taken then Right (Left (target ++ " exists already: " ++ source ++ " cannot become it"))
      else Right (Right (source, target, bytes))
  let skipped = [m | Left m <- examined]
      conflicts = [m | Right (Left m) <- examined]
      converted = [c | Right (Right c) <- examined]
      moved = S.fromList [s | (s, _, _) <- converted]
  unless (null conflicts) (refuse conflicts)
  mapM_ (hPutStrLn stderr) skipped
  if null converted
    then putStrLn ("curly: no .curly file to convert below " ++ unwords (optSourceDirs opts) ++ "; nothing to do")
    else do
      announce opts
      forM_ converted $ \(source, target, bytes) ->
        step opts (source ++ " -> " ++ target) $ do
          BS.writeFile target (header <> bytes)
          removeFile source
      remains <- case manifest of
        Nothing -> do
          exists <- doesDirectoryExist (optOutDir opts)
          when exists $ putStrLn
            ("curly: " ++ optOutDir opts ++ " has no manifest of `curly build`: nothing in it is removed")
          pure exists
        Just m -> removeGenerated opts m moved
      unless (null dropped) $ putStrLn
        ("curly: the generated files were built with " ++ T.unpack (T.unwords dropped) ++ ", which the preprocessor has no option for")
      putStr (unlines (pgmfEdits opts (map (\(s, _, _) -> s) converted) remains))

-- | Remove the outputs of the sources that moved, then the manifest and the
-- output directory if nothing of the manifest is left; True if the output
-- directory stays.
removeGenerated :: Options -> ManifestFile -> S.Set FilePath -> IO Bool
removeGenerated opts m moved = do
  let out = optOutDir opts
      (ours, others) = (filter isOurs (mfEntries m), filter (not . isOurs) (mfEntries m))
      isOurs (_, _, s) = S.member s moved
  removed <- fmap concat $ forM ours $ \(hash, output, _) -> do
    let path = out </> output
    content <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
    case content of
      Left _ -> pure []
      Right bytes
        | lastLine bytes == TE.encodeUtf8 (T.stripEnd sourceHashPrefix <> " " <> hash) -> do
            step opts ("removed " ++ toPosix path) (removeFile path >> removeEmptyParents out (takeDirectory path))
            pure [normalise path]
        | otherwise -> do
            putStrLn ("kept " ++ toPosix path ++ ": it is not as `curly build` wrote it (its last line does not have the source hash "
                      ++ T.unpack hash ++ ")")
            pure []
  if null others
    then do
      step opts ("removed " ++ toPosix (manifestPath out)) (removeFile (manifestPath out))
      -- what is left, or with --dry-run would be left
      left <- filter (`notElem` (normalise (manifestPath out) : removed)) . map (normalise . (out </>)) <$> allFiles out
      case left of
        [] -> step opts ("removed " ++ toPosix (addTrailingPathSeparator out)) (removeDirectoryRecursive' out) >> pure False
        (file : _) -> do
          putStrLn ("curly: " ++ out ++ " is kept: it has files that `curly build` did not write (" ++ toPosix file ++ ")")
          pure True
    else do
      step opts ("rewrote " ++ toPosix (manifestPath out) ++ ": " ++ show (length others) ++ " file(s) are still generated")
        (BS.writeFile (manifestPath out) (renderManifestFile m { mfEntries = others }))
      pure True
  where
    lastLine bytes = case reverse (BC.lines bytes) of
      (l : _) -> l
      [] -> BS.empty
    -- only ever called on a directory without files: remove it and the
    -- empty directories in it
    removeDirectoryRecursive' dir = do
      names <- listDirectory dir
      forM_ names (removeDirectoryRecursive' . (dir </>))
      removeDirectory dir

-- | Every file below a directory, relative to it.
allFiles :: FilePath -> IO [FilePath]
allFiles root = go ""
  where
    go rel = do
      names <- listDirectory (root </> rel)
      fmap concat $ forM names $ \name -> do
        let path = rel </> name
        isDir <- doesDirectoryExist (root </> path)
        if isDir then go path else pure [path]

-- Remove the directories a removed file leaves empty, up to the output
-- directory itself (which the caller decides about).
removeEmptyParents :: FilePath -> FilePath -> IO ()
removeEmptyParents top dir
  | normalise dir == normalise top || not (normalise top `isPrefixOf` normalise dir) = pure ()
  | otherwise = do
      names <- listDirectory dir
      when (null names) $ do
        removeDirectory dir
        removeEmptyParents top (takeDirectory dir)

pgmfEdits :: Options -> [FilePath] -> Bool -> [String]
pgmfEdits opts converted remains =
  [ "curly: " ++ show (length converted) ++ " file(s) " ++ (if optDryRun opts then "would be" else "are") ++ " curly sources named .hs now. The cabal file needs these edits:"
  , "  hs-source-dirs:      " ++ (if remains
      then "add " ++ dirs ++ "; " ++ optOutDir opts ++ " stays as long as it has modules"
      else "put " ++ dirs ++ " in place of " ++ optOutDir opts)
  , "  extra-source-files:  take out " ++ intercalate ", " converted
  , "  build-tool-depends:  curly has to be on the PATH of whatever runs GHC. `build-tool-depends: curly:curly`"
  , "                       provides it for cabal's own builds; GHCi and HLS need an installed curly."
  , "  ghc-options:         nothing to add: each file has its own OPTIONS_GHC line. `-F -pgmF curly` here"
  , "                       would send every .hs file of the component through curly."
  ]
  where dirs = intercalate ", " (optSourceDirs opts)

-- ---------------------------------------------------------------------------
-- To the generated directory

-- | A @.hs@ file that is a curly source: its text without the preprocessor
-- options, and the arguments those passed to curly.
data Stub = Stub
  { stubText    :: Text
  , stubOptions :: [Text]
  }

-- | The header of a preprocessor source, in the shape this command
-- understands: an @OPTIONS_GHC@ pragma that is alone on one of the first
-- lines, with nothing but blank lines and other one-line pragmas above it,
-- and that has @-F@ and @-pgmF curly@ among its words.  Right Nothing: an
-- ordinary Haskell file.  Left: curly seems to be its preprocessor, but not
-- in this shape.
stub :: Text -> Either String (Maybe Stub)
stub text = go [] (T.splitOn "\n" text)
  where
    go before (l : after)
      | T.null (T.strip l) = go (l : before) after
      | Just body <- pragmaBody l = case T.words body of
          (name : ws)
            | T.toUpper name == "OPTIONS_GHC", Just (kept, passed) <- curlyWords ws ->
                if T.any (== '"') body
                  then Left "its OPTIONS_GHC line has quoted words"
                  else Right (Just (Stub (T.intercalate "\n" (reverse before ++ rewritten l kept ++ after)) passed))
          _ -> go (l : before) after
    go _ rest
      | mentions (T.unlines (take 20 rest)) = Left "it seems to name curly as its preprocessor, but not in an OPTIONS_GHC pragma on a line of its own at the top"
      | otherwise = Right Nothing

    mentions t = "OPTIONS" `T.isInfixOf` t && "curly" `T.isInfixOf` snd (T.breakOn "-pgmF" t)

    -- the inside of a pragma that is all there is on the line
    pragmaBody l = do
      inner <- T.stripPrefix "{-#" (T.strip l) >>= T.stripSuffix "#-}"
      if "#-}" `T.isInfixOf` inner then Nothing else Just inner

    rewritten l kept
      | null kept = []
      | otherwise = [T.takeWhile isSpace l <> "{-# OPTIONS_GHC " <> T.unwords kept <> " #-}" <> T.takeWhileEnd (== '\r') l]

    -- the words without -F, -pgmF and -optF, and the -optF arguments; only
    -- if curly is the program
    curlyWords ws =
      let (kept, programs, passed, f) = split ws
      in case reverse programs of
           (p : _) | f, isCurly p -> Just (kept, passed)
           _ -> Nothing
    split = \case
      ("-F" : more) -> let (k, p, a, _) = split more in (k, p, a, True)
      ("-pgmF" : p : more) -> let (k, ps, a, f) = split more in (k, p : ps, a, f)
      ("-optF" : a : more) -> let (k, p, as, f) = split more in (k, p, a : as, f)
      (w : more)
        | Just p <- attached "-pgmF" w -> let (k, ps, a, f) = split more in (k, p : ps, a, f)
        | Just a <- attached "-optF" w -> let (k, p, as, f) = split more in (k, p, a : as, f)
        | otherwise -> let (k, p, a, f) = split more in (w : k, p, a, f)
      [] -> ([], [], [], False)
    attached flag w = case T.stripPrefix flag w of
      Just rest | not (T.null rest) -> Just (maybe rest id (T.stripPrefix "=" rest))
      _ -> Nothing
    isCurly p = T.takeWhileEnd (\c -> c /= '/' && c /= '\\') p `elem` ["curly", "curly.exe"]

toGen :: Options -> IO ()
toGen opts = do
  manifest <- readManifestFile (optOutDir opts)
  let owned = S.fromList (maybe [] (\m -> [normalise o | (_, o, _) <- mfEntries m]) manifest)
  files <- fmap concat $ forM (optSourceDirs opts) $ \d -> map (\f -> (d, f)) <$> filesBelow ".hs" d
  examined <- forM files $ \(d, f) -> do
    let source = toPosix (d </> f)
        target = source -<.> "curly"
        output = optOutDir opts </> f
    (_, text, valid) <- readSource source
    taken <- doesPathExist target
    outputTaken <- doesPathExist output
    pure $ case stub text of
      _ | not valid -> []
      Right Nothing -> []
      Left why -> [Left (source ++ ": not converted: " ++ why)]
      Right (Just s)
        | taken -> [Right (Left (target ++ " exists already: " ++ source ++ " cannot become it"))]
        | outputTaken && not (S.member (normalise f) owned) ->
            [Right (Left (toPosix output ++ " exists and `curly build` did not write it: the translation of " ++ source ++ " would replace it"))]
        | otherwise -> [Right (Right (source, target, s))]
  let found = concat examined
      skipped = [m | Left m <- found]
      conflicts = [m | Right (Left m) <- found]
      converted = [c | Right (Right c) <- found]
      passed = nub [stubOptions s | (_, _, s) <- converted]
      buildArguments = concatMap (map T.unpack) (take 1 passed)
        ++ (if optOutDir opts == "gen" then [] else ["-o", optOutDir opts])
        ++ (if optSourceDirs opts == ["src"] then [] else optSourceDirs opts)
      problems = conflicts
        ++ [ "the files pass different options to curly with -optF (" ++ intercalate "; " (map (unwords . map T.unpack) passed)
             ++ "), and `curly build` has one set for all files: make them the same first"
           | length passed > 1 ]
        ++ [ "`curly build` does not take the options the files pass with -optF: " ++ bad
           | length passed == 1, Just bad <- [buildArgumentsProblem buildArguments] ]
  unless (null problems) (refuse problems)
  mapM_ (hPutStrLn stderr) skipped
  if null converted
    then putStrLn ("curly: no .hs file with curly as its preprocessor below " ++ unwords (optSourceDirs opts) ++ "; nothing to do")
    else do
      announce opts
      forM_ converted $ \(source, target, s) ->
        step opts (source ++ " -> " ++ target) $ do
          BS.writeFile target (TE.encodeUtf8 (stubText s))
          removeFile source
      let command = unwords ("curly build" : buildArguments)
      ok <- if optDryRun opts
        then putStrLn ("would run `" ++ command ++ "`") >> pure True
        else runBuild buildArguments
      plain <- fmap concat $ forM (optSourceDirs opts) $ \d -> do
        hs <- filesBelow ".hs" d
        pure [d | any (\f -> toPosix (d </> f) `notElem` [s | (s, _, _) <- converted]) hs]
      putStr (unlines (genEdits opts [t | (_, t, _) <- converted] plain command))
      unless ok $ do
        hPutStrLn stderr ("curly: migrate: the files are converted, but `" ++ command ++ "` failed; correct the errors above and run it again")
        exitWith (ExitFailure 1)

genEdits :: Options -> [FilePath] -> [FilePath] -> String -> [String]
genEdits opts converted plain command =
  [ "curly: " ++ show (length converted) ++ " file(s) " ++ (if optDryRun opts then "would be" else "are") ++ " .curly files now. The cabal file needs these edits:"
  , "  hs-source-dirs:      " ++ (if null plain
      then "put " ++ optOutDir opts ++ " in place of " ++ intercalate ", " (optSourceDirs opts)
      else "add " ++ optOutDir opts ++ "; " ++ intercalate ", " plain ++ " still " ++ (if length plain == 1 then "has" else "have") ++ " Haskell modules")
  , "  extra-source-files:  add " ++ intercalate ", " converted
  , "  build-tool-depends:  curly:curly can go: cabal compiles the files in " ++ optOutDir opts ++ " without curly"
  , "  ghc-options:         take out `-F -pgmF curly` if it is there"
  , "From now on run `" ++ command ++ "` after a change to a .curly file, or keep `" ++ command ++ " --watch` running."
  ]
