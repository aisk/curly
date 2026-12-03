-- |
-- Module      : Curly.Cli.Fmt
-- Description : @curly fmt@: format curly source files
--
-- The work is done by "Curly.Format".  This module reads the files, decides
-- what happens with the result (standard output, the file itself, or only a
-- comparison) and reports the files that cannot be formatted.
--
-- Exit codes: 0, nothing to report; 1, a file could not be formatted (it has
-- syntax errors, is not UTF-8, cannot be read) or, with @--check@, is not
-- formatted; 2, a usage error.
module Curly.Cli.Fmt
  ( fmtCommand
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM, when)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Directory (copyPermissions, doesDirectoryExist, renameFile)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

import Curly.Cli.Build (curlyFiles)
import Curly.Cli.Common
import Curly.Format
import Curly.Pragma (extensionOption, extensionOptionHelp)

data Mode = ToStdout | InPlace | Check
  deriving Eq

data Options = Options
  { optMode       :: Mode
  , optStdin      :: Bool
  , optPaths      :: [FilePath]
  , optExtensions :: [Text]
  , optWidth      :: Int
  }

usage :: String
usage = unlines $
  [ "usage: curly fmt [OPTIONS] FILE|DIR..."
  , "       curly fmt --stdin [OPTIONS]"
  , ""
  , "Format curly source.  Without an option the formatted text of the one FILE is"
  , "written to standard output.  A directory stands for the .curly files below it."
  , "A file with syntax errors is reported and left alone."
  , ""
  , "  -w, --write              rewrite the files in place; prints the files it changed"
  , "      --check              write nothing; print the files that are not formatted"
  , "                           and exit with 1 if there is one"
  , "      --stdin              read the source from standard input and write the"
  , "                           result to standard output (with --check: compare only)"
  , "      --width N            the line width to aim at (default: 100)"
  ] ++ extensionOptionHelp

fmtCommand :: [String] -> IO ()
fmtCommand args
  | any (`elem` ["--help", "-h"]) args = putStr usage
  | otherwise = case parseOptions args (Options ToStdout False [] [] (fmtWidth defaultFormatOptions)) of
      Left bad -> die' ("fmt: " ++ bad)
      Right opts
        | optStdin opts, not (null (optPaths opts)) -> die' "fmt: --stdin takes no files"
        | optStdin opts, optMode opts == InPlace -> die' "fmt: --stdin cannot be combined with --write"
        | optStdin opts -> do
            (src, valid) <- decodeSource <$> BS.getContents
            ok <- one opts "<stdin>" (src, valid)
            when (not ok) (exitWith (ExitFailure 1))
        | null (optPaths opts) -> die' "fmt: no input files (usage: curly fmt [OPTIONS] FILE|DIR...; see curly fmt --help)"
        | otherwise -> do
            expanded <- forM (optPaths opts) $ \p -> do
              isDir <- doesDirectoryExist p
              if isDir then (,) True . map (p </>) <$> curlyFiles p else pure (False, [p])
            let files = concatMap snd expanded
            when (optMode opts == ToStdout && (any fst expanded || length files /= 1)) $
              die' "fmt: several files or a directory need --write or --check"
            oks <- forM files $ \f -> do
              r <- try (readSource f) :: IO (Either IOException (BS.ByteString, Text, Bool))
              case r of
                Left err -> hPutStrLn stderr (f ++ ": error: [io/read]\n    " ++ show err) >> pure False
                Right (_, src, valid) -> one opts f (src, valid)
            when (not (and oks)) (exitWith (ExitFailure 1))

parseOptions :: [String] -> Options -> Either String Options
parseOptions [] o = Right o { optPaths = reverse (optPaths o), optExtensions = reverse (optExtensions o) }
parseOptions args o
  | Just result <- extensionOption args = case result of
      Right (e, r) -> parseOptions r o { optExtensions = e : optExtensions o }
      Left msg -> Left msg
parseOptions (a : r) o
  | a `elem` ["-w", "--write"] = mode InPlace
  | a == "--check" = mode Check
  | a == "--stdin" = parseOptions r o { optStdin = True }
  | a == "--width" = case r of
      (n : r') | [(w, "")] <- reads n, w > 0 -> parseOptions r' o { optWidth = w }
      _ -> Left "--width needs a positive number"
  | "-" `isPrefixOf` a, a /= "-" = Left ("unknown option " ++ a)
  | otherwise = parseOptions r o { optPaths = a : optPaths o }
  where
    mode m | optMode o `notElem` [ToStdout, m] = Left "--write and --check cannot be combined"
           | otherwise = parseOptions r o { optMode = m }

-- | Format one source; False if it could not be formatted or, with
-- @--check@, is not formatted.
one :: Options -> FilePath -> (Text, Bool) -> IO Bool
one opts file (src, valid)
  | not valid = do
      hPutStrLn stderr (file ++ ":1:1: error: [io/invalid-utf8]\n    the source file is not valid UTF-8")
      pure False
  | otherwise = case formatSource defaultFormatOptions { fmtExtensions = optExtensions opts, fmtWidth = optWidth opts } src of
      Left err -> TIO.hPutStr stderr (renderFormatError file src err) >> pure False
      Right out -> case optMode opts of
        ToStdout -> BS.putStr (TE.encodeUtf8 out) >> pure True
        Check
          | out == src -> pure True
          | otherwise -> putStrLn file >> pure False
        InPlace
          | out == src -> pure True
          | otherwise -> do
              -- a temporary file next to it, then a rename: never half a file
              let tmp = file ++ ".curly-tmp"
              BS.writeFile tmp (TE.encodeUtf8 out)
              copyPermissions file tmp
              renameFile tmp file
              putStrLn file
              pure True
