-- |
-- Module      : Curly.Cli.Check
-- Description : @curly check@: parse and lint files, print their diagnostics
--
-- The diagnostics are those @curly build@ would print for the file: a file
-- without a syntax or lint error is also translated, for the errors only the
-- emitter finds, and the translation is thrown away.
--
-- With @--gen-dir DIR@ the command also verifies, for every file it checks,
-- that the generated directory holds an output made from this very content
-- and with the settings of its @curly.toml@ (a stale @gen/@ is otherwise
-- silent).  It looks the file up
-- in the manifest of the directory and compares the source hash recorded in
-- the last line of the output; nothing is translated.  Rule identifiers:
--
-- [@gen/no-manifest@]  the directory has no manifest
-- [@gen/missing@]      the manifest does not list the file, or its output does not exist
-- [@gen/stale@]        the output was generated from other content or with other settings
module Curly.Cli.Check
  ( checkCommand
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM, unless, when)
import Data.Array (elems)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesDirectoryExist, makeAbsolute)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (normalise, (</>))
import System.IO (hPutStrLn, stderr)

import Curly.Analyse
import Curly.Check (sourceHashPrefix)
import Curly.Cli.Build
import Curly.Cli.Common
import Curly.Config (Config (..))
import Curly.Cst
import Curly.Diagnostic
import Curly.Emit (EmitOptions (..))
import Curly.Lint
import Curly.Parser
import Curly.Position
import Curly.Token

data Options = Options
  { optDumpTokens :: Bool
  , optDumpCst    :: Bool
  , optGenDir     :: Maybe FilePath
  , optLint       :: LintConfig
  , optFiles      :: [FilePath]
  }

usage :: String
usage = unlines $
  [ "usage: curly check [OPTIONS] FILE|DIR..."
  , ""
  , "Parse and lint the files and print the diagnostics as file:line:col: the ones"
  , "`curly build` would print, without writing anything.  A directory stands for"
  , "the .curly files below it and the .hs files that have curly as their"
  , "preprocessor.  The exit code is 1 if there is an error in any of the files;"
  , "warnings do not change it."
  , ""
  , "      --gen-dir DIR        also fail if DIR (the output directory of `curly build`)"
  , "                           has no output generated from the current content of a file"
  , "      --dump-tokens        print the token stream"
  , "      --dump-cst           print the syntax tree"
  ] ++ lintOptionsHelp

checkCommand :: [String] -> IO ()
checkCommand args
  | any (`elem` ["--help", "-h"]) args = putStr usage
  | otherwise = case parseOptions args (Options False False Nothing defaultLintConfig []) of
      Right opts | not (null (optFiles opts)) -> do
        expanded <- forM (optFiles opts) $ \p -> do
          isDir <- doesDirectoryExist p
          if isDir then (,) True . map (p </>) <$> sourceFiles p else pure (False, [p])
        when (any fst expanded && (optDumpTokens opts || optDumpCst opts)) $
          die' "check: --dump-tokens and --dump-cst take files, not a directory"
        manifest <- traverse loadManifest (optGenDir opts)
        failed <- forM (concatMap snd expanded) (check opts manifest)
        when (or failed || manifest == Just Nothing) (exitWith (ExitFailure 1))
      Right _ -> die' "check: no input files (usage: curly check [OPTIONS] FILE|DIR...; see curly check --help)"
      Left bad -> die' ("check: " ++ bad)

parseOptions :: [String] -> Options -> Either String Options
parseOptions [] o = Right o { optFiles = reverse (optFiles o) }
parseOptions ("--dump-tokens" : r) o = parseOptions r o { optDumpTokens = True }
parseOptions ("--dump-cst" : r) o = parseOptions r o { optDumpCst = True }
parseOptions ["--gen-dir"] _ = Left "--gen-dir needs a directory"
parseOptions ("--gen-dir" : d : r) o = parseOptions r o { optGenDir = Just d }
parseOptions (a : r) o
  | "--gen-dir=" `isPrefixOf` a = parseOptions r o { optGenDir = Just (drop (length ("--gen-dir=" :: String)) a) }
  | Just result <- lintOption a (optLint o) = case result of
      Right lint -> parseOptions r o { optLint = lint }
      Left msg -> Left msg
  | "-" `isPrefixOf` a = Left ("unknown option " ++ a)
  | otherwise = parseOptions r o { optFiles = a : optFiles o }

-- | The entries of the manifest of a generated directory as (absolute source
-- path, output path, hash); Nothing (after a message) if there is no manifest.
loadManifest :: FilePath -> IO (Maybe [(FilePath, FilePath, Text)])
loadManifest dir = do
  present <- either (const False) (const True) <$> tryRead (manifestPath dir)
  if not present
    then do
      hPutStrLn stderr (dir ++ ": error: [gen/no-manifest]\n    the generated directory has no manifest (`.curly-manifest`): it is not an output directory of `curly build`, or nothing has been generated yet; run `curly build` first")
      pure Nothing
    else do
      m <- readManifest dir
      fmap Just $ forM (oldEntries m) $ \(h, out, src) -> do
        absolute <- normalise <$> makeAbsolute src
        pure (absolute, dir </> out, h)

tryRead :: FilePath -> IO (Either IOException BS.ByteString)
tryRead f = try (BS.readFile f)

-- | Check one file; returns True if it has errors.
check :: Options -> Maybe (Maybe [(FilePath, FilePath, Text)]) -> FilePath -> IO Bool
check opts manifest file = do
  r <- try (readSource file) :: IO (Either IOException (BS.ByteString, Text, Bool))
  case r of
    Left err -> do
      hPutStrLn stderr (file ++ ": error: [io/read]\n    " ++ show err)
      pure True
    Right source -> checkSource opts manifest file source

checkSource :: Options -> Maybe (Maybe [(FilePath, FilePath, Text)]) -> FilePath -> (BS.ByteString, Text, Bool) -> IO Bool
checkSource opts manifest file (bytes, src, valid) = do
  -- still show what the lexer makes of it, with U+FFFD in place of the bad bytes
  unless valid $ hPutStrLn stderr (file ++ ":1:1: error: [io/invalid-utf8]\n    the source file is not valid UTF-8")
  config <- projectConfig file
  let analysis = analyseSource (optLint opts) checkEmitOptions { eoOverloadedStrings = cfgOverloadedStrings config } src
      result = anParsed analysis
      diags = anDiagnostics analysis
  when (optDumpTokens opts) $ mapM_ (TIO.putStrLn . showToken) (elems (parseTokenArray result))
  when (optDumpCst opts) $ TIO.putStr (dumpNode defaultDumpOptions { dumpPositions = True } (parseTree result))
  printDiagnostics file src diags
  stale <- case manifest of
    Just (Just entries) -> outputProblem entries file (outputHash config bytes)
    _ -> pure False
  pure (not valid || any isError diags || stale)

-- | Report the file if the generated directory has no output made from
-- these bytes.
outputProblem :: [(FilePath, FilePath, Text)] -> FilePath -> Text -> IO Bool
outputProblem entries file hash = do
  absolute <- normalise <$> makeAbsolute file
  case [(out, h) | (src, out, h) <- entries, src == absolute] of
    [] -> problem "gen/missing" "the manifest of the generated directory does not list this file: no Haskell has been generated for it yet; run `curly build`"
    ((out, _) : _) -> do
      content <- tryRead out
      case content of
        Left _ -> problem "gen/missing" ("the generated file `" ++ out ++ "` does not exist; run `curly build`")
        Right hs
          | recordedHash hs == Just hash -> pure False
          | otherwise -> problem "gen/stale"
              ("`" ++ out ++ "` was generated from another version of this file or with other settings of `curly.toml` (the source hash differs), so GHC is compiling stale code; run `curly build` (`curly build --watch` during development)")
  where
    problem rule msg = do
      hPutStrLn stderr (file ++ ":1:1: error: [" ++ rule ++ "]\n    " ++ msg)
      pure True
    -- the hash in the last line of a generated file
    recordedHash hs = case reverse (T.lines (fst (decodeSource hs))) of
      (l : _) -> T.stripPrefix sourceHashPrefix l
      [] -> Nothing

showToken :: Token -> Text
showToken t = T.intercalate " " $ filter (not . T.null)
  [ T.pack (show (tokIndex t))
  , pos (spanStart (tokSpan t)) <> "-" <> pos (spanEnd (tokSpan t))
  , T.pack (show (tokKind t))
  , if tokAuto t then "auto" else T.pack (show (tokText t))
  , case tokOcc t of
      OccNone -> ""
      o -> T.toLower (T.drop 3 (T.pack (show o)))
  , flag "ws-before" (tokWsBefore t), flag "ws-after" (tokWsAfter t), flag "first-on-line" (tokFirstOnLine t)
  , if tokMatch t >= 0 then "match=" <> T.pack (show (tokMatch t)) else ""
  , flag "LAM" (tokLam t), flag "COND" (tokCond t), flag "MISMATCHED" (tokMismatched t)
  ]
  where
    pos p = T.pack (show (posLine p)) <> ":" <> T.pack (show (posCol p))
    flag name b = if b then name else ""
