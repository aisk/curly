{-# LANGUAGE LambdaCase #-}
-- |
-- Module      : Curly.Cli.Diag
-- Description : @curly diag@: build output with hints for GHC's diagnostics
--
-- curly translates text and never runs GHC, so the hints of
-- "Curly.Ghc.Hint" can only be given by something that sees the output of
-- the build.  @curly diag -- COMMAND@ runs a build command and is that
-- something; without a command it reads the output from standard input.
-- Every line is passed through as it is.  After the message of a diagnostic
-- that has a hint, and before its source excerpt, a line is added:
--
-- > src/Main.curly:5:12: error: [GHC-83865]
-- >     • Couldn't match type: IO String
-- >     ...
-- >     curly: `line` is bound with `let line = getLine()`, which names ...
-- >   |
-- > 5 |   putStrLn(line)
-- >   |            ^^^^
--
-- The output is handled as it arrives: a diagnostic is printed when the
-- line after it has been read.
module Curly.Cli.Diag
  ( diagCommand
  ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import System.Directory (getCurrentDirectory)
import System.Exit (exitWith)
import System.IO
import System.Process

import Curly.Cli.Common
import Curly.Ghc.Hint
import Curly.Ghc.Locate
import Curly.Ghc.Output
import Curly.Parser
import Curly.Pragma (extensionOption, extensionOptionHelp)

usage :: String
usage = unlines $
  [ "usage: curly diag [OPTIONS] -- COMMAND [ARGUMENT...]"
  , "       curly diag [OPTIONS]"
  , ""
  , "Run a build command and print its output, standard output and standard error"
  , "together, on standard output.  After a diagnostic of GHC for which curly has a"
  , "hint, a line that starts with `curly:` is added.  The exit code is the one of"
  , "the command.  Without a command, the build output is read from standard input:"
  , ""
  , "    curly diag -- cabal build"
  , "    cabal build 2>&1 | curly diag"
  , ""
  , "The paths in the diagnostics are looked up from the current directory, which"
  , "should be the one the build runs in, and in the packages below it."
  , ""
  ] ++ extensionOptionHelp

diagCommand :: [String] -> IO ()
diagCommand args
  | any (`elem` ["--help", "-h"]) options = putStr usage
  | otherwise = case parseOptions options [] of
      Left bad -> die' ("diag: " ++ bad)
      Right exts -> do
        base <- getCurrentDirectory
        packages <- findPackages base
        cache <- newIORef M.empty
        let run = annotate exts base packages cache
        case command of
          Nothing -> BL.getContents >>= run
          Just [] -> die' "diag: no command after `--` (usage: curly diag [OPTIONS] -- COMMAND [ARGUMENT...])"
          Just (program : arguments) -> do
            hFlush stdout
            (readEnd, writeEnd) <- createPipe
            started <- try (createProcess (proc program arguments)
              { std_out = UseHandle writeEnd, std_err = UseHandle writeEnd })
            case started of
              Left e -> die' ("diag: cannot run " ++ program ++ ": " ++ show (e :: IOException))
              Right (_, _, _, process) -> do
                BL.hGetContents readEnd >>= run
                code <- waitForProcess process
                hFlush stdout
                exitWith code
  where
    (options, command) = case break (== "--") args of
      (before, _ : after) -> (before, Just after)
      (before, []) -> (before, Nothing)

parseOptions :: [String] -> [Text] -> Either String [Text]
parseOptions [] exts = Right (reverse exts)
parseOptions args@(o : _) exts = case extensionOption args of
  Just (Right (e, rest)) -> parseOptions rest (e : exts)
  Just (Left problem) -> Left problem
  Nothing -> Left ("unknown option " ++ o ++ " (the build command goes after `--`; see curly diag --help)")

-- | Copy build output to standard output, with the hints.  The sources the
-- diagnostics name are read once each.
annotate :: [Text] -> FilePath -> [Package] -> IORef (M.Map FilePath (Maybe ParseResult)) -> BL.ByteString -> IO ()
annotate exts base packages cache output = do
  hSetBuffering stdout LineBuffering
  mapM_ chunk (buildOutputChunks' (TLE.decodeUtf8With TE.lenientDecode output))
  hFlush stdout
  where
    chunk = \case
      ChunkLine l -> TIO.putStrLn l
      ChunkDiagnostic d message excerpt -> do
        hints <- hintsFor d
        mapM_ TIO.putStrLn message
        -- a diagnostic written as JSON is one line and stays one
        mapM_ (\h -> TIO.putStrLn ("    " <> renderHint h)) (if "{" `T.isPrefixOf` T.concat (take 1 message) then [] else hints)
        mapM_ TIO.putStrLn excerpt

    hintsFor d = do
      sources <- mapM source (candidates base packages d)
      pure (case [p | Just p <- sources] of
        (parsed : _) -> ghcHints parsed d
        [] -> [])

    source file = do
      known <- M.lookup file <$> readIORef cache
      case known of
        Just result -> pure result
        Nothing -> do
          bytes <- try (BS.readFile file)
          let result = case bytes of
                Left e -> const Nothing (e :: IOException)
                Right b -> either (const Nothing) (Just . parseModuleWith exts) (TE.decodeUtf8' b)
          modifyIORef' cache (M.insert file result)
          pure result

-- The chunks of output that arrives piece by piece.  A chunk is produced as
-- soon as the lines that decide it are there.
buildOutputChunks' :: TL.Text -> [Chunk]
buildOutputChunks' = buildOutputChunksFrom . map TL.toStrict . TL.lines
