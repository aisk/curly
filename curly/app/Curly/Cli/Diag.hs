{-# LANGUAGE LambdaCase #-}
-- |
-- Module      : Curly.Cli.Diag
-- Description : @curly diag@: build output with hints for GHC's diagnostics
--
-- curly translates text and never runs GHC, so the hints of
-- "Curly.Ghc.Hint" can only be given by something that sees the output of
-- the build.  @curly diag -- COMMAND@ runs a build command and is that
-- something; without a command it reads the output from standard input.
-- The lines are passed through with two changes to GHC's diagnostics.  The
-- types in a message are written in curly notation ("Curly.Ghc.Rewrite";
-- @--raw-messages@ leaves them as GHC wrote them).  And after the message of
-- a diagnostic that has a hint, and before its source excerpt, a line is
-- added:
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
import Data.Maybe (listToMaybe)
import System.Directory (getCurrentDirectory)
import System.Exit (exitWith)
import System.FilePath (takeExtension)
import System.IO
import System.Process

import Curly.Cli.Common
import Curly.Ghc.Hint
import Curly.Ghc.Locate
import Curly.Ghc.Output
import Curly.Ghc.Rewrite
import Curly.Parser

usage :: String
usage = unlines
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
  , "In GHC's messages about curly sources, the types are shown in curly notation:"
  , "`Map<k, [v]>` for `Map k [v]`.  Expressions, and whatever curly is not sure to"
  , "be a type it can write, stay as GHC printed them."
  , ""
  , "The paths in the diagnostics are looked up from the current directory, which"
  , "should be the one the build runs in, and in the packages below it."
  , ""
  , "      --raw-messages       print GHC's messages unchanged, types in Haskell notation"
  ]

diagCommand :: [String] -> IO ()
diagCommand args
  | any (`elem` ["--help", "-h"]) options = putStr usage
  | otherwise = case filter (/= "--raw-messages") options of
      (o : _) -> die' ("diag: unknown option " ++ o ++ " (the build command goes after `--`; see curly diag --help)")
      [] -> do
        base <- getCurrentDirectory
        packages <- findPackages base
        cache <- newIORef M.empty
        let run = annotate ("--raw-messages" `notElem` options) base packages cache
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

-- | Copy build output to standard output, with the types of GHC's messages
-- in curly notation if asked to, and with the hints.  The sources the
-- diagnostics name are read once each.
annotate :: Bool -> FilePath -> [Package] -> IORef (M.Map FilePath (Maybe Source)) -> BL.ByteString -> IO ()
annotate rewrite base packages cache output = do
  hSetBuffering stdout LineBuffering
  mapM_ chunk (buildOutputChunks' (TLE.decodeUtf8With TE.lenientDecode output))
  hFlush stdout
  where
    chunk = \case
      ChunkLine l -> TIO.putStrLn l
      ChunkDiagnostic d message excerpt -> do
        found <- sourceOf d
        -- a diagnostic written as JSON is one line and stays as it is
        let json = "{" `T.isPrefixOf` T.concat (take 1 message)
            hints = maybe [] (\s -> ghcHints (srcParsed s) d) found
            -- GHC's message about a curly source; curly's own messages are
            -- in curly notation already, and a message about a Haskell
            -- module of the package is best left in Haskell
            curlySource = maybe (takeExtension (ghcFile d) == ".curly") srcCurly found
            -- the `package> ` of a stack build stays in front of every
            -- line, and the message is read without it
            (prefixes, texts) = unzip (map splitBuildPrefix message)
            prefix = T.concat (take 1 prefixes)
            rewritten = maybe rewriteMessageLines (\s -> rewriteMessageLinesAt (srcParsed s) (ghcStart d)) found texts
            -- lines that the rewriting leaves out are few, and all lines
            -- of a diagnostic have the same prefix
            shown | all (== prefix) prefixes = map (prefix <>) rewritten
                  | length rewritten == length message = zipWith (<>) prefixes rewritten
                  | otherwise = message
        mapM_ TIO.putStrLn
          (if rewrite && not json && curlySource && ghcRule d == Nothing then shown else message)
        mapM_ (\h -> TIO.putStrLn (prefix <> "    " <> renderHint h)) (if json then [] else hints)
        mapM_ TIO.putStrLn excerpt

    sourceOf d = do
      sources <- mapM source (candidates base packages d)
      pure (listToMaybe [s | Just s <- sources])

    source file = do
      known <- M.lookup file <$> readIORef cache
      case known of
        Just result -> pure result
        Nothing -> do
          bytes <- try (BS.readFile file)
          let result = case bytes of
                Left e -> const Nothing (e :: IOException)
                Right b -> case TE.decodeUtf8' b of
                  Left _ -> Nothing
                  Right text -> Just (Source (parseModule text) (takeExtension file == ".curly" || preprocessed text))
          modifyIORef' cache (M.insert file result)
          pure result

-- | A file a diagnostic names.
data Source = Source
  { srcParsed :: ParseResult
  , srcCurly  :: Bool   -- ^ a @.curly@ file, or a file that has curly as its preprocessor
  }

-- | Whether a file that is not named @.curly@ is a curly source: one of
-- the pragmas at its top is an @OPTIONS_GHC@ that names curly after
-- @-pgmF@.
preprocessed :: Text -> Bool
preprocessed = any selects . takeWhile pragma . filter (not . T.null) . map T.strip . T.lines
  where
    pragma l = "{-#" `T.isPrefixOf` l
    selects l = "OPTIONS" `T.isInfixOf` l && "curly" `T.isInfixOf` snd (T.breakOn "-pgmF" l)

-- The chunks of output that arrives piece by piece.  A chunk is produced as
-- soon as the lines that decide it are there.
buildOutputChunks' :: TL.Text -> [Chunk]
buildOutputChunks' = buildOutputChunksFrom . map TL.toStrict . TL.lines
