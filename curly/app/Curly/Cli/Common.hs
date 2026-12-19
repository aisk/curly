-- |
-- Module      : Curly.Cli.Common
-- Description : Reading sources and printing diagnostics, shared by the commands
module Curly.Cli.Common
  ( readSource
  , decodeSource
  , printDiagnostics
  , die'
  , warn
  , toPosix
  , projectConfig
  , filesWhere
  , sourceFiles
  , preprocessed
  , Translated (..)
  , translate
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf, sort)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import qualified Data.Text.IO as TIO
import System.Directory (doesDirectoryExist, listDirectory)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeExtension, (</>))
import System.IO (IOMode (..), hPutStrLn, stderr, withBinaryFile)

import Curly.Analyse
import Curly.Check
import Curly.Config
import Curly.Diagnostic
import Curly.Emit
import Curly.Lint

-- | The bytes of a file and their decoding.  curly sources are UTF-8;
-- invalid bytes are replaced by U+FFFD and reported.
readSource :: FilePath -> IO (BS.ByteString, Text, Bool)
readSource file = do
  bytes <- BS.readFile file
  let (text, valid) = decodeSource bytes
  pure (bytes, text, valid)

decodeSource :: BS.ByteString -> (Text, Bool)
decodeSource bytes = case TE.decodeUtf8' bytes of
  Right t -> (t, True)
  Left _ -> (TE.decodeUtf8With TE.lenientDecode bytes, False)

-- | Print diagnostics in GHC's @file:line:col@ shape on stderr.
printDiagnostics :: FilePath -> Text -> [Diagnostic] -> IO ()
printDiagnostics _ _ [] = pure ()
printDiagnostics file src diags = TIO.hPutStr stderr (renderDiagnostics file src diags)

die' :: String -> IO a
die' msg = hPutStrLn stderr ("curly: " ++ msg) >> exitWith (ExitFailure 2)

warn :: String -> IO ()
warn msg = hPutStrLn stderr ("curly: " ++ msg)

-- | The settings of the project a file belongs to; a @curly.toml@ with a
-- mistake ends the program.
projectConfig :: FilePath -> IO Config
projectConfig file = configFor file >>= either (\msg -> hPutStrLn stderr msg >> exitWith (ExitFailure 1)) pure

-- | The files below a directory that the test accepts, relative to the
-- directory, sorted.  The test is given the path of the file as it can be
-- opened.  Directories whose name starts with a dot are skipped.
filesWhere :: (FilePath -> IO Bool) -> FilePath -> IO [FilePath]
filesWhere wanted root = sort <$> go ""
  where
    go rel = do
      names <- sort <$> listDirectory (root </> rel)
      fmap concat $ forM names $ \name -> do
        let path = rel </> name
        isDir <- doesDirectoryExist (root </> path)
        if isDir
          then if "." `isPrefixOf` name then pure [] else go path
          else (\ok -> [path | ok]) <$> wanted (root </> path)

-- | The curly sources a directory stands for where a command takes one:
-- the @.curly@ files below it, and the @.hs@ files that have curly as their
-- preprocessor.  Of a @.hs@ file only the beginning is read, and one that
-- cannot be read is none.
sourceFiles :: FilePath -> IO [FilePath]
sourceFiles = filesWhere $ \file -> case takeExtension file of
  ".curly" -> pure True
  ".hs" -> do
    top <- try (withBinaryFile file ReadMode (\h -> BS.hGet h 8192)) :: IO (Either IOException BS.ByteString)
    pure (either (const False) (preprocessed . TE.decodeUtf8With TE.lenientDecode) top)
  _ -> pure False

-- | Whether a file that is not named @.curly@ is a curly source: one of
-- the pragmas at its top is an @OPTIONS_GHC@ that names curly after
-- @-pgmF@.
preprocessed :: Text -> Bool
preprocessed = any selects . takeWhile pragma . filter (not . T.null) . map T.strip . T.lines
  where
    pragma l = "{-#" `T.isPrefixOf` l
    selects l = "OPTIONS" `T.isInfixOf` l && "curly" `T.isInfixOf` snd (T.breakOn "-pgmF" l)

-- | Paths in @LINE@ pragmas and in the manifest use forward slashes.
toPosix :: FilePath -> FilePath
toPosix = map (\c -> if c == '\\' then '/' else c)

-- | The outcome of translating one source text.
data Translated
  = Translated Text          -- ^ the Haskell text
  | Failed                   -- ^ diagnostics were printed

-- | Translate a source, print its diagnostics (those of the parser, of the
-- lint and of the emitter) under the given display name and, if asked to,
-- run the invariant checker on the result.  An error of any of them means
-- there is no output; warnings do not.
translate :: LintConfig -> Bool -> FilePath -> EmitOptions -> (Text, Bool) -> IO Translated
translate lint checkResult display opts (src, validUtf8) = do
  if not validUtf8
    then do
      hPutStrLn stderr (display ++ ":1:1: error: [io/invalid-utf8]\n    the source file is not valid UTF-8")
      pure Failed
    else do
      let analysis = analyseSource lint opts src
      printDiagnostics display src (anDiagnostics analysis)
      case anEmitted analysis of
        Nothing -> pure Failed
        Just r
          | checkResult
          , vs@(_ : _) <- checkOutput (CheckOptions (eoLinePath opts) (eoPositions opts)) src (erText r) -> do
              mapM_ (TIO.hPutStrLn stderr . renderViolation (display ++ " (output)")) vs
              hPutStrLn stderr (display ++ ": error: [internal/invariant]\n    the generated Haskell violates the emit invariants (" ++ T.unpack (T.intercalate ", " (map vRule vs)) ++ "); this is a bug in curly, please report it")
              pure Failed
          | otherwise -> pure (Translated (erText r))
