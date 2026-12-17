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
  , Translated (..)
  , translate
  ) where

import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import qualified Data.Text.IO as TIO
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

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
