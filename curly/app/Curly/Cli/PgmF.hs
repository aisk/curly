-- |
-- Module      : Curly.Cli.PgmF
-- Description : The @-pgmF@ protocol entry point
--
-- GHC calls a preprocessor as @curly ORIGINAL INPUT OUTPUT [-optF args]@.
-- Four things about this call matter:
--
-- * the @LINE@ pragma carries @ORIGINAL@ exactly as GHC passed it (relative
--   under cabal, absolute under HLS); any normalisation loses hpc's ticks;
-- * @INPUT@ may be a temporary file anywhere: nothing is looked up relative
--   to it, and the diagnostics name @ORIGINAL@;
-- * the options that made GHC call curly (@-F -pgmF curly@ in an
--   @OPTIONS_GHC@ pragma) are removed from the output;
-- * CPP runs before the preprocessor and damages curly source, so an
--   input that went through cpp is rejected.
--
-- The options understood after the three paths (given with @-optF@) are
-- @--positions=full|header@, @--check-output@ and the lint options of
-- "Curly.Lint".  Lint warnings go to stderr, where GHC shows them; a lint
-- error fails the preprocessor.
module Curly.Cli.PgmF
  ( pgmfCommand
  ) where

import Data.Char (isDigit)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as BS
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

import Curly.Cli.Common
import Curly.Config (Config (..))
import Curly.Emit
import Curly.Lint

pgmfCommand :: FilePath -> FilePath -> FilePath -> [String] -> IO ()
pgmfCommand original input output extra = do
  (positions, checkResult, lint) <- options extra (PositionsFull, False, defaultLintConfig)
  (_, src, valid) <- readSource input
  if afterCpp src
    then do
      hPutStrLn stderr (original ++ ":1:1: error: [pgmf/cpp]\n    `-pgmF` mode does not support CPP: cpp runs before the preprocessor and would corrupt curly source (comments, strings); use the generated-directory mode instead (`curly build`)")
      exitWith (ExitFailure 1)
    else do
      config <- projectConfig original
      let opts = (defaultEmitOptions (T.pack original)) { eoPositions = positions, eoPreprocessor = True, eoOverloadedStrings = cfgOverloadedStrings config }
      result <- translate lint checkResult original opts (src, valid)
      case result of
        Translated text -> BS.writeFile output (TE.encodeUtf8 text)
        Failed -> exitWith (ExitFailure 1)
  where
    options [] acc = pure acc
    options (o : rest) (p, c, l)
      | o == "--positions=full" = options rest (PositionsFull, c, l)
      | o == "--positions=header" = options rest (PositionsHeader, c, l)
      | o == "--check-output" = options rest (p, True, l)
      | otherwise = case lintOption o l of
          Just (Right l') -> options rest (p, c, l')
          Just (Left msg) -> die' msg
          Nothing -> die' ("unknown preprocessor option " ++ o
                           ++ " (known: --positions=full|header, --check-output, --lint=..., --no-lint=..., --lint-warn=..., --lint-error=...)")
    -- cpp's output starts with a line marker: `# 1 "file"`
    afterCpp src = case T.words (T.takeWhile (/= '\n') src) of
      ("#" : n : _) -> T.all isDigit n
      _ -> False
