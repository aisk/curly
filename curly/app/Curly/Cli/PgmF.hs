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

import qualified Data.Set as S

import Curly.Cli.Common
import Curly.Emit
import Curly.Lexer (lexExtensions, lexSourceWith)
import Curly.Lint
import Curly.Pragma (extensionOption)

pgmfCommand :: FilePath -> FilePath -> FilePath -> [String] -> IO ()
pgmfCommand original input output extra = do
  ((positions, checkResult, lint), exts) <- options extra ((PositionsFull, False, defaultLintConfig), [])
  (_, src, valid) <- readSource input
  if afterCpp src || S.member "CPP" (lexExtensions (lexSourceWith exts src))
    then do
      hPutStrLn stderr (original ++ ":1:1: error: [pgmf/cpp]\n    `-pgmF` mode does not support CPP: cpp runs before the preprocessor and would corrupt curly source (comments, strings); use the generated-directory mode instead (`curly build`)")
      exitWith (ExitFailure 1)
    else do
      let opts = (defaultEmitOptions (T.pack original)) { eoPositions = positions, eoPreprocessor = True, eoExtensions = exts }
      result <- translate lint checkResult original opts (src, valid)
      case result of
        Translated text -> BS.writeFile output (TE.encodeUtf8 text)
        Failed -> exitWith (ExitFailure 1)
  where
    options [] (acc, exts) = pure (acc, reverse exts)
    options args@(o : rest) (acc@(p, c, l), exts)
      | Just result <- extensionOption args = case result of
          Right (e, rest') -> options rest' (acc, e : exts)
          Left msg -> die' msg
      | o == "--positions=full" = options rest ((PositionsFull, c, l), exts)
      | o == "--positions=header" = options rest ((PositionsHeader, c, l), exts)
      | o == "--check-output" = options rest ((p, True, l), exts)
      | otherwise = case lintOption o l of
          Just (Right l') -> options rest ((p, c, l'), exts)
          Just (Left msg) -> die' msg
          Nothing -> die' ("unknown preprocessor option " ++ o
                           ++ " (known: --positions=full|header, --check-output, -X EXT, --lint=..., --no-lint=..., --lint-warn=..., --lint-error=...)")
    -- cpp's output starts with a line marker: `# 1 "file"`
    afterCpp src = case T.words (T.takeWhile (/= '\n') src) of
      ("#" : n : _) -> T.all isDigit n
      _ -> False
