-- |
-- Module      : Main
-- Description : The @curly-lsp@ executable: the language server on stdin and stdout
module Main (main) where

import qualified Data.Text as T
import Data.Version (showVersion)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStr, hPutStrLn, stderr, stdin, stdout)

import Curly.Lint (LintConfig, defaultLintConfig, lintOption, lintOptionsHelp)
import Curly.Pragma (extensionOption, extensionOptionHelp)
import Curly.Lsp.Server
import Paths_curly_lsp (version)

usage :: String
usage = unlines $
  [ "usage: curly-lsp [OPTIONS]"
  , ""
  , "A language server (LSP over stdin and stdout) that reports curly's syntax"
  , "errors and lint findings for .curly files and for .hs files that start with"
  , "{-# OPTIONS_GHC -F -pgmF curly #-}.  It is started by an editor; see editors/."
  , ""
  , "      --stdio              accepted and ignored (stdio is the only transport)"
  , "      --version"
  , "  -h, --help"
  ] ++ extensionOptionHelp ++ lintOptionsHelp

main :: IO ()
main = do
  args <- getArgs
  case args of
    _ | any (`elem` ["--help", "-h"]) args -> putStr usage
    ["--version"] -> putStrLn ("curly-lsp " ++ showVersion version)
    _ -> case options args (defaultLintConfig, []) of
      Left problem -> do
        hPutStrLn stderr ("curly-lsp: " ++ problem)
        hPutStr stderr usage
        exitWith (ExitFailure 2)
      Right (lint, exts) ->
        serve (Config lint (T.pack (showVersion version)) exts) stdin stdout >>= exitWith

options :: [String] -> (LintConfig, [T.Text]) -> Either String (LintConfig, [T.Text])
options [] (lint, exts) = Right (lint, reverse exts)
options args@(o : rest) (lint, exts)
  | Just result <- extensionOption args = case result of
      Right (e, rest') -> options rest' (lint, e : exts)
      Left problem -> Left problem
  | o == "--stdio" = options rest (lint, exts)
  | otherwise = case lintOption o lint of
      Just (Right lint') -> options rest (lint', exts)
      Just (Left problem) -> Left problem
      Nothing -> Left ("unknown option " ++ o)
