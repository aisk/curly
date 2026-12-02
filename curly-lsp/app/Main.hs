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
  ] ++ lintOptionsHelp

main :: IO ()
main = do
  args <- getArgs
  case args of
    _ | any (`elem` ["--help", "-h"]) args -> putStr usage
    ["--version"] -> putStrLn ("curly-lsp " ++ showVersion version)
    _ -> case options args defaultLintConfig of
      Left problem -> do
        hPutStrLn stderr ("curly-lsp: " ++ problem)
        hPutStr stderr usage
        exitWith (ExitFailure 2)
      Right lint ->
        serve (Config lint (T.pack (showVersion version))) stdin stdout >>= exitWith

options :: [String] -> LintConfig -> Either String LintConfig
options [] lint = Right lint
options ("--stdio" : rest) lint = options rest lint
options (o : rest) lint = case lintOption o lint of
  Just (Right lint') -> options rest lint'
  Just (Left problem) -> Left problem
  Nothing -> Left ("unknown option " ++ o)
