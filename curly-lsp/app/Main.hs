-- |
-- Module      : Main
-- Description : The @curly-lsp@ executable: the language server on stdin and stdout
module Main (main) where

import qualified Data.Text as T
import Data.Version (showVersion)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStr, hPutStrLn, stderr, stdin, stdout)

import Curly.Lint (lintOption, lintOptionsHelp)
import Curly.Pragma (extensionOption, extensionOptionHelp)
import Curly.Lsp.Build (Settings (..), defaultCommand)
import Curly.Lsp.Server
import Paths_curly_lsp (version)

usage :: String
usage = unlines $
  [ "usage: curly-lsp [OPTIONS]"
  , ""
  , "A language server (LSP over stdin and stdout) for .curly files and for .hs files"
  , "that start with {-# OPTIONS_GHC -F -pgmF curly #-}.  It reports curly's syntax"
  , "errors and lint findings and gives the outline and the folding ranges of a file."
  , "If it is told to, it also runs the build of the project when a file is saved"
  , "and reports GHC's diagnostics, with hints.  It is started by an editor; see"
  , "editors/."
  , ""
  , "      --build              run the build command; the editor can switch this on"
  , "                           and off as well (setting curly.build.enable)"
  , "      --build-command=CMD  the shell command to run, in the workspace folder"
  , "                           (default: " ++ T.unpack defaultCommand ++ "); implies --build"
  , "      --raw-messages       show GHC's messages as GHC wrote them; by default the"
  , "                           types they quote are written in curly notation (the"
  , "                           editor's setting is curly.build.rawMessages)"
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
    _ -> case options args defaultConfig { cfgVersion = T.pack (showVersion version) } of
      Left problem -> do
        hPutStrLn stderr ("curly-lsp: " ++ problem)
        hPutStr stderr usage
        exitWith (ExitFailure 2)
      Right cfg -> serve cfg stdin stdout >>= exitWith

options :: [String] -> Config -> Either String Config
options [] cfg = Right cfg { cfgExtensions = reverse (cfgExtensions cfg) }
options args@(o : rest) cfg
  | Just result <- extensionOption args = case result of
      Right (e, rest') -> options rest' cfg { cfgExtensions = e : cfgExtensions cfg }
      Left problem -> Left problem
  | o == "--stdio" = options rest cfg
  | o == "--build" = options rest cfg { cfgSettings = (cfgSettings cfg) { setBuild = True } }
  | o == "--raw-messages" = options rest cfg { cfgSettings = (cfgSettings cfg) { setRawMessages = True } }
  | Just command <- T.stripPrefix "--build-command=" (T.pack o) =
      if T.null (T.strip command)
        then Left "--build-command needs a command"
        else options rest cfg { cfgSettings = (cfgSettings cfg) { setBuild = True, setCommand = command } }
  | otherwise = case lintOption o (cfgLint cfg) of
      Just (Right lint') -> options rest cfg { cfgLint = lint' }
      Just (Left problem) -> Left problem
      Nothing -> Left ("unknown option " ++ o)
