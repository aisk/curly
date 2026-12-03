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
import Curly.Lsp.Hls (HlsSettings (..), defaultHlsSettings)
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
  , "and reports GHC's diagnostics, with hints.  With --hls it puts a"
  , "haskell-language-server behind the .curly files of a project whose generated"
  , "directory cabal compiles, for hover, completion, definitions, references and"
  , "type errors while you type.  It is started by an editor; see editors/."
  , ""
  , "      --build              run the build command; the editor can switch this on"
  , "                           and off as well (setting curly.build.enable)"
  , "      --build-command=CMD  the shell command to run, in the workspace folder"
  , "                           (default: " ++ T.unpack defaultCommand ++ "); implies --build"
  , "      --raw-messages       show GHC's messages as GHC wrote them; by default the"
  , "                           types they quote are written in curly notation (the"
  , "                           editor's setting is curly.build.rawMessages)"
  , "      --hls[=PROGRAM]      run haskell-language-server for the .curly files (default"
  , "                           program: " ++ T.unpack (hlsPath defaultHlsSettings) ++ "; the editor's"
  , "                           settings are curly.hls.enable and curly.hls.path)"
  , "      --hls-arg=ARG        an argument for it, after --lsp; may be repeated"
  , "      --hls-out-dir=DIR    the output directory of curly build, relative to the"
  , "                           package (default: " ++ T.unpack (hlsOutDir defaultHlsSettings) ++ ")"
  , "      --hls-source-dir=DIR a source directory of curly build (default: src); may be"
  , "                           repeated"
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
    _ -> case options args (sourceDirs args defaultConfig { cfgVersion = T.pack (showVersion version) }) of
      Left problem -> do
        hPutStrLn stderr ("curly-lsp: " ++ problem)
        hPutStr stderr usage
        exitWith (ExitFailure 2)
      Right cfg -> serve cfg stdin stdout >>= exitWith

-- The --hls-source-dir options of a command line.
sourceDirs :: [String] -> Config -> Config
sourceDirs args cfg = case [d | a <- args, Just d <- [T.stripPrefix "--hls-source-dir=" (T.pack a)], not (T.null (T.strip d))] of
  [] -> cfg
  dirs -> cfg { cfgHls = (cfgHls cfg) { hlsSourceDirs = dirs } }

options :: [String] -> Config -> Either String Config
options [] cfg = Right cfg { cfgExtensions = reverse (cfgExtensions cfg) }
options (o : rest) cfg
  | o == "--hls" = options rest (hls (\h -> h { hlsEnable = True }))
  | Just program <- value "--hls=" = options rest (hls (\h -> h { hlsEnable = True, hlsPath = program }))
  | Just argument <- T.stripPrefix "--hls-arg=" (T.pack o) = options rest (hls (\h -> h { hlsArguments = hlsArguments h ++ [argument] }))
  | Just dir <- value "--hls-out-dir=" = options rest (hls (\h -> h { hlsOutDir = dir }))
  -- taken together in 'sourceDirs': the first one replaces the default
  | Just _ <- value "--hls-source-dir=" = options rest cfg
  | any (`T.isPrefixOf` T.pack o) ["--hls=", "--hls-out-dir=", "--hls-source-dir="] = Left (takeWhile (/= '=') o ++ " needs a value")
  where
    hls f = cfg { cfgHls = f (cfgHls cfg) }
    value prefix = case T.stripPrefix prefix (T.pack o) of
      Just v | not (T.null (T.strip v)) -> Just v
      _ -> Nothing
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
