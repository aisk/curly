-- |
-- Module      : Main
-- Description : The @curly@ command line tool
--
-- > curly build [OPTIONS] [SOURCE-DIR...]     translate a source tree
-- > curly check [OPTIONS] FILE...             parse and lint files, print diagnostics
-- > curly diag [OPTIONS] [-- COMMAND...]      build output with hints for GHC's diagnostics
-- > curly fmt [OPTIONS] FILE|DIR...           format source files
-- > curly migrate --to=pgmf|gen [DIR...]      convert between the two project layouts
-- > curly ORIGINAL INPUT OUTPUT [OPTIONS]     the protocol GHC speaks to a -pgmF preprocessor
--
-- The command line is parsed by hand: there are six commands and a dozen
-- flags, and the tool should depend on boot libraries only.
module Main (main) where

import Data.Version (showVersion)
import System.Environment (getArgs)
import System.IO (hPutStr, hSetEncoding, stderr, stdout, utf8)

import Curly.Cli.Build
import Curly.Cli.Check
import Curly.Cli.Common
import Curly.Cli.Diag
import Curly.Cli.Fmt
import Curly.Cli.Migrate
import Curly.Cli.PgmF
import Paths_curly (version)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  case args of
    ("build" : rest) -> buildCommand rest
    ("check" : rest) -> checkCommand rest
    ("diag" : rest) -> diagCommand rest
    ("fmt" : rest) -> fmtCommand rest
    ("migrate" : rest) -> migrateCommand rest
    ["--version"] -> putStrLn ("curly " ++ showVersion version)
    (flag : _) | flag `elem` ["--help", "-h"] -> putStr usage
    -- GHC: curly <original file> <input file> <output file> [-optF arguments]
    (original : input : output : rest) -> pgmfCommand original input output rest
    _ -> hPutStr stderr usage >> die' "no command given"

usage :: String
usage = unlines
  [ "usage: curly build [OPTIONS] [SOURCE-DIR...]   translate .curly files to Haskell (see curly build --help)"
  , "       curly check [OPTIONS] FILE...           parse and lint files, print diagnostics"
  , "                                               (see curly check --help)"
  , "       curly diag [OPTIONS] -- COMMAND...      run a build command and add hints to GHC's"
  , "                                               diagnostics (see curly diag --help)"
  , "       curly fmt [OPTIONS] FILE|DIR...         format source files (see curly fmt --help)"
  , "       curly migrate --to=pgmf|gen [DIR...]    convert a package between the generated-directory"
  , "                                               and the preprocessor layout (see curly migrate --help)"
  , "       curly ORIGINAL INPUT OUTPUT             preprocessor protocol, for"
  , "                                               {-# OPTIONS_GHC -F -pgmF curly #-}"
  , "       curly --version"
  , "       curly --help"
  ]
