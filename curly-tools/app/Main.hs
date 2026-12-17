-- |
-- Module      : Main
-- Description : curly-tools: to-hs
--
-- > curly-tools to-hs [--pretty] FILE.curly     curly to Haskell on stdout
module Main (main) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import Data.List (stripPrefix)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import qualified Data.Text.IO as TIO
import System.Environment (getArgs)
import System.Exit (exitFailure, exitWith, ExitCode (..))
import System.IO (hPutStr, hPutStrLn, hSetEncoding, stderr, stdout, utf8)
import System.Process (readProcessWithExitCode)

import Curly.Config
import Curly.Emit
import Curly.ToHs

usage :: String
usage = unlines
  [ "usage: curly-tools to-hs [OPTIONS] FILE.curly     translate curly to Haskell, to stdout"
  , "       curly-tools --help"
  , ""
  , "to-hs writes what `curly build` writes, for GHC to read."
  , "  --pretty          for readers instead: no position pragmas, and layout in place"
  , "                    of braces and semicolons where GHC's parser confirms that the"
  , "                    program stays the same (otherwise the braces stay, with a note)"
  , "  --ormolu[=PROG]   like --pretty, then through the formatter ormolu (or PROG),"
  , "                    which must be installed; it reads standard input"
  ]

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  case args of
    _ | any (`elem` ["--help", "-h"]) args -> putStr usage
    ("to-hs" : rest) -> go False Nothing [] rest
    _ -> usageError
  where
    -- 2, as `curly` has it; 1 is for a file that cannot be translated
    usageError = hPutStr stderr usage >> exitWith (ExitFailure 2)
    go pretty formatter files args = case args of
      ("--pretty" : r) -> go True formatter files r
      ("--ormolu" : r) -> go True (Just "ormolu") files r
      (o : r) | Just prog <- stripPrefix "--ormolu=" o, not (null prog) -> go True (Just prog) files r
      (o@('-' : _) : _) -> hPutStrLn stderr ("curly-tools: unknown option " ++ o) >> usageError
      (f : r) -> go pretty formatter (f : files) r
      [] -> case files of
        [file] -> do
          config <- configFor file >>= either (\msg -> hPutStrLn stderr msg >> exitFailure) pure
          src <- TE.decodeUtf8With TE.lenientDecode <$> BS.readFile file
          let opts = (defaultEmitOptions (T.pack file)) { eoOverloadedStrings = cfgOverloadedStrings config }
          if pretty then runPretty formatter file opts src else either failWith TIO.putStr (toHs opts src)
        _ -> usageError
    failWith diags = mapM_ (TIO.hPutStr stderr . snd) diags >> exitFailure
    runPretty formatter file opts src = case toHsPretty opts src of
      Left diags -> failWith diags
      Right p -> do
        case prForm p of
          PrettyLayout -> pure ()
          PrettyBraces why -> hPutStrLn stderr (file ++ ": note: the braces and semicolons are kept: " ++ T.unpack why)
        case formatter of
          Nothing -> TIO.putStr (prText p)
          Just prog -> do
            r <- try (readProcessWithExitCode prog [] (T.unpack (prText p))) :: IO (Either IOException (ExitCode, String, String))
            case r of
              Left err -> hPutStrLn stderr ("curly-tools: cannot run " ++ prog ++ ": " ++ show err) >> exitFailure
              Right (ExitSuccess, out, err) -> hPutStr stderr err >> putStr out
              Right (code, _, err) -> do
                hPutStr stderr err
                hPutStrLn stderr ("curly-tools: " ++ prog ++ " failed (" ++ show code ++ ")")
                exitFailure
