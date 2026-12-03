-- |
-- Module      : Main
-- Description : curly-tools: from-hs, to-hs and corpus
--
-- > curly-tools from-hs [OPTIONS] FILE.hs...    Haskell to curly
-- > curly-tools to-hs [--pretty] FILE.curly     curly to Haskell on stdout
-- > curly-tools corpus [--details] PATH...      from-hs and its round trip over many files, counted
module Main (main) where

import Control.Exception (IOException, SomeException, evaluate, try)
import Control.Monad (forM, unless, when)
import qualified Data.ByteString as BS
import Data.List (stripPrefix)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import qualified Data.Text.IO as TIO
import System.Environment (getArgs)
import System.Exit (exitFailure, exitWith, ExitCode (..))
import System.FilePath (replaceExtension)
import System.IO (hPutStr, hPutStrLn, hSetEncoding, stderr, stdout, utf8)
import System.Process (readProcessWithExitCode)

import Curly.FromHs
import Curly.FromHs.Corpus
import Curly.FromHs.Fixity (parseFixityFile)

usage :: String
usage = unlines
  [ "usage: curly-tools from-hs [OPTIONS] FILE.hs...   translate Haskell to curly"
  , "       curly-tools to-hs [OPTIONS] FILE.curly     translate curly to Haskell, to stdout"
  , "       curly-tools corpus [--details] PATH...     try from-hs on many files and count"
  , "       curly-tools --help"
  , ""
  , "from-hs writes FILE.curly next to each FILE.hs."
  , "  --stdout          write the curly text to stdout instead (one file)"
  , "  -o FILE           write to FILE (one file)"
  , "  -X EXT            an extension in force besides the file's own pragmas (repeatable)"
  , "  --language LANG   Haskell98, Haskell2010 or GHC2021 (default: GHC2021, like ghc)"
  , "  --no-cabal        do not read default-extensions from the nearest .cabal file"
  , "  --fixities FILE   fixity declarations (`infixl 6 +.`) that take precedence over the built-in table"
  , "  --verify          round trip: translate the result back and compare the syntax trees"
  , ""
  , "to-hs writes what `curly build` writes, for GHC to read."
  , "  --pretty          for readers instead: no position pragmas, and layout in place"
  , "                    of braces and semicolons where GHC's parser confirms that the"
  , "                    program stays the same (otherwise the braces stay, with a note)"
  , "  --ormolu[=PROG]   like --pretty, then through the formatter ormolu (or PROG),"
  , "                    which must be installed; it reads standard input"
  , "  -X EXT            an extension that is on without being named in the file (repeatable)"
  , ""
  , "A declaration from-hs cannot translate is kept as a raw block [hs| ... |]."
  , "A module with CPP is converted around its directives; --verify then runs"
  , "`ghc -E` on both sides.  A module is left alone (exit code 2) when a directive"
  , "stands in the module header or in an import, or when a negation's scope"
  , "depends on an operator of unknown fixity (give it with --fixities)."
  , ""
  , "corpus writes nothing.  It runs from-hs with --verify on every .hs file below"
  , "the paths (files or directories; the settings of the nearest .cabal file"
  , "apply) and prints how many were converted, accepted by curly and equivalent"
  , "after the round trip, and the reasons for the rest."
  , "  --details         also print each file that did not pass, with the reason"
  ]

data Cfg = Cfg
  { cStdout :: Bool, cOut :: Maybe FilePath, cExts :: [String], cLang :: Maybe String
  , cCabal :: Bool, cFix :: Maybe FilePath, cVerify :: Bool, cFiles :: [FilePath] }

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  case args of
    _ | any (`elem` ["--help", "-h"]) args -> putStr usage
    ("from-hs" : rest) -> parseArgs rest (Cfg False Nothing [] Nothing True Nothing False []) >>= fromHsCommand
    ("to-hs" : rest) -> toHsCommand rest
    ("corpus" : rest) -> corpusCommand rest
    _ -> hPutStr stderr usage >> exitFailure

-- | @curly-tools to-hs [--pretty] [--ormolu[=PROG]] [-X EXT] FILE.curly@.
toHsCommand :: [String] -> IO ()
toHsCommand = go False Nothing [] []
  where
    go pretty formatter exts files args = case args of
      ("--pretty" : r) -> go True formatter exts files r
      ("--ormolu" : r) -> go True (Just "ormolu") exts files r
      (o : r) | Just prog <- stripPrefix "--ormolu=" o, not (null prog) -> go True (Just prog) exts files r
      ("-X" : e : r) -> go pretty formatter (e : exts) files r
      (('-' : 'X' : e) : r) | not (null e) -> go pretty formatter (e : exts) files r
      (o@('-' : _) : _) -> hPutStrLn stderr ("curly-tools: unknown option " ++ o) >> hPutStr stderr usage >> exitFailure
      (f : r) -> go pretty formatter exts (f : files) r
      [] -> case files of
        [file] -> run pretty formatter (map T.pack (reverse exts)) file
        _ -> hPutStr stderr usage >> exitFailure
    failWith diags = mapM_ (TIO.hPutStr stderr . snd) diags >> exitFailure
    run False _ exts file = do
      src <- readUtf8 file
      either failWith TIO.putStr (toHsWith exts file src)
    run True formatter exts file = do
      src <- readUtf8 file
      case toHsPretty exts file src of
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

-- | @curly-tools corpus [--details] PATH...@: from-hs and the round trip
-- over every .hs file under the paths; prints the counts.
corpusCommand :: [String] -> IO ()
corpusCommand args = do
  let details = "--details" `elem` args
      paths = filter (/= "--details") args
  case [o | o@('-' : _) <- paths] of
    (o : _) -> hPutStrLn stderr ("curly-tools: unknown option " ++ o) >> hPutStr stderr usage >> exitFailure
    [] -> when (null paths) (hPutStr stderr usage >> exitFailure)
  files <- concat <$> mapM haskellFiles paths
  reports <- forM files $ \f -> do
    r <- runFile optionsForFile f
    when (details && not (isPass (frOutcome r))) $ do
      hPutStrLn stderr ("== " ++ f ++ ": " ++ T.unpack (outcomeCategory (frOutcome r)))
      case frOutcome r of
        NotConverted s -> hPutStrLn stderr (T.unpack (describeSkip s))
        CurlyRejects ds -> mapM_ (TIO.hPutStr stderr . snd) (take 2 ds)
        GhcRejects m -> hPutStrLn stderr m
        Differs d -> hPutStrLn stderr d
        Crashed m -> hPutStrLn stderr m
        Unverified m -> hPutStrLn stderr m
        Pass -> pure ()
    pure r
  putStr (renderSummary "corpus" (summarize reports))

optionsForFile :: FilePath -> IO Options
optionsForFile file = do
  (lang, exts) <- cabalSettings file
  dirs <- cabalIncludeDirs file
  pure defaultOptions { optParse = defaultParseOptions { poLanguage = lang, poExtensions = exts }, optIncludeDirs = dirs }

parseArgs :: [String] -> Cfg -> IO Cfg
parseArgs args c = case args of
  [] -> pure c { cFiles = reverse (cFiles c), cExts = reverse (cExts c) }
  ("--stdout" : r) -> parseArgs r c { cStdout = True }
  ("-o" : f : r) -> parseArgs r c { cOut = Just f }
  ("-X" : e : r) -> parseArgs r c { cExts = e : cExts c }
  ("--language" : l : r) -> parseArgs r c { cLang = Just l }
  ("--no-cabal" : r) -> parseArgs r c { cCabal = False }
  ("--fixities" : f : r) -> parseArgs r c { cFix = Just f }
  ("--verify" : r) -> parseArgs r c { cVerify = True }
  (('-' : 'X' : e) : r) | not (null e) -> parseArgs r c { cExts = e : cExts c }
  (o@('-' : _) : _) -> hPutStrLn stderr ("curly-tools: unknown option " ++ o) >> hPutStr stderr usage >> exitFailure
  (f : r) -> parseArgs r c { cFiles = f : cFiles c }

readUtf8 :: FilePath -> IO T.Text
readUtf8 f = TE.decodeUtf8With TE.lenientDecode <$> BS.readFile f

fromHsCommand :: Cfg -> IO ()
fromHsCommand c = do
  when (null (cFiles c)) (hPutStr stderr usage >> exitFailure)
  when ((cStdout c || cOut c /= Nothing) && length (cFiles c) /= 1) $
    hPutStrLn stderr "curly-tools: --stdout and -o take exactly one input file" >> exitFailure
  fixities <- case cFix c of
    Nothing -> pure M.empty
    Just f -> do
      t <- readUtf8 f
      case parseFixityFile t of
        Right db -> pure db
        Left err -> hPutStrLn stderr ("curly-tools: " ++ f ++ ": " ++ err) >> exitFailure
  lang <- case cLang c of
    Nothing -> pure Nothing
    Just "Haskell98" -> pure (Just Haskell98)
    Just "Haskell2010" -> pure (Just Haskell2010)
    Just "GHC2021" -> pure (Just GHC2021)
    Just l -> hPutStrLn stderr ("curly-tools: unknown language " ++ l) >> exitFailure
  oks <- forM (cFiles c) $ \file -> do
    (cabalLang, cabalExts) <- if cCabal c then cabalSettings file else pure (Nothing, [])
    dirs <- if cCabal c then cabalIncludeDirs file else pure []
    src <- readUtf8 file
    includes <- resolveIncludes dirs file src
    let opts = defaultOptions
          { optParse = defaultParseOptions
              { poLanguage = maybe cabalLang Just lang, poExtensions = cabalExts ++ cExts c }
          , optConvert = defaultConvertOptions { coFixities = fixities }
          , optIncludes = includes, optIncludeDirs = dirs }
    -- GHC throws when the file header names an extension it does not have
    converted <- try (evaluate (fromHs opts file src))
    case converted of
      Left e -> do
        hPutStrLn stderr (file ++ ": not converted: GHC does not read the file header: "
                          ++ unwords (words (show (e :: SomeException))))
        pure False
      Right (Left skip) -> do
        hPutStrLn stderr (file ++ ": not converted: " ++ T.unpack (describeSkip skip))
        pure False
      Right (Right r) -> do
        let cv = rsConverted r
            out = cvText cv
        if cStdout c then TIO.putStr out
          else TIO.writeFile (maybe (replaceExtension file "curly") id (cOut c)) out
        unless (null (cvRaw cv)) $
          hPutStrLn stderr (file ++ ": " ++ show (length (cvRaw cv)) ++ " of " ++ show (cvDecls cv)
                            ++ " declarations kept as raw Haskell: "
                            ++ T.unpack (T.intercalate "; " [T.pack (show l) <> ": " <> w | (l, w) <- cvRaw cv]))
        if not (cVerify c) then pure True else roundTripIO opts file r >>= \rt -> case rt of
          RoundTripOk -> pure True
          NotPreprocessed msg -> hPutStrLn stderr (file ++ ": the round trip was not checked: " ++ msg) >> pure False
          CurlyRejected ds -> do
            hPutStrLn stderr (file ++ ": curly does not accept the result:")
            mapM_ (TIO.hPutStr stderr . snd) ds
            pure False
          GeneratedRejected msg -> hPutStrLn stderr (file ++ ": GHC does not parse the round trip: " ++ msg) >> pure False
          AstDiffers d -> hPutStrLn stderr (file ++ ": the round trip differs:\n" ++ d) >> pure False
  unless (and oks) (exitWith (ExitFailure 2))
