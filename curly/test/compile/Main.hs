-- |
-- The test-suite that runs GHC.  It is separate from the fast suite because every case starts a compiler.
--
-- * __programs__: the test programs and the example program are
--   translated, compiled with @-Wall -Werror@ and run; the output must be
--   the recorded one, and for the example program it must equal, byte for
--   byte, the output of a translation written by hand
--   (@program-reference.hs@).
-- * __parses__: GHC's parser accepts every golden output.
-- * __positions__: every identifier, literal, operator and reserved symbol
--   of the source is reported by GHC's lexer at its @.curly@ line and
--   column ('symbolExemptions' lists the symbols that are not copied).
-- * __diagnostics__: a type error planted in a @.curly@ file is reported by
--   GHC at the line and column of the offending curly token.
-- * __examples__: the example packages build and run with cabal.
--
-- The inputs are the example files and golden files of the fast suite
-- (@curly-core\/test\/data@, @curly-core\/test\/golden\/emit@).
--
-- Environment:
--
-- [@CURLY_TEST_GHC@]          the compiler (default @ghc-9.6.6@)
-- [@CURLY_TEST_OTHER_GHCS@]   more compilers to build and run the programs with,
--                             separated by blanks (e.g. @"ghc-9.4.8 ghc-9.12.4"@)
-- [@CURLY_TEST_HOOKS@]        a cabal and a compiler for the @build-type: Hooks@
--                             example (e.g. @"cabal-3.14.2.0 ghc-9.12.4"@).  Not set:
--                             the example is not built.  It needs cabal-install
--                             3.14, a compiler with the Cabal library 3.14, and
--                             the package Cabal-hooks where cabal finds it
--                             without the network.
module Main (main) where

import Control.Monad (forM, forM_, unless, when)
import Data.Array (elems)
import qualified Data.ByteString as BS
import Data.List (isInfixOf, sort)
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath
import System.Process
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Cst
import Curly.Emit
import Curly.Format
import ExampleStubs
import Curly.Parser
import Curly.Position
import Curly.Token
import GhcSyntax
import Negative
import Timed

goldenDir, examplesDir :: FilePath
goldenDir = ".." </> "curly-core" </> "test" </> "golden" </> "emit"
examplesDir = ".." </> "curly-core" </> "test" </> "data" </> "examples"

-- Scratch space: inside dist-newstyle, removed at the start of every run.
workDir :: FilePath
workDir = ".." </> "dist-newstyle" </> "curly-compile-tests"

readText :: FilePath -> IO Text
readText f = TE.decodeUtf8 <$> BS.readFile f

writeText :: FilePath -> Text -> IO ()
writeText f t = createDirectoryIfMissing True (takeDirectory f) >> BS.writeFile f (TE.encodeUtf8 t)

emit :: FilePath -> Text -> Either String Text
emit path src = case emitSource (defaultEmitOptions (T.pack path)) src of
  (_, Just r) -> Right (erText r)
  (diags, Nothing) -> Left (unlines (map show diags))

-- | Run a program in a directory; exit code, stdout, stderr.  Every child
-- has a wall-clock limit ('runTimed'): a compiler or a test program that
-- hangs fails its test.
run :: FilePath -> FilePath -> [String] -> IO (ExitCode, String, String)
run dir exe args = runTimed (limitFor exe) (proc exe args) { cwd = Just dir } ""

-- | Seconds a child may take: a compiler, cabal, or a generated program.
limitFor :: FilePath -> Int
limitFor exe
  | exe == "cabal" = cabalLimit
  | takeFileName exe == "main" = 60
  | otherwise = 300

cabalLimit :: Int
cabalLimit = 900

-- | Translate @src@ as @Main.curly@ in a fresh directory and compile it.
compile :: String -> FilePath -> Text -> [String] -> IO (FilePath, ExitCode, String)
compile ghc name src flags = do
  let dir = workDir </> name
  createDirectoryIfMissing True dir
  writeText (dir </> "Main.curly") src
  -- the Haskell modules some of the programs import (quasi-quoters, Template Haskell functions)
  helpers <- filter ((`elem` [".hs", ".hs-boot"]) . takeExtension) <$> listDirectory helperDir
  forM_ helpers $ \h -> copyFile (helperDir </> h) (dir </> h)
  case emit "Main.curly" src of
    Left err -> assertFailure ("emission failed:\n" ++ err)
    Right hs -> do
      writeText (dir </> "Main.hs") hs
      (code, out, err) <- run dir ghc (["-v0", "-outputdir", "build", "Main.hs"] ++ flags)
      pure (dir, code, out ++ err)

-- | Flags a program cannot set for itself.  GHC warns that the @SOURCE@
-- pragma of an import is unnecessary when the modules form no cycle, and
-- takes the flag for that warning from the command line only.
programFlags :: FilePath -> [String]
programFlags name
  | "SourceImport" `isInfixOf` name = ["-Wno-unused-imports"]
  | otherwise = []

compileAndRun :: String -> FilePath -> Text -> IO String
compileAndRun ghc name src = do
  (dir, code, msgs) <- compile ghc name src (["-Wall", "-Werror", "-rtsopts", "-o", "main"] ++ programFlags name)
  when (code /= ExitSuccess || not (null msgs)) $ assertFailure ("GHC:\n" ++ msgs)
  -- a heap limit and a time limit: a test program that does not terminate must fail, not fill the memory
  (rc, out, err) <- run dir ("." </> "main") ["+RTS", "-M512m", "-RTS"]
  when (rc /= ExitSuccess) $ assertFailure ("the program failed:\n" ++ err)
  pure out

-- ---------------------------------------------------------------------------
-- Positions

data Fidelity = Fidelity
  { fTotal :: !Int, fMissed :: [String]             -- identifiers and literals
  , fSymTotal :: !Int, fSymMissed :: [String]       -- operators and reserved symbols
  , fSymExempt :: !Int }

-- | Compare the identifiers and literals of a source with what GHC's lexer
-- reports for the translation.
fidelity :: FilePath -> Text -> Either String Fidelity
fidelity name src = do
  hs <- emit name src
  toks <- ghcTokens name (withoutDirectives hs)
  let at = M.fromListWith (++) [((gtLine t, gtCol t), [t]) | t <- toks]
      here pos = M.findWithDefault [] pos at
      parsed = parseModule src
      all' = elems (parseTokenArray parsed)
      -- `INLINE` after `{-# SPECIALIZE` is part of the pragma's opening to GHC
      modifier before t = tokKind before == TkPragmaOpen && T.toUpper (tokText t) `elem` ["INLINE", "NOINLINE"]
      wanted = [t | (before, t) <- zip (take 1 all' ++ all') all', relevant (tokKind t), not (modifier before t)]
      relevant k = isIdentKind k || isLiteralKind k || k == TkBacktick
      found t =
        let p = spanStart (tokSpan t)
            (l, c) = (posLine p, posCol p)
            text = T.unpack (if tokKind t == TkBacktick then backtickBody t else tokText t)
            same g = (gtKind g `elem` ["id", "lit", "sym"] && gtText g == text)
                     || (gtKind g == "lit" && isLiteralKind (tokKind t) && dropHashes (gtText g) == dropHashes text)
                     -- words GHC lexes as keywords in some positions: `as`, `qualified`, `forall`, ...
                     || (gtKind g == "other" && gtText g == "IT" ++ text)
                     -- the calling convention of a foreign declaration: ITccallconv, ITjavascriptcallconv
                     || (gtKind g == "other" && gtText g `elem` ["IT" ++ text ++ "conv", "IT" ++ text ++ "callconv"])
            -- under LexicalNegation `-1` is one literal that starts at the minus
            negative g = gtKind g == "lit" && gtText g == '-' : text
        in any same (here (l, c))
           || (tokKind t == TkBacktick && any same (here (l, c + 1)))
           || (isLiteralKind (tokKind t) && any negative (here (l, c - 1)))
      dropHashes = reverse . dropWhile (== '#') . reverse
      describe t = let p = spanStart (tokSpan t)
                   in name ++ ":" ++ show (posLine p) ++ ":" ++ show (posCol p) ++ " " ++ T.unpack (tokText t)
      -- operators and reserved symbols
      exempt = symbolExemptions (parseTree parsed)
      symbols = [t | t <- all', isSymbolToken t]
      checked = [t | t <- symbols, not (IS.member (tokIndex t) exempt)]
      foundSym t =
        let p = spanStart (tokSpan t)
            (l, c) = (posLine p, posCol p)
            text = T.unpack (tokText t)
            same g = (gtKind g == "sym" && gtText g == symbolSpelling t)
                     || (gtKind g == "other" && gtText g `elem` reservedTokens t)
            -- under LexicalNegation `-1` is one literal that starts at the minus
            negative g = text == "-" && gtKind g == "lit" && take 1 (gtText g) == "-"
        in any (\g -> same g || negative g) (here (l, c))
  pure Fidelity
    { fTotal = length wanted, fMissed = [describe t | t <- wanted, not (found t)]
    , fSymTotal = length checked, fSymMissed = [describe t | t <- checked, not (foundSym t)]
    , fSymExempt = length symbols - length checked }

-- The tokens of the second check: operators and reserved symbols.
isSymbolToken :: Token -> Bool
isSymbolToken t = tokKind t `elem` [TkVarSym, TkConSym, TkQVarSym, TkQConSym, TkReservedOp]

-- What GHC's lexer calls an operator of the source.
symbolSpelling :: Token -> String
symbolSpelling t = case T.unpack (tokText t) of
  "::" -> ":"
  s -> s

-- The names of GHC's reserved tokens that a curly symbol may come out as.
-- `:` and `::` are swapped; the `=>` of a lambda is written `->`.
reservedTokens :: Token -> [String]
reservedTokens t = case T.unpack (tokText t) of
  "=" -> ["ITequal"]
  ":" -> ["ITdcolon"]
  "::" -> ["ITcolon"]
  "|" -> ["ITvbar"]
  "<-" -> ["ITlarrow"]
  "->" -> ["ITrarrow"]
  "=>" -> ["ITdarrow", "ITrarrow"]
  "@" -> ["ITat", "ITtypeApp"]
  ".." -> ["ITdotdot"]
  "." -> ["ITdot", "ITproj"]
  "-" -> ["ITminus", "ITprefixminus"]
  "!" -> ["ITbang"]
  "~" -> ["ITtilde"]
  "*" -> ["ITstar"]
  "%" -> ["ITpercent"]
  _ -> []

-- | The symbols of the source that the second check leaves out, by token
-- index: those the translation does not copy.
--
-- * The @:@ of an inline annotation in a function head, @fn f(x: A): R@.
--   The head becomes a signature and a clause, @f :: A -> R; f x@: the
--   types are copied to the signature, the colons between them are not
--   (the signature has one @::@ and arrows of its own).
-- * The @=>@ of a lambda without parameters, @() => e@, which is @e@.
symbolExemptions :: Node -> IS.IntSet
symbolExemptions root = IS.fromList (map tokIndex (go root))
  where
    go n = here n ++ concatMap go (childNodes n)
    here n = case nodeKind n of
      KDFn -> concatMap colons (annotations n)
      KELambda | (ps : _) <- childNodes n, nodeKind ps == KParamList, null (childNodes ps) ->
        [t | t <- childTokens n, tokIsSym "=>" t]
      _ -> []
    annotations fn =
      [a | a <- childNodes fn, nodeKind a == KTypeAnn]
      ++ [a | pl <- childNodes fn, nodeKind pl == KParamList, p <- childNodes pl, nodeKind p == KParam
            , a <- childNodes p, nodeKind a == KTypeAnn]
    colons a = [t | t <- childTokens a, tokIsSym ":" t]

-- ---------------------------------------------------------------------------

-- The cells of the golden report: (title, curly source).
cellSources :: Text -> [(String, Text)]
cellSources report =
  [ (T.unpack (T.takeWhile (/= '\n') chunk), T.drop 1 (T.dropWhile (/= '\n') src))
  | chunk <- drop 1 (T.splitOn "==== " report)
  , let (src, rest) = T.breakOn "---- haskell\n" chunk
  , not (T.null rest) ]

main :: IO ()
main = do
  ghc <- fromMaybe "ghc-9.6.6" <$> lookupEnv "CURLY_TEST_GHC"
  others <- maybe [] words <$> lookupEnv "CURLY_TEST_OTHER_GHCS"
  hooks <- maybe [] words <$> lookupEnv "CURLY_TEST_HOOKS"
  exists <- doesDirectoryExist workDir
  when exists (removeDirectoryRecursive workDir)
  createDirectoryIfMissing True workDir

  -- the examples the emitter translates: those with a golden output
  names <- sort <$> listDirectory goldenDir
  docs <- forM [n -<.> "curly" | n <- names, takeExtension n == ".hs", n /= "program-reference.hs"] $ \n ->
    (,) n <$> readText (examplesDir </> n)
  extraNames <- sort . filter ((== ".curly") . takeExtension) <$> listDirectory (goldenDir </> "extra")
  extras <- forM extraNames $ \n -> do
    src <- readText (goldenDir </> "extra" </> n)
    out <- readText (goldenDir </> "extra" </> n -<.> "out")
    pure (dropExtension n, src, out)
  cells <- cellSources <$> readText (goldenDir </> "cells.txt")
  nine <- readText (examplesDir </> "program.curly")
  reference <- readText (goldenDir </> "program-reference.hs")
  nineOut <- readText (goldenDir </> "program.out")
  let programs = ("Example", nine, nineOut) : extras
      corpus = docs ++ [(n ++ ".curly", s) | (n, s, _) <- extras]

  defaultMain $ testGroup "curly with GHC"
    [ testGroup ("programs: " ++ ghc ++ " -Wall -Werror, run, compare the output")
        [ testCase name $ do
            out <- compileAndRun ghc ("program-" ++ name) src
            T.pack out @?= expected
        | (name, src, expected) <- programs ]
    , testGroup ("examples: completed to programs, " ++ ghc ++ " -Wall -Werror")
        [ testCase (stubBlock stub) $ do
            block <- maybe (assertFailure "no such example file") pure (lookup (stubBlock stub) docs)
            let src = T.unlines (stubBefore stub) <> block <> "\n" <> T.unlines (stubAfter stub)
            (_, code, msgs) <- compile ghc ("example-" ++ dropExtension (stubBlock stub)) src
                                 (["-Wall", "-Werror", "-fno-code"] ++ stubFlags stub)
            when (code /= ExitSuccess || not (null msgs)) $ assertFailure ("GHC:\n" ++ msgs)
        | stub <- stubs ]
    , testCase "examples: every one is compiled or listed with a reason" $
        sort (map stubBlock stubs ++ map fst unstubbed) @?= sort (map fst docs)
    , testCase "example program: the output equals the output of the reference translation" $ do
        let dir = workDir </> "reference"
        writeText (dir </> "Main.hs") reference
        (code, out, err) <- run dir ghc ["-v0", "-outputdir", "build", "-rtsopts", "Main.hs", "-o", "main"]
        when (code /= ExitSuccess) $ assertFailure ("GHC on the reference translation:\n" ++ out ++ err)
        (_, expected, _) <- run dir ("." </> "main") ["+RTS", "-M512m", "-RTS"]
        (_, actual, _) <- run (workDir </> "program-Example") ("." </> "main") ["+RTS", "-M512m", "-RTS"]
        assertBool "the reference program printed nothing" (not (null expected))
        actual @?= expected
    , testGroup ("formatted programs (curly fmt, 40 columns): " ++ ghc ++ " -Wall -Werror, run, the same output")
        [ testCase name $ case formatSource defaultFormatOptions { fmtWidth = 40 } src of
            Left err -> assertFailure (T.unpack (renderFormatError (name ++ ".curly") src err))
            Right formatted -> do
              assertBool "the formatter changed nothing: the test would say nothing" (formatted /= src)
              out <- compileAndRun ghc ("formatted-" ++ name) formatted
              T.pack out @?= expected
        | (name, src, expected) <- programs, name `elem` formattedPrograms ]
    , testCase "formatted programs: the listed ones exist" $
        [n | n <- formattedPrograms, n `notElem` [name | (name, _, _) <- programs]] @?= []
    , testGroup "other compilers (CURLY_TEST_OTHER_GHCS)"
        [ testCase (other ++ ": " ++ name) $ do
            out <- compileAndRun other ("program-" ++ name ++ "-" ++ other) src
            T.pack out @?= expected
        | other <- others, (name, src, expected) <- programs ]
    , testGroup "GHC's parser accepts the emitted files"
        [ testCase name $ case emit (fileOf name) src of
            Left err -> assertFailure err
            Right hs -> maybe (pure ()) assertFailure (ghcParses (fileOf name) (withoutDirectives hs))
        | (name, src) <- corpus ++ cells, name `notElem` map fst parseExceptions ]
    , testCase "GHC's parser: every listed exception still fails" $
        [ name | (name, src) <- corpus ++ cells, name `elem` map fst parseExceptions
        , Right hs <- [emit (fileOf name) src], Nothing <- [ghcParses (fileOf name) (withoutDirectives hs)] ] @?= []
    , testCaseInfo "positions: every identifier, literal, operator and reserved symbol at its curly line and column" $ do
        results <- forM (corpus ++ cells) $ \(name, src) -> case fidelity (fileOf name) src of
          Left err | name `elem` map fst parseExceptions -> pure (Fidelity 0 [] 0 [] 0)
                   | otherwise -> assertFailure (name ++ ": " ++ err)
          Right f -> pure f
        let total = sum (map fTotal results)
            missed = concatMap fMissed results
            symTotal = sum (map fSymTotal results)
            symMissed = concatMap fSymMissed results
        unless (null missed) $ assertFailure (unlines (take 40 missed))
        unless (null symMissed) $ assertFailure (unlines ("operators and reserved symbols:" : take 400 symMissed))
        pure (show (total - length missed) ++ " of " ++ show total ++ " identifiers and literals and "
              ++ show (symTotal - length symMissed) ++ " of " ++ show symTotal ++ " operators and reserved symbols in "
              ++ show (length results) ++ " files at their source position ("
              ++ show (sum (map fSymExempt results)) ++ " symbols exempt: not copied by the translation)")
    , testGroup ("diagnostics: " ++ ghc ++ " reports a planted error at the curly token")
        [ testCase (negName c ++ ": " ++ negWhat c) $ do
            base <- maybe (assertFailure ("no program " ++ negProgram c)) pure
                      (lookup (negProgram c) [(n, s) | (n, s, _) <- programs])
            (mutated, expected) <- either assertFailure pure (plant c base)
            (_, code, msgs) <- compile ghc ("negative-" ++ negName c) mutated ["-fno-code"]
            assertBool "GHC accepted the program" (code /= ExitSuccess)
            case firstErrorPosition "Main.curly" msgs of
              Nothing -> assertFailure ("no position in:\n" ++ msgs)
              Just pos -> assertEqual msgs expected pos
        | c <- negativeCases ]
    , testGroup "examples"
        [ testCase "generated directory: curly build, cabal build, run" (exampleGenDir ghc)
        , testCase "preprocessor: cabal build with -pgmF curly, run" (examplePgmF ghc)
        , testCase "custom Setup.hs: cabal build translates the modules, run" $
            exampleSetup "cabal" ghc "cabal-custom" "shapes-custom"
        ]
    , testGroup "examples (CURLY_TEST_HOOKS)" $ case hooks of
        [] -> []
        [cabal, hooksGhc] ->
          [ testCase ("pre-build rules: " ++ cabal ++ " build with " ++ hooksGhc ++ " translates the modules, run") $
              exampleSetup cabal hooksGhc "cabal-hooks" "shapes-hooks" ]
        _ -> [testCase "CURLY_TEST_HOOKS" (assertFailure "CURLY_TEST_HOOKS wants two words: a cabal and a compiler")]
    ]

-- GHC's lexer on its own does not run the preprocessor.  For a file that
-- uses CPP the directive lines are blanked out, which leaves the items of
-- all branches: more than the compiler sees, but each at its position.
-- The `#line` directives stay; the lexer reads them itself.
-- | The programs that are also built from their formatted text.
formattedPrograms :: [String]
formattedPrograms =
  [ "Example", "Classes", "Control", "Expressions", "Layout", "Operators", "Records", "Signatures", "Statements"
  , "TemplateHaskell" ]

withoutDirectives :: Text -> Text
withoutDirectives hs
  | "{-# LANGUAGE CPP #-}" `T.isInfixOf` hs = T.unlines (map blank (T.lines hs))
  | otherwise = hs
  where
    blank l | "#" `T.isPrefixOf` l, not ("#line" `T.isPrefixOf` l) = ""
            | otherwise = l

helperDir :: FilePath
helperDir = goldenDir </> "extra" </> "helpers"

-- The file name for the LINE pragma: cells are named by their code.
fileOf :: String -> FilePath
fileOf name = if takeExtension name == ".curly" then name else "cell.curly"

-- Emitted files GHC's parser cannot accept, with the reason.
parseExceptions :: [(String, String)]
parseExceptions =
  [ ("raw-blocks.curly", "the raw block uses arrow notation, and the fragment does not turn Arrows on")
  , ("other-declarations.curly", "the capi calling convention needs CApiFFI, which the fragment does not turn on")
  , ("patterns: @a", "a type abstraction is not a pattern of its own")
  , ("types: a %1 -> b", "needs LinearTypes, which the fragment does not turn on")
  , ("types: a %m -> b", "needs LinearTypes, which the fragment does not turn on")
  ]

-- ---------------------------------------------------------------------------
-- Examples

copyTree :: FilePath -> FilePath -> IO ()
copyTree from to = do
  createDirectoryIfMissing True to
  names <- listDirectory from
  forM_ names $ \n -> do
    isDir <- doesDirectoryExist (from </> n)
    if isDir
      then unless (n `elem` ["dist-newstyle", "gen"]) (copyTree (from </> n) (to </> n))
      else copyFile (from </> n) (to </> n)

cabalRun :: String -> FilePath -> String -> IO String
cabalRun = cabalRunWith "cabal"

cabalRunWith :: String -> String -> FilePath -> String -> IO String
cabalRunWith cabal ghc dir target = do
  environment <- getEnvironment
  let p = (proc cabal ["run", "-v0", "-w", ghc, "--offline", target]) { cwd = Just dir, env = Just environment }
  (code, out, err) <- runTimed cabalLimit p ""
  when (code /= ExitSuccess) $ assertFailure ("cabal run " ++ target ++ ":\n" ++ out ++ err)
  pure out

exampleGenDir :: String -> Assertion
exampleGenDir ghc = do
  let dir = workDir </> "example-gen-dir"
  copyTree (".." </> "examples" </> "gen-dir") dir
  (code, out, err) <- run dir "curly" ["build", "--check-output"]
  when (code /= ExitSuccess) $ assertFailure ("curly build:\n" ++ out ++ err)
  (checked, _, checkErr) <- run dir "curly" ["build", "--check"]
  when (checked /= ExitSuccess) $ assertFailure ("curly build --check after a build:\n" ++ checkErr)
  expected <- readFile (dir </> "expected-output.txt")
  actual <- cabalRun ghc dir "wordfreq"
  actual @?= expected

examplePgmF :: String -> Assertion
examplePgmF ghc = do
  let dir = workDir </> "example-pgmf"
  copyTree (".." </> "examples" </> "pgmf") dir
  expected <- readFile (dir </> "expected-output.txt")
  actual <- cabalRun ghc dir "hello-pgmf"
  actual @?= expected
  -- the error of a broken file is reported in the file GHC was given
  src <- readText (dir </> "app" </> "Main.hs")
  writeText (dir </> "app" </> "Main.hs") (T.replace "greeting(name)" "greeting(nam)" src)
  environment <- getEnvironment
  (code, out, err) <- runTimed cabalLimit
    (proc "cabal" ["build", "-v1", "-w", ghc, "--offline", "hello-pgmf"]) { cwd = Just dir, env = Just environment } ""
  assertBool "cabal built the broken program" (code /= ExitSuccess)
  assertBool ("no error at app/Main.hs in:\n" ++ out ++ err) ("app/Main.hs:" `isInfixOf` (out ++ err))

-- The two packages whose setup program runs curly: a custom Setup.hs, and
-- the pre-build rules of SetupHooks.hs.  Both have the same sources.
exampleSetup :: String -> String -> FilePath -> String -> Assertion
exampleSetup cabal ghc example target = do
  let dir = workDir </> ("example-" ++ example)
      area = dir </> "src" </> "Shapes" </> "Area.curly"
      build = do
        environment <- getEnvironment
        runTimed cabalLimit
          (proc cabal ["build", "-v1", "-w", ghc, "--offline", target]) { cwd = Just dir, env = Just environment } ""
  copyTree (".." </> "examples" </> example) dir
  expected <- readFile (dir </> "expected-output.txt")
  actual <- cabalRunWith cabal ghc dir target
  actual @?= expected
  -- an edit of a curly module reaches the program
  src <- readText area
  writeText area (T.replace "3 * r * r" "4 * r * r" src)
  edited <- cabalRunWith cabal ghc dir target
  assertBool ("the program still prints the old area:\n" ++ edited) ("has area 4.0" `isInfixOf` edited)
  -- GHC's error is reported in the curly file
  writeText area (T.replace "width * height" "width * heigt" src)
  (code, out, err) <- build
  assertBool "cabal built the broken program" (code /= ExitSuccess)
  assertBool ("no error at src/Shapes/Area.curly:10:37 in:\n" ++ out ++ err)
    ("src/Shapes/Area.curly:10:37: error" `isInfixOf` (out ++ err))
  -- and so is curly's own
  writeText area (T.replace "fn describe(s: Shape)" "fn describe s: Shape)" src)
  (code', out', err') <- build
  assertBool "cabal built the program with a syntax error" (code' /= ExitSuccess)
  assertBool ("no syntax error at src/Shapes/Area.curly:13:13 in:\n" ++ out' ++ err')
    ("src/Shapes/Area.curly:13:13: error: [syntax/" `isInfixOf` (out' ++ err'))
