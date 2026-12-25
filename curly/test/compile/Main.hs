-- |
-- The test-suite that runs GHC.  It is separate from the fast suite because
-- every case starts a compiler.
--
-- * __programs__: the programs of @programs@ are translated, compiled with
--   @-Wall -Werror@ and run; the output must be the recorded one.  The
--   modules below @programs\/lib@ are curly modules the programs import.
-- * __formatted programs__: the same from the text @curly fmt@ makes of them.
-- * __programs as to-hs --pretty prints them__: the Haskell for readers of
--   every program (and, under __tutorial__, of every block of the tutorial)
--   is laid out without braces, compiles, and prints the same ("Tutorial").
-- * __parses__: GHC's parser accepts every translation.
-- * __positions__: identifiers and literals of the source are reported by
--   GHC's lexer at their @.curly@ line, and nearly all at their column.
-- * __diagnostics__: an error planted in a @.curly@ file is reported by
--   GHC at the line and column of the offending curly token.
-- * __examples__: the example packages build and run with cabal.
-- * __tutorial__: the code blocks of @docs\/tutorial\/en.md@ are compiled,
--   its programs print the output it shows, and GHC reports the mistakes it
--   shows ("Tutorial").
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

import Curly.Emit
import Curly.Format
import Curly.Parser
import Curly.Position
import Curly.Token
import GhcSyntax
import Negative
import Timed
import Tutorial

programsDir :: FilePath
programsDir = "test" </> "compile" </> "programs"

-- | The curly modules the programs import, relative to @programs\/lib@.
libModules :: [FilePath]
libModules = ["Data" </> "Queue.curly", "Powers.curly"]

-- | The programs written for @overloaded-strings = true@.
textPrograms :: [String]
textPrograms = ["Inventory", "ShowsText", "Texts"]

-- Scratch space: inside dist-newstyle, removed at the start of every run.
workDir :: FilePath
workDir = ".." </> "dist-newstyle" </> "curly-compile-tests"

-- | @Data/Queue.curly@ as the name of its module.
libName :: FilePath -> String
libName = map (\c -> if c == pathSeparator then '.' else c) . dropExtension

readText :: FilePath -> IO Text
readText f = TE.decodeUtf8 <$> BS.readFile f

writeText :: FilePath -> Text -> IO ()
writeText f t = createDirectoryIfMissing True (takeDirectory f) >> BS.writeFile f (TE.encodeUtf8 t)

emit :: Bool -> FilePath -> Text -> Either String Text
emit overloaded path src = case emitSource (defaultEmitOptions (T.pack path)) { eoOverloadedStrings = overloaded } src of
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

-- | Translate a program as @Main.curly@ in a fresh directory, with the
-- modules it may import, and compile it.
compile :: String -> FilePath -> String -> Text -> [String] -> IO (FilePath, ExitCode, String)
compile ghc name program src flags = do
  let dir = workDir </> name
      translateTo file overloaded text = case emit overloaded file text of
        Left err -> assertFailure (file ++ ": emission failed:\n" ++ err)
        Right hs -> writeText (dir </> file -<.> "hs") hs
  writeText (dir </> "Main.curly") src
  forM_ libModules $ \m -> do
    text <- readText (programsDir </> "lib" </> m)
    writeText (dir </> m) text
    translateTo m False text
  translateTo "Main.curly" (program `elem` textPrograms) src
  (code, out, err) <- run dir ghc (["-v0", "-outputdir", "build", "Main.hs"] ++ flags)
  pure (dir, code, out ++ err)

compileAndRun :: String -> FilePath -> String -> Text -> IO String
compileAndRun ghc name program src = do
  (dir, code, msgs) <- compile ghc name program src
    ["-Wall", "-Werror", "-Wno-unused-top-binds", "-Wno-type-defaults", "-Wno-missing-signatures", "-rtsopts", "-o", "main"]
  when (code /= ExitSuccess || not (null msgs)) $ assertFailure ("GHC:\n" ++ msgs)
  -- a heap limit and a time limit: a test program that does not terminate must fail, not fill the memory
  (rc, out, err) <- run dir ("." </> "main") ["+RTS", "-M512m", "-RTS"]
  when (rc /= ExitSuccess) $ assertFailure ("the program failed:\n" ++ err)
  pure out

-- ---------------------------------------------------------------------------
-- Positions

data Fidelity = Fidelity
  { fTotal :: !Int
  , fWrongLine :: [String]     -- ^ tokens GHC does not see on their line
  , fWrongColumn :: [String]   -- ^ tokens it sees on their line, but not at their column
  }

-- | Words that have no counterpart in the translation: @export@ and
-- @opaque@, and the names of attributes, which become pragmas or role
-- annotations.
notCopied :: [Text]
notCopied =
  [ "export", "opaque", "inline", "noinline", "role", "nominal"
  , "var", "for", "break", "continue", "yield", "try", "catch", "finally" ]

-- | Single tokens that are not copied: the parameter names of class methods
-- and foreign functions, whose signature has only the types; the text of an
-- attribute and the condition of an endless loop; the outer field of a
-- nested update that a field before it has already.
dropped :: [String]
dropped =
  [ "Shapes.curly:93:10 x", "Shapes.curly:93:16 k"
  , "Variables.curly:57:28 x"
  , "ControlFlow.curly:101:10 True", "Variables.curly:77:10 True"
  , "Conveniences.curly:12:10 \"math.h sin\"", "Conveniences.curly:12:32 x"
  , "Conveniences.curly:13:10 \"stdlib.h abs\"", "Conveniences.curly:14:9 x"
  , "Conveniences.curly:35:3 addr", "Conveniences.curly:36:3 addr", "Conveniences.curly:36:8 city"
  , "Classes.curly:9:11 x", "Classes.curly:24:13 x", "Classes.curly:24:25 c", "Classes.curly:25:10 c"
  , "Classes.curly:19:2 minimal"
  , "Jumps.curly:196:10 True", "Jumps.curly:244:27 x"
  , "Branches.curly:99:12 True", "Branches.curly:142:11 x"
  , "Marks.curly:141:10 True"
  , "Blocks.curly:52:10 \"math.h sin\"", "Blocks.curly:55:10 \"math.h cos\"", "Blocks.curly:56:9 x"
  , "Tries.curly:84:10 True", "Tries.curly:232:21 True"
  , "Endings.curly:24:15 x" ]

-- | Compare the identifiers and literals of a source with what GHC's lexer
-- reports for the translation.
fidelity :: FilePath -> Bool -> Text -> Either String Fidelity
fidelity name overloaded src = do
  hs <- emit overloaded name src
  toks <- ghcTokens name hs
  let onLine = M.fromListWith (++) [(gtLine t, [t]) | t <- toks]
      wanted = [t | t <- elems (parseTokenArray (parseModule src)), isIdentKind (tokKind t) || isLiteralKind (tokKind t)
               , tokText t `notElem` notCopied, not ("\"\"\"" `T.isPrefixOf` tokText t), describe t `notElem` dropped]
      place t = let p = spanStart (tokSpan t) in (posLine p, posCol p)
      same t g = gtText g == T.unpack (tokText t) || gtText g == "IT" ++ T.unpack (tokText t)
                 || (tokText t == "Unit" && gtText g == "IToparen")
                 -- under LexicalNegation `-1` is one literal that starts at the minus
                 || (gtKind g == "lit" && gtText g == '-' : T.unpack (tokText t))
      candidates t = filter (same t) (M.findWithDefault [] (fst (place t)) onLine)
      atColumn t = any (\g -> gtCol g == col || (take 1 (gtText g) == "-" && gtCol g == col - 1)) (candidates t)
        where col = snd (place t)
      describe t = let (l, c) = place t in name ++ ":" ++ show l ++ ":" ++ show c ++ " " ++ T.unpack (tokText t)
  pure Fidelity
    { fTotal = length wanted
    , fWrongLine = [describe t | t <- wanted, null (candidates t)]
    , fWrongColumn = [describe t | t <- wanted, not (null (candidates t)), not (atColumn t)] }

-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  ghc <- fromMaybe "ghc-9.6.6" <$> lookupEnv "CURLY_TEST_GHC"
  others <- maybe [] words <$> lookupEnv "CURLY_TEST_OTHER_GHCS"
  hooks <- maybe [] words <$> lookupEnv "CURLY_TEST_HOOKS"
  exists <- doesDirectoryExist workDir
  when exists (removeDirectoryRecursive workDir)
  createDirectoryIfMissing True workDir

  names <- sort . filter ((== ".curly") . takeExtension) <$> listDirectory programsDir
  programs <- forM names $ \n ->
    (,,) (dropExtension n) <$> readText (programsDir </> n) <*> readText (programsDir </> n -<.> "out")
  libs <- forM libModules $ \m -> (,,) m False <$> readText (programsDir </> "lib" </> m)
  let corpus = [(n ++ ".curly", n `elem` textPrograms, s) | (n, s, _) <- programs] ++ libs
  tutorial <- tutorialTests ghc workDir

  defaultMain $ testGroup "curly with GHC"
    [ testGroup ("programs: " ++ ghc ++ " -Wall -Werror, run, compare the output")
        [ testCase name $ do
            out <- compileAndRun ghc ("program-" ++ name) name src
            T.pack out @?= expected
        | (name, src, expected) <- programs ]
    , prettyGroup ghc (workDir </> "pretty-programs")
        ("programs as to-hs --pretty prints them: " ++ ghc ++ " -Wall -Werror in one run, run, compare the output")
        (Right ([programModule ("P" ++ name) (name `elem` textPrograms) src expected | (name, src, expected) <- programs]
                ++ [Module (libName m) src False Nothing | (m, _, src) <- libs]))
    , testGroup ("formatted programs (curly fmt, 40 columns): " ++ ghc ++ " -Wall -Werror, run, the same output")
        [ testCase name $ case formatSource defaultFormatOptions { fmtWidth = 40 } src of
            Left err -> assertFailure (T.unpack (renderFormatError (name ++ ".curly") src err))
            Right formatted -> do
              assertBool "the formatter changed nothing: the test would say nothing" (formatted /= src)
              out <- compileAndRun ghc ("formatted-" ++ name) name formatted
              T.pack out @?= expected
        | (name, src, expected) <- programs ]
    , testGroup "other compilers (CURLY_TEST_OTHER_GHCS)"
        [ testCase (other ++ ": " ++ name) $ do
            out <- compileAndRun other ("program-" ++ name ++ "-" ++ other) name src
            T.pack out @?= expected
        | other <- others, (name, src, expected) <- programs ]
    , testGroup "GHC's parser accepts the translations"
        [ testCase name $ either assertFailure (maybe (pure ()) assertFailure . ghcParses name) (emit overloaded name src)
        | (name, overloaded, src) <- corpus ]
    , testCaseInfo "positions: identifiers and literals at their curly line, nearly all at their column" $ do
        results <- forM corpus $ \(name, overloaded, src) ->
          either (assertFailure . ((name ++ ": ") ++)) pure (fidelity name overloaded src)
        let total = sum (map fTotal results)
            wrongLine = concatMap fWrongLine results
            wrongColumn = concatMap fWrongColumn results
        unless (null wrongLine) $ assertFailure (unlines ("not on their line:" : take 40 wrongLine))
        when (length wrongColumn * 100 > total) $ assertFailure (unlines ("not at their column:" : take 40 wrongColumn))
        pure (show (total - length wrongColumn) ++ " of " ++ show total ++ " identifiers and literals in "
              ++ show (length results) ++ " files at their column" ++ concatMap ("\n  not: " ++) wrongColumn)
    , testGroup ("diagnostics: " ++ ghc ++ " reports a planted error at the curly token")
        [ testCase (negName c ++ ": " ++ negWhat c) $ do
            base <- maybe (assertFailure ("no program " ++ negProgram c)) pure
                      (lookup (negProgram c) [(n, s) | (n, s, _) <- programs])
            (mutated, expected) <- either assertFailure pure (plant c base)
            (_, code, msgs) <- compile ghc ("negative-" ++ negName c) (negProgram c) mutated ["-fno-code"]
            assertBool "GHC accepted the program" (code /= ExitSuccess)
            case firstErrorPosition "Main.curly" msgs of
              Nothing -> assertFailure ("no position in:\n" ++ msgs)
              Just pos -> assertEqual msgs expected pos
        | c <- negativeCases ]
    , testCase ("options: " ++ ghc ++ " warns about a shadowed name only in a file that asks for it") $ do
        let shadowing = "fn twice(x: Int): Int {\n  let y = x + 1\n  let f = y => y * 2\n  f(y)\n}\n\nlet main: IO<Unit> = print(twice(1))\n"
            warnings src = do
              (_, code, msgs) <- compile ghc "options" "Options" src ["-fno-code", "-Wall"]
              assertEqual msgs ExitSuccess code
              pure msgs
        quiet <- warnings shadowing
        assertBool quiet (not ("name-shadowing" `isInfixOf` quiet))
        -- the options of the file come behind those curly writes
        loud <- warnings ("{-# OPTIONS_GHC -Wname-shadowing #-}\n" <> shadowing)
        assertBool loud ("Main.curly:4:11: warning:" `isInfixOf` loud && "name-shadowing" `isInfixOf` loud)
    , testCase ("signatures: " ++ ghc ++ " misses none for the names of a tuple that has the type of the tuple") $ do
        let typed = T.unlines
              [ "let (lo, hi): (Int, Bool) = (1, True)"
              , "let ((first, _), !second, (third)): ((Int, String), Bool, [Char]) = ((2, \"x\"), False, \"c\")"
              , "let (none, nothing): ([a], Maybe<b>) = ([], Nothing)"
              , "let main: IO<Unit> = print((lo, hi, first, second, third, length(none ++ [lo]), nothing == Just(lo)))" ]
            untyped = "let (lo, hi) = (length(\"ab\"), True)\n\nlet main: IO<Unit> = print((lo, hi))\n"
            warnings src = do
              (_, code, msgs) <- compile ghc "signatures" "Signatures" src ["-fno-code", "-Wall"]
              assertEqual msgs ExitSuccess code
              pure msgs
        quiet <- warnings typed
        quiet @?= ""
        -- without the type there is nothing to write, and GHC says so
        loud <- warnings untyped
        assertBool loud ("missing-signatures" `isInfixOf` loud)
    , testGroup "examples"
        [ testCase "generated directory: curly build, cabal build, run" (exampleGenDir ghc)
        , testCase "preprocessor: cabal build with -pgmF curly, run" (examplePgmF ghc)
        , testCase "custom Setup.hs: cabal build translates the modules, run" $
            exampleSetup "cabal" ghc "cabal-custom" "shapes-custom"
        ]
    , tutorial
    , testGroup "examples (CURLY_TEST_HOOKS)" $ case hooks of
        [] -> []
        [cabal, hooksGhc] ->
          [ testCase ("pre-build rules: " ++ cabal ++ " build with " ++ hooksGhc ++ " translates the modules, run") $
              exampleSetup cabal hooksGhc "cabal-hooks" "shapes-hooks" ]
        _ -> [testCase "CURLY_TEST_HOOKS" (assertFailure "CURLY_TEST_HOOKS wants two words: a cabal and a compiler")]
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
  assertBool ("no error at src/Shapes/Area.curly:13:37 in:\n" ++ out ++ err)
    ("src/Shapes/Area.curly:13:37: error" `isInfixOf` (out ++ err))
  -- and so is curly's own
  writeText area (T.replace "fn describe(s: Shape)" "fn describe s: Shape)" src)
  (code', out', err') <- build
  assertBool "cabal built the program with a syntax error" (code' /= ExitSuccess)
  assertBool ("no syntax error at src/Shapes/Area.curly:16:20 in:\n" ++ out' ++ err')
    ("src/Shapes/Area.curly:16:20: error: [syntax/" `isInfixOf` (out' ++ err'))
