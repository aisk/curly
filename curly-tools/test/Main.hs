{-# LANGUAGE OverloadedStrings #-}
-- |
-- The test suite of @curly-tools to-hs@: what @--pretty@ writes reads as the
-- same program (GHC's parser compares the trees) and, compiled, prints the
-- same; and the command line.
--
-- The inputs are the curly files of @test\/samples@; one with a @.out@ file
-- is a program with that output.  The files of @samples\/text@ have a
-- @curly.toml@ that turns @overloaded-strings@ on.
--
-- Paths are relative to the package directory, where cabal runs the suite.
-- Work files go to @$CURLY_TOOLS_WORK@ (default
-- @../dist-newstyle/curly-tools-heavy-work@); the compiler is @ghc@ or
-- @$CURLY_TEST_GHC@.
module Main (main) where

import Control.Monad (forM, when)
import qualified Data.ByteString as BS
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath
import System.Process (cwd, proc)
import Test.Tasty
import Test.Tasty.HUnit

import Timed

import Curly.Emit
import Curly.HsLex
import Curly.ToHs

main :: IO ()
main = do
  work <- makeAbsolute . fromMaybe "../dist-newstyle/curly-tools-heavy-work" =<< lookupEnv "CURLY_TOOLS_WORK"
  ghc <- fromMaybe "ghc" <$> lookupEnv "CURLY_TEST_GHC"
  createDirectoryIfMissing True work
  defaultMain $ testGroup "curly-tools"
    [ commandLineTests
    , prettyTests work ghc
    ]

samplesDir :: FilePath
samplesDir = "test" </> "samples"

-- | The samples that are programs, and the one that is a library module.
programs, samples :: [FilePath]
programs = ["Shapes", "Statements", "Layout", "text" </> "Texts"]
samples = programs ++ ["Queue"]

-- | The options for a sample, and its text.
sample :: FilePath -> IO (EmitOptions, Text)
sample name = do
  let file = samplesDir </> name <.> "curly"
  src <- readUtf8 file
  pure ((defaultEmitOptions (T.pack file)) { eoOverloadedStrings = "text" `isPrefixOf` name }, src)

readUtf8 :: FilePath -> IO Text
readUtf8 f = TE.decodeUtf8 <$> BS.readFile f

writeUtf8 :: FilePath -> Text -> IO ()
writeUtf8 f = BS.writeFile f . TE.encodeUtf8

tool :: [String] -> IO (ExitCode, String, String)
tool args = runTimed 120 (proc "curly-tools" args) ""

-- | The executable (cabal puts it on the PATH): the help and the usage errors.
commandLineTests :: TestTree
commandLineTests = testGroup "command line"
  [ testCase "--help and -h: on standard output, exit code 0, wherever they stand" $ do
      rs <- mapM tool [["--help"], ["-h"], ["to-hs", "--help"], ["to-hs", "-h"], ["to-hs", "X.curly", "--help"]]
      assertBool (show rs) (all (\(code, out, err) -> code == ExitSuccess && "usage: curly-tools to-hs" `isPrefixOf` out && null err) rs)
      assertBool (show rs) (all (\(_, out, _) -> "--pretty" `isInfixOf` out && "--ormolu" `isInfixOf` out) rs)
  , testCase "a usage error: on standard error, exit code 2" $ do
      rs <- mapM tool [["to-hs", "--prety", "x.curly"], ["to-hs", "-X", "CPP", "x.curly"], ["to-hs"], ["to-hs", "a.curly", "b.curly"], ["from-hs", "X.hs"], []]
      assertBool (show rs) (all (\(code, out, err) -> code == ExitFailure 2 && null out && "usage: curly-tools" `isInfixOf` err) rs)
  ]

-- ---------------------------------------------------------------------------
-- to-hs --pretty

prettyTests :: FilePath -> String -> TestTree
prettyTests work ghc = testGroup "to-hs --pretty"
  [ testGroup "layout, and the tree GHC's parser gives for the plain translation"
      [ testCase name $ do
          p <- pretty name
          assertBool "a position pragma is left" (not (any (`T.isInfixOf` prText p) ["{-# LINE", "{-# COLUMN"]))
          -- the text was compared with the tree of the emitter's own output
          (prForm p, prVerified p) @?= (PrettyLayout, True)
          assertBool ("a semicolon is left in:\n" ++ T.unpack (prText p)) (not (hasSemicolon (prText p)))
      | name <- samples ]
  , testCase "a different program does not compare equal" $ do
      p <- pretty "Statements"
      let changed = T.replace "print total" "print env" (prText p)
      assertBool "the sample text is not there" (changed /= prText p)
      haskellDifference "S.hs" (prText p) (prText p) @?= Nothing
      case haskellDifference "S.hs" (prText p) changed of
        Nothing -> assertFailure "a different program compares equal"
        -- the two trees around the first difference, the names in them
        Just d -> assertBool d (all (`isInfixOf` d) ["first difference at line ", "first:\n", "{OccName: total}", "second:\n", "{OccName: env}"])
  , testGroup "compiled and run: the output of the program"
      [ testCase name $ do
          p <- pretty name
          expected <- readUtf8 (samplesDir </> name <.> "out")
          let dir = work </> "pretty" </> takeFileName name
          exists <- doesDirectoryExist dir
          when exists (removeDirectoryRecursive dir)
          createDirectoryIfMissing True dir
          writeUtf8 (dir </> "Main.hs") (prText p)
          (code, _, err) <- runTimed 300 ((proc ghc ["-v0", "-w", "-O0", "-rtsopts", "-outputdir", "obj", "Main.hs", "-o", "main"]) { cwd = Just dir }) ""
          assertBool ("GHC:\n" ++ err) (code == ExitSuccess)
          (rc, out, errs) <- runTimed 60 ((proc (dir </> "main") ["+RTS", "-M512m", "-RTS"]) { cwd = Just dir }) ""
          assertBool errs (rc == ExitSuccess)
          T.pack out @?= expected
      | name <- programs ]
  , testCase "what it looks like" $ do
      let src = T.unlines
            [ "module Geometry"
            , ""
            , "import Data.List { sort }"
            , ""
            , "export data Shape deriving Show { Circle { radius: Double }, Square { side: Double } }"
            , ""
            , "/// The area."
            , "export fn area(s: Shape): Double = match (s) {"
            , "  Circle { radius } -> pi * radius * radius"
            , "  Square { side } -> side * side"
            , "}"
            , ""
            , "export fn report(shapes: [Shape]): IO<Unit> {"
            , "  let xs = sort(map(area, shapes))"
            , "  mapM_(x => print(x), xs)"
            , "  putStrLn(if (length(xs) > 1) \"several\" else \"one\")"
            , "}" ]
      case toHsPretty (defaultEmitOptions "Geometry.curly") src of
        Left ds -> assertFailure (concatMap (T.unpack . snd) ds)
        Right p -> dropWhile (not . T.isPrefixOf "module") (T.lines (prText p)) @?= expectedLook
  , testCase "a loop with a variable: layout, and the functions of the translation as definitions at the end" $ do
      let src = T.unlines
            [ "fn total(xs: [Int]): Int {"
            , "  var sum = 0"
            , "  for (let x in xs) {"
            , "    if (x < 0) { continue }"
            , "    if (x > 100) { break }"
            , "    sum = sum + x"
            , "  }"
            , "  sum"
            , "}"
            , ""
            , "let main: IO<Unit> = do {"
            , "  print(total([1, 2, -3, 4, 500, 6]))"
            , "}" ]
      case toHsPretty (defaultEmitOptions "Loop.curly") src of
        Left ds -> assertFailure (concatMap (T.unpack . snd) ds)
        Right p -> do
          (prForm p, prVerified p) @?= (PrettyLayout, True)
          dropWhile (not . T.isPrefixOf "total ::") (T.lines (prText p)) @?= expectedLoop
  , testCase "a loop whose list is used: the list is a variable of the rounds, and the note says so" $ do
      let src = T.unlines
            [ "fn evens(xs: [Int]): [Int] = for (let x in xs) {"
            , "  if (odd(x)) { continue }"
            , "  yield x * 2"
            , "}" ]
      case toHsPretty (defaultEmitOptions "Evens.curly") src of
        Left ds -> assertFailure (concatMap (T.unpack . snd) ds)
        Right p -> do
          (prForm p, prVerified p) @?= (PrettyLayout, True)
          dropWhile (not . T.isPrefixOf "evens ::") (T.lines (prText p)) @?= expectedCollected
  , testCase "the result of an action taken with `?`: a statement of its own in front of the one that uses it" $ do
      let src = T.unlines
            [ "data Config { log: String }"
            , ""
            , "fn load(path: String): IO<Config> = pure(Config { log = path })"
            , ""
            , "fn report(path: String): IO<Unit> {"
            , "  let n = length(lines(readFile(path)?))"
            , "  if (null(load(path)?.log)) { print(n + length(getLine?)) }"
            , "}" ]
      case toHsPretty (defaultEmitOptions "Report.curly") src of
        Left ds -> assertFailure (concatMap (T.unpack . snd) ds)
        Right p -> do
          (prForm p, prVerified p) @?= (PrettyLayout, True)
          dropWhile (not . T.isPrefixOf "report ::") (T.lines (prText p)) @?=
            [ "report :: String -> IO ()"
            , "report path = do"
            , "  curly'b1 <- readFile path"
            , "  let n = length (lines curly'b1)"
            , "  curly'b2 <- load path"
            , "  if (null (curly'b2).log)"
            , "    then do"
            , "      curly'b3 <- getLine"
            , "      print (n + length curly'b3)"
            , "    else Curly.pure ()" ]
  , testCase "a show insertion: its function and the class behind the module, with a note" $ do
      let src = T.unlines
            [ "fn label(name: String, n: Int): String = \"${name}: #{n + 1}\"" ]
      case toHsPretty (defaultEmitOptions "Label.curly") src of
        Left ds -> assertFailure (concatMap (T.unpack . snd) ds)
        Right p -> do
          (prForm p, prVerified p) @?= (PrettyLayout, True)
          take 15 (dropWhile (not . T.isPrefixOf "label ::") (T.lines (prText p))) @?=
            [ "label :: String -> Int -> String"
            , "label name n = (\"\" Curly.<> name Curly.<> \": \" Curly.<> curly'show (n + 1))"
            , ""
            , "-- ---------------------------------------------------------------------------"
            , "-- Helper functions"
            , ""
            , "-- What `#{e}` in a string is translated to: `show`, with a string of the"
            , "-- type of its place for a result.  The class has an instance for every"
            , "-- type, which does nothing; the instances for strings and characters"
            , "-- cannot be used, and the compiler reports a `#{e}` with one of them."
            , "curly'show :: (Curly'Shown a, Curly.Show a, Curly.IsString s) => a -> s"
            , "curly'show curly'x = Curly.fromString (Curly.show (curly'shown curly'x))"
            , "{-# INLINE curly'show #-}"
            , "class Curly'Shown a where"
            , "  curly'shown :: a -> a" ]
  , testCase "a `try`: the block, the clauses and `finally` in the order of the source, the functions with a note" $ do
      let src = T.unlines
            [ "import Control.Exception { IOException }"
            , ""
            , "fn load(path: FilePath): IO<Int> {"
            , "  try {"
            , "    let text = readFile(path)?"
            , "    pure(length(text))"
            , "  } catch (e: IOException) {"
            , "    print(e)"
            , "    pure(0)"
            , "  } finally {"
            , "    putStrLn(\"done\")"
            , "  }"
            , "}" ]
      case toHsPretty (defaultEmitOptions "Load.curly") src of
        Left ds -> assertFailure (concatMap (T.unpack . snd) ds)
        Right p -> do
          (prForm p, prVerified p) @?= (PrettyLayout, True)
          take 26 (dropWhile (not . T.isPrefixOf "load ::") (T.lines (prText p))) @?=
            [ "load :: FilePath -> IO Int"
            , "load path ="
            , "  (curly'try (Curly.fmap Curly.Right (do"
            , "    text <- readFile path"
            , "    Curly.evaluate Curly.=<<"
            , "      pure (length text))"
            , "      `curly'catch` (\\(e :: IOException) -> Curly.Just (do"
            , "        print e"
            , "        pure 0)))"
            , "    `Curly.finally` (do"
            , "      putStrLn \"done\")"
            , "  )"
            , ""
            , "-- ---------------------------------------------------------------------------"
            , "-- Helper functions"
            , ""
            , "-- What `try` with `catch` clauses is translated to.  The block gives"
            , "-- `Right` with its value; a clause looks at an exception of its type and"
            , "-- gives `Left` with what to do about it, which runs when the clauses are"
            , "-- left, so that an exception in a clause is not caught by another one."
            , "-- Where a `return`, `break` or `continue` can leave the `try`, the value"
            , "-- is itself an action, the rest of the function, and runs behind the"
            , "-- `try` (join)."
            , "curly'try :: Curly.IO (Curly.Either (Curly.IO k) k) -> Curly.IO k"
            , "curly'try curly'a = curly'a Curly.>>= Curly.either Curly.id Curly.pure"
            , "{-# INLINE curly'try #-}" ]
  , testCase "the command line: --pretty and the plain translation" $ do
      let file = samplesDir </> "Statements.curly"
      p <- pretty "Statements"
      (code, out, err) <- tool ["to-hs", "--pretty", file]
      (code, err) @?= (ExitSuccess, "")
      T.pack out @?= prText p
      (plainCode, plain, _) <- tool ["to-hs", file]
      assertBool plain (plainCode == ExitSuccess && "{-# LINE 1 " `isPrefixOf` plain)
  , testCase "long functions with deep statements: in little memory and time" $ do
      -- The translation of a statement is nested in that of the statement
      -- before it, so the tree of these functions is hundreds of nodes deep.
      -- The text of such a tree, written with indentation, once took the
      -- comparison 700 MB for one of the functions.  The limits are far above
      -- what is needed (50 MB, a second) and far below that; the heap limit
      -- is the tool's own, so a failure cannot take the machine's memory.
      let file = work </> "Deep.curly"
      writeUtf8 file (deepProgram 3 20)
      (code, out, err) <- runTimed 60 (proc "curly-tools" ["to-hs", "--pretty", file, "+RTS", "-M200m", "-RTS"]) ""
      (code, err) @?= (ExitSuccess, "")
      assertBool "the functions are not there" (all (`isInfixOf` out) ["f0 :: Int -> IO Int", "f2 :: Int -> IO Int"])
      assertBool "a semicolon is left" (not (hasSemicolon (T.pack out)))
  , testCase "the command line: curly.toml of the directory counts, and a mistake in it is an error" $ do
      (_, on, _) <- tool ["to-hs", samplesDir </> "text" </> "Texts.curly"]
      assertBool on ("as Curly" `isInfixOf` on && not ("NoOverloadedStrings" `isInfixOf` on))
      (_, off, _) <- tool ["to-hs", samplesDir </> "Shapes.curly"]
      assertBool off ("NoOverloadedStrings" `isInfixOf` off)
      let dir = work </> "toml"
      createDirectoryIfMissing True dir
      writeUtf8 (dir </> "curly.toml") "strings = true\n"
      writeUtf8 (dir </> "A.curly") "export module A\nlet a: Int = 1\n"
      (code, out, err) <- tool ["to-hs", dir </> "A.curly"]
      assertBool (out ++ err) (code /= ExitSuccess && null out && "curly.toml:1:1: error: [config]" `isInfixOf` err)
  , testCase "the command line: a syntax error is reported, nothing is printed" $ do
      let bad = work </> "Bad.curly"
      writeUtf8 bad "module Bad\n\nfn f(x: Int): Int = (x +\n"
      rs <- forM [[], ["--pretty"]] $ \o -> tool (["to-hs"] ++ o ++ [bad])
      assertBool (show rs) (all (\(code, out, err) -> code /= ExitSuccess && null out && "Bad.curly:" `isInfixOf` err && "error: [syntax/" `isInfixOf` err) rs)
  , testCase "the command line: --ormolu=PROG pipes the text through the program" $ do
      let file = samplesDir </> "Statements.curly"
          script name body = do
            let f = work </> name
            writeFile f ("#!/bin/sh\n" ++ body)
            setPermissions f . setOwnerExecutable True =<< getPermissions f
            pure f
      p <- pretty "Statements"
      formatter <- script "fake-formatter.sh" "echo '-- formatted'\ncat\n"
      (code, out, _) <- tool ["to-hs", "--ormolu=" ++ formatter, file]
      (code, T.pack out) @?= (ExitSuccess, "-- formatted\n" <> prText p)
      (missing, none, err) <- tool ["to-hs", "--ormolu=" ++ work </> "no-such-formatter", file]
      assertBool err (missing /= ExitSuccess && null none && "cannot run" `isInfixOf` err)
      failing <- script "failing-formatter.sh" "cat >/dev/null\necho 'no good' >&2\nexit 3\n"
      (failed, nothing, err') <- tool ["to-hs", "--ormolu=" ++ failing, file]
      assertBool err' (failed /= ExitSuccess && null nothing && "no good" `isInfixOf` err' && "failed" `isInfixOf` err')
  ]
  where
    pretty name = do
      (opts, src) <- sample name
      either (assertFailure . concatMap (T.unpack . snd) . take 2) pure (toHsPretty opts src)
    -- a semicolon that is a token: not one in a string, a comment or a pragma
    hasSemicolon text = any (\t -> hsKind t == HsSpecial && hsText t == ";") (hsLex defaultHsLexOptions text)

-- | A program of functions with a number of steps each: a loop with a
-- `break`, a `try` with a `return` in its clause and an assignment, and a
-- `return` behind the loop.
deepProgram :: Int -> Int -> Text
deepProgram functions steps = T.unlines $
  [ "import Control.Exception { Exception, throwIO }"
  , ""
  , "data Boom deriving Show { Boom(Int) }"
  , ""
  , "instance Exception<Boom>"
  , "" ]
  ++ concat
       [ ["fn f" <> n <> "(x: Int): IO<Int> {", "  var v = x"] ++ concatMap step [0 .. steps - 1] ++ ["  pure(v)", "}", ""]
       | n <- numbers ]
  ++ ["let main: IO<Unit> = do {"] ++ ["  print(f" <> n <> "(" <> n <> ")?)" | n <- numbers] ++ ["}"]
  where
    numbers = map (T.pack . show) [0 .. functions - 1]
    step :: Int -> [Text]
    step k =
      let i = T.pack (show k)
      in [ "  for (let i" <> i <> " in [1 .. 3]) {"
         , "    if (v > " <> i <> " + i" <> i <> ") { break }"
         , "    let t" <> i <> " = (try {"
         , "      if (v == " <> i <> ") { throwIO(Boom(v)) }"
         , "      pure(v + i" <> i <> ")"
         , "    } catch (Boom(k)) {"
         , "      return pure(k)"
         , "    })?"
         , "    v = v + t" <> i
         , "  }"
         , "  if (v == " <> T.pack (show (k + 7)) <> ") { return pure(v) }" ]

expectedLook :: [Text]
expectedLook =
  [ "module Geometry (Geometry.Shape (..), Geometry.area, Geometry.report) where"
  , ""
  , "import Data.List (sort)"
  , ""
  , "data Shape = Circle {radius :: Double} | Square {side :: Double} deriving stock (Show)"
  , ""
  , "-- | The area."
  , "area :: Shape -> Double"
  , "area s = case (s) of"
  , "  Circle {radius} -> pi * radius * radius"
  , "  Square {side} -> side * side"
  , ""
  , "report :: [Shape] -> IO ()"
  , "report shapes = do"
  , "  let xs = sort (map area shapes)"
  , "  mapM_ (\\x -> print x) xs"
  , "  putStrLn (if (length xs > 1) then \"several\" else \"one\")"
  ]

expectedCollected :: [Text]
expectedCollected =
  [ "evens :: [Int] -> [Int]"
  , "evens xs = case [] of"
  , "  !curly'acc1 -> curly'for xs"
  , "    (\\x curly'next1 -> curly'var curly'acc1 (\\ !curly'acc1 -> if (odd x) then curly'next1 curly'acc1 else case curly'yield curly'acc1 (x * 2) of"
  , "      !curly'acc1 -> curly'next1 curly'acc1))"
  , "    (\\ !curly'acc1 -> curly'collect curly'acc1) curly'acc1"
  , ""
  , "-- ---------------------------------------------------------------------------"
  , "-- Helper functions"
  , ""
  , "-- What `for`, `while`, `var`, assignments and statements that leave are"
  , "-- translated to.  A variable is a new binding of the same name every time"
  , "-- it is assigned to; what follows a statement that can leave is a function"
  , "-- (curly'k...), and so is the next round of a loop (curly'next...)."
  , "--"
  , "-- The list of a loop whose value is used (curly'acc...) is such a variable:"
  , "-- `yield` puts a value in front of it, and the end of the loop turns the"
  , "-- list round."
  , "curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r"
  , "curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's"
  , "{-# INLINE curly'for #-}"
  , ""
  , "curly'var :: a -> (a -> r) -> a -> r"
  , "curly'var _ curly'f = curly'f"
  , "{-# INLINE curly'var #-}"
  , ""
  , "curly'yield :: [a] -> a -> [a]"
  , "curly'yield curly's curly'x = curly'x : curly's"
  , "{-# INLINE curly'yield #-}"
  , ""
  , "curly'collect :: [a] -> [a]"
  , "curly'collect curly's = Curly.reverse curly's"
  , "{-# INLINE curly'collect #-}"
  ]

expectedLoop :: [Text]
expectedLoop =
  [ "total :: [Int] -> Int"
  , "total xs = (case 0 of"
  , "    !sum -> curly'join (curly'var sum (\\ !sum -> sum))"
  , "      (\\curly'k1 -> curly'for xs"
  , "        (\\x curly'next2 -> curly'var sum (\\ !sum -> if (x < 0)"
  , "            then curly'next2 sum"
  , "            else if (x > 100)"
  , "            then curly'k1 sum"
  , "            else case curly'set sum (sum + x) of"
  , "              !sum -> curly'next2 sum))"
  , "        (\\ !sum -> curly'k1 sum) sum))"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  print (total [1, 2, -3, 4, 500, 6])"
  , ""
  , "-- ---------------------------------------------------------------------------"
  , "-- Helper functions"
  , ""
  , "-- What `for`, `while`, `var`, assignments and statements that leave are"
  , "-- translated to.  A variable is a new binding of the same name every time"
  , "-- it is assigned to; what follows a statement that can leave is a function"
  , "-- (curly'k...), and so is the next round of a loop (curly'next...)."
  , "curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r"
  , "curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's"
  , "{-# INLINE curly'for #-}"
  , ""
  , "curly'join :: k -> (k -> r) -> r"
  , "curly'join curly'k curly'f = curly'f curly'k"
  , "{-# INLINE curly'join #-}"
  , ""
  , "curly'set :: a -> a -> a"
  , "curly'set _ curly'x = curly'x"
  , "{-# INLINE curly'set #-}"
  , ""
  , "curly'var :: a -> (a -> r) -> a -> r"
  , "curly'var _ curly'f = curly'f"
  , "{-# INLINE curly'var #-}"
  ]
