{-# LANGUAGE ScopedTypeVariables #-}
-- | The heavy test suite of from-hs.
--
-- * unit tests of the negation scope and of small conversions;
-- * the hand-written corpus (@test/corpus@): every file has to round-trip
--   (H → curly → H' with the same syntax tree) and, compiled, the original
--   and the round trip have to print the same;
-- * real sources found on this machine: the repository and the packages in
--   cabal's download cache.  The counts are printed; a file that from-hs
--   converts has to round-trip.
-- * the negation cases of @test/data/negation@ (Haskell 2010,
--   LexicalNegation and NegativeLiterals variants), compiled and run on
--   both sides.
--
-- Paths are relative to the package directory, where cabal runs the suite.
-- Work files go to @$CURLY_TOOLS_WORK@ (default @../dist-newstyle/curly-tools-heavy-work@).
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.IORef
import Data.List (dropWhileEnd, isInfixOf, isPrefixOf, isSuffixOf, sort)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import qualified Data.Text.IO as TIO
import System.Directory
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath
import System.Process (proc, cwd)
import Test.Tasty
import Test.Tasty.HUnit

import Timed

import Curly.FromHs
import Curly.FromHs.Corpus
import Curly.FromHs.Cpp
import Curly.FromHs.Fixity
import Curly.HsLex

main :: IO ()
main = do
  work <- makeAbsolute . fromMaybe "../dist-newstyle/curly-tools-heavy-work" =<< lookupEnv "CURLY_TOOLS_WORK"
  createDirectoryIfMissing True work
  report <- newIORef []
  handwritten <- sort . filter (".hs" `isSuffixOf`) <$> listDirectory "test/corpus"
  negation <- writeNegationCases (work </> "negation-gen")
  defaultMain $ testGroup "from-hs"
    [ unitTests
    , commandLineTests work
    , testGroup "hand-written corpus" (map handwrittenTest handwritten)
    , handwrittenEndToEnd work handwritten
    , corpusTests work negation report
    , negationEndToEnd work negation
    , selfHost work handwritten
    , prettyTests work
    ]

-- | The executable (cabal puts it on the PATH): the help and the usage
-- errors of the three subcommands.
commandLineTests :: FilePath -> TestTree
commandLineTests work = testGroup "curly-tools command line"
  [ testCase "--help and -h: on standard output, exit code 0, wherever they stand" $ do
      rs <- mapM tool [["--help"], ["-h"], ["from-hs", "--help"], ["from-hs", "-h"], ["from-hs", "X.hs", "--help"]
                      , ["to-hs", "--help"], ["to-hs", "-h"], ["corpus", "--help"], ["corpus", "-h"]]
      assertBool (show rs) (all (\(code, out, err) -> code == ExitSuccess && "usage: curly-tools from-hs" `isPrefixOf` out && null err) rs)
  , testCase "the help names the three subcommands and their options" $ do
      (_, out, _) <- tool ["--help"]
      assertBool out (all (`isInfixOf` out) ["curly-tools from-hs", "curly-tools to-hs", "curly-tools corpus", "--verify", "--details"])
  , testCase "an unknown option is still an error, on standard error" $ do
      rs <- mapM tool [["from-hs", "--hlep"], ["corpus", "--keep", "x"], ["to-hs", "--prety", "x.curly"], ["to-hs"], ["corpus"], []]
      assertBool (show rs) (all (\(code, out, err) -> code /= ExitSuccess && null out && "usage: curly-tools" `isInfixOf` err) rs)
  , testCase "corpus counts the files below a path" $ do
      (code, out, _) <- tool ["corpus", "test/corpus/Basics.hs"]
      assertBool out (code == ExitSuccess && "1 files, 1 converted by from-hs" `isInfixOf` out)
  , testCase "from-hs --verify on a module with CPP runs the preprocessor" $ do
      let dir = work </> "cli"
      createDirectoryIfMissing True dir
      TIO.writeFile (dir </> "WithCpp.hs") (T.unlines
        ["{-# LANGUAGE CPP #-}", "module WithCpp where", "#if __GLASGOW_HASKELL__ >= 800", "f = 1", "#else", "f = 2", "#endif"])
      (code, out, err) <- tool ["from-hs", "--no-cabal", "--verify", "--stdout", dir </> "WithCpp.hs"]
      assertBool (out ++ err) (code == ExitSuccess && "#if __GLASGOW_HASKELL__ >= 800\nlet f = 1\n#else\nlet f = 2\n#endif" `isInfixOf` out)
  , testCase "a module that is not converted: exit code 2 and the reason, also for an extension GHC does not know" $ do
      let dir = work </> "cli"
      createDirectoryIfMissing True dir
      TIO.writeFile (dir </> "Header.hs") (T.unlines
        ["{-# LANGUAGE CPP #-}", "module Header", "  ( f", "#if X", "  , g", "#endif", "  ) where", "f = 1"])
      TIO.writeFile (dir </> "Unknown.hs") "{-# LANGUAGE NoSuchExtension #-}\nmodule Unknown where\n"
      rs <- mapM (\f -> tool ["from-hs", "--no-cabal", "--stdout", dir </> f]) ["Header.hs", "Unknown.hs"]
      assertBool (show rs) (all (\(code, out, err) -> code == ExitFailure 2 && null out && "not converted" `isInfixOf` err) rs)
      assertBool (show rs) (any (\(_, _, err) -> "line 4 is inside the module header" `isInfixOf` err) rs)
  ]
  where
    tool args = do
      createDirectoryIfMissing True work
      runTimed 120 (proc "curly-tools" args) ""

-- ---------------------------------------------------------------------------
-- to-hs --pretty

-- | The programs of curly-core's emitter tests and the curly files of the
-- hand-written corpus, as @to-hs --pretty@ writes them.
prettyTests :: FilePath -> TestTree
prettyTests work = testGroup "to-hs --pretty"
  [ testCaseInfo "the programs of the emitter tests: layout, and the tree GHC's parser gives for the plain translation" $ do
      sources <- prettySources
      results <- forM sources $ \(name, src) -> case toHsPretty [] name src of
        Left ds -> assertFailure (name ++ ": " ++ concatMap (T.unpack . snd) (take 2 ds))
        Right p -> do
          assertBool (name ++ ": a position pragma is left") (not (any (`T.isInfixOf` prText p) ["{-# LINE", "{-# COLUMN", "#line "]))
          pure (name, p)
      -- every text was compared with the tree of the emitter's own output
      [n | (n, p) <- results, not (prVerified p)] @?= ["Cpp.curly"]
      [(n, why) | (n, p) <- results, PrettyBraces why <- [prForm p]] @?= [("Cpp.curly", "the file uses the preprocessor")]
      -- nothing of the emitter's braces and semicolons is left, except in the
      -- items that have Haskell layout of their own from a raw block
      let leftovers = [n | (n, p) <- results, prForm p == PrettyLayout, hasSemicolon (prText p)]
      leftovers @?= []
      pure (show (length results) ++ " files, " ++ show (length [() | (_, p) <- results, prForm p == PrettyLayout]) ++ " with layout")
  , testCase "the plain translation and the pretty one differ only in what the comparer ignores" $ do
      -- the comparer must not be what makes them equal: a changed token is noticed
      src <- readUtf8 (extraDir </> "Statements.curly")
      case toHsPretty [] "Statements.curly" src of
        Right p -> do
          let changed = T.replace "print a" "print b" (prText p)
          assertBool "the sample text is not there" (changed /= prText p)
          haskellDifference [] "S.hs" (prText p) (prText p) @?= Nothing
          assertBool "a different program compares equal" (haskellDifference [] "S.hs" (prText p) changed /= Nothing)
        Left ds -> assertFailure (show ds)
  , testGroup "compiled and run: the output of the program"
      [ testCase name $ do
          src <- readUtf8 (extraDir </> name <.> "curly")
          expected <- readUtf8 (extraDir </> name <.> "out")
          let dir = work </> "pretty" </> name
          exists <- doesDirectoryExist dir
          when exists (removeDirectoryRecursive dir)
          createDirectoryIfMissing True dir
          case toHsPretty [] (name <.> "curly") src of
            Left ds -> assertFailure (show ds)
            Right p -> do
              prForm p @?= PrettyLayout
              TIO.writeFile (dir </> "Main.hs") (prText p)
              (code, _, err) <- runTimed ghcLimit ((proc "ghc" ["-v0", "-w", "-O0", "-rtsopts", "-outputdir", "obj", "Main.hs", "-o", "main"]) { cwd = Just dir }) ""
              assertBool ("GHC:\n" ++ err) (code == ExitSuccess)
              (rc, out, errs) <- runTimed driverLimit ((proc (dir </> "main") driverRts) { cwd = Just dir }) ""
              assertBool errs (rc == ExitSuccess)
              T.pack out @?= expected
      | name <- ["Statements", "Signatures", "Operators", "Raw", "RawPositions", "Expressions", "Layout", "Types"] ]
  , testCase "what it looks like" $ do
      let src = T.unlines
            [ "module Main (main)"
            , ""
            , "import Data.List (sort)"
            , ""
            , "data Shape = Circle { radius: Double } | Square { side: Double }"
            , ""
            , "/// The area."
            , "fn area(s: Shape): Double = match (s) {"
            , "  Circle { radius } -> pi * radius * radius"
            , "  Square { side } -> side * side"
            , "}"
            , ""
            , "fn main(): IO<()> {"
            , "  let xs = sort(map(area, [Circle { radius = 1 }, Square { side = 2 }]))"
            , "  unless(null(xs)) {"
            , "    print(xs)"
            , "  }"
            , "  putStrLn(if (length(xs) > 1) \"several\" else \"one\")"
            , "} where { fn unless(c: Bool, act: IO<()>): IO<()> = if (c) pure(()) else act }" ]
      case toHsPretty [] "Main.curly" src of
        Right p -> T.lines (prText p) @?=
          [ "{-# LANGUAGE LexicalNegation, NamedFieldPuns #-}"
          , "module Main (main) where"
          , ""
          , "import Data.List (sort)"
          , ""
          , "data Shape = Circle {radius :: Double} | Square {side :: Double}"
          , ""
          , "-- | The area."
          , "area :: Shape -> Double"
          , "area s = case (s) of"
          , "  Circle {radius} -> pi * radius * radius"
          , "  Square {side} -> side * side"
          , ""
          , "main :: IO ()"
          , "main = do"
          , "    let xs = sort (map area [Circle {radius = 1}, Square {side = 2}])"
          , "    unless (null xs) (do"
          , "        print xs)"
          , "    putStrLn (if (length xs > 1) then \"several\" else \"one\")"
          , "  where"
          , "    unless :: Bool -> IO () -> IO ()"
          , "    unless c act = if (c) then pure () else act" ]
        Left ds -> assertFailure (concatMap (T.unpack . snd) ds)
  , testCase "the command line: --pretty, the note for a file that keeps its braces, -X" $ do
      src <- readUtf8 (extraDir </> "Statements.curly")
      (code, out, err) <- tool ["to-hs", "--pretty", extraDir </> "Statements.curly"]
      (code, err) @?= (ExitSuccess, "")
      Right (T.pack out) @?= (prText <$> toHsPretty [] (extraDir </> "Statements.curly") src)
      (code', out', err') <- tool ["to-hs", "--pretty", extraDir </> "Cpp.curly"]
      assertBool err' (code' == ExitSuccess && "note: the braces and semicolons are kept: the file uses the preprocessor" `isInfixOf` err')
      assertBool out' ("#if" `isInfixOf` out' && not ("#line" `isInfixOf` out') && not ("{-# LINE" `isInfixOf` out'))
      (plainCode, plain, _) <- tool ["to-hs", extraDir </> "Statements.curly"]
      assertBool plain (plainCode == ExitSuccess && "{-# LINE 1 " `isPrefixOf` plain)
      let quoted = work </> "pretty-quoted.curly"
      TIO.writeFile quoted "let q = [text|a  b|]\n"
      (offCode, _, offErr) <- tool ["to-hs", "--pretty", quoted]
      assertBool offErr (offCode /= ExitSuccess && "QuasiQuotes" `isInfixOf` offErr)
      (onCode, onOut, _) <- tool ["to-hs", "--pretty", "-X", "QuasiQuotes", quoted]
      assertBool onOut (onCode == ExitSuccess && "q = [text|a  b|]" `isInfixOf` onOut)
  , testCase "the command line: --ormolu=PROG pipes the text through the program" $ do
      let script = work </> "fake-formatter.sh"
      writeFile script "#!/bin/sh\necho '-- formatted'\ncat\n"
      setPermissions script . setOwnerExecutable True =<< getPermissions script
      src <- readUtf8 (extraDir </> "Statements.curly")
      (code, out, _) <- tool ["to-hs", "--ormolu=" ++ script, extraDir </> "Statements.curly"]
      code @?= ExitSuccess
      Right (T.pack out) @?= (("-- formatted\n" <>) . prText <$> toHsPretty [] (extraDir </> "Statements.curly") src)
      (missing, none, err) <- tool ["to-hs", "--ormolu=" ++ work </> "no-such-formatter", extraDir </> "Statements.curly"]
      assertBool err (missing /= ExitSuccess && null none && "cannot run" `isInfixOf` err)
      let failing = work </> "failing-formatter.sh"
      writeFile failing "#!/bin/sh\necho 'no good' >&2\nexit 3\n"
      setPermissions failing . setOwnerExecutable True =<< getPermissions failing
      (failed, nothing, err') <- tool ["to-hs", "--ormolu=" ++ failing, extraDir </> "Statements.curly"]
      assertBool err' (failed /= ExitSuccess && null nothing && "no good" `isInfixOf` err' && "failed" `isInfixOf` err')
  ]
  where
    extraDir = ".." </> "curly-core" </> "test" </> "golden" </> "emit" </> "extra"
    tool args = createDirectoryIfMissing True work >> runTimed 120 (proc "curly-tools" args) ""
    prettySources = do
      extras <- sort . filter (".curly" `isSuffixOf`) <$> listDirectory extraDir
      corpus <- sort . filter (".curly" `isSuffixOf`) <$> listDirectory "test/corpus"
      example <- readUtf8 (".." </> "curly-core" </> "test" </> "data" </> "examples" </> "program.curly")
      a <- forM extras $ \n -> (,) n <$> readUtf8 (extraDir </> n)
      b <- forM corpus $ \n -> (,) ("corpus/" ++ n) <$> readUtf8 ("test/corpus" </> n)
      pure (a ++ b ++ [("program.curly", example)])
    -- a semicolon that is a token: not one in a string, a comment or a pragma
    hasSemicolon text = any (\t -> hsKind t == HsSpecial && hsText t == ";") (hsLex defaultHsLexOptions { hsQuasiQuotes = True } text)

-- Limits for the children of this suite, in seconds ('runTimed'): a build
-- of a few hundred small modules, and the programs built from them, which
-- also get a heap limit.
ghcLimit, driverLimit :: Int
ghcLimit = 1800
driverLimit = 300

driverRts :: [String]
driverRts = ["+RTS", "-M512m", "-RTS"]

readUtf8 :: FilePath -> IO Text
readUtf8 f = TE.decodeUtf8With TE.lenientDecode <$> BS.readFile f

-- ---------------------------------------------------------------------------
-- Unit tests

convertText :: Options -> Text -> Either Text Text
convertText opts src = case fromHs opts "T.hs" src of
  Left skip -> Left (skipCategory skip)
  Right r -> Right (cvText (rsConverted r))

h2010 :: Options
h2010 = defaultOptions { optParse = defaultParseOptions { poLanguage = Just Haskell2010 } }

-- | The declarations of a module, converted; the module line is dropped.
body :: Options -> [Text] -> Either Text [Text]
body opts ls = filter (not . T.null) . drop 1 . T.lines <$> convertText opts (T.unlines ("module T where" : ls))

unitTests :: TestTree
unitTests = testGroup "unit"
  [ testCase "negation scope" $ do
      negationScope [] @?= NegScope 0
      negationScope [Just (Fix 7 AssocL), Just (Fix 6 AssocL), Just (Fix 7 AssocL)] @?= NegScope 1
      negationScope [Just (Fix 8 AssocR), Just (Fix 7 AssocL)] @?= NegScope 2
      negationScope [Just (Fix 6 AssocL)] @?= NegScope 0
      negationScope [Just (Fix 9 AssocL), Nothing] @?= NegUnknown 1
      negationScope [Just (Fix 4 AssocN), Nothing] @?= NegScope 0
  , testCase "fixity file" $ do
      parseFixityFile "infixl 6 +., -.  -- comment\n\ninfixr 5 `cons`\ninfix <=>\n"
        @?= Right (M.fromList [("+.", Fix 6 AssocL), ("-.", Fix 6 AssocL), ("cons", Fix 5 AssocR), ("<=>", Fix 9 AssocN)])
      either (const True) (const False) (parseFixityFile "infixl\n") @?= True
  , testCase "Haskell 2010 negation gets parentheses" $
      body h2010 ["t a b c = - a * b + c", "u a b = - a `div` b", "v a = - a ^ 2 == a", "w a b = (- a) * b"]
        @?= Right ["fn t(a, b, c) = -(a * b) + c", "fn u(a, b) = -(a `div` b)", "fn v(a) = -(a ^ 2) == a", "fn w(a, b) = (-a) * b"]
  , testCase "LexicalNegation source keeps its negations" $
      body (withExts ["LexicalNegation"]) ["t a b = -a * b"] @?= Right ["fn t(a, b) = -a * b"]
  , testCase "a local binder shadows a known operator" $
      body h2010 ["t a b = - a * b where (*) = const"]
        @?= Right ["fn t(a, b) = -(a * b)", "  where {", "    fn (*)() = const", "  }"]
  , testCase "a local fixity declaration decides" $
      body h2010 ["t a b = - a <+> b", "  where", "    infixl 5 <+>", "    (<+>) = (+)"]
        @?= Right ["fn t(a, b) = -a <+> b", "  where {", "    infixl 5 <+>", "    fn (<+>)() = (+)", "  }"]
  , testCase "unknown fixity: the module is left alone" $ do
      body h2010 ["import X ((<%>))", "t a b = - a <%> b"] @?= Left "negation-unknown-fixity"
      -- the operator does not decide when the scope has already ended
      body h2010 ["import X ((<%>))", "t a b = - a + b <%> a"] @?= Right ["import X ((<%>))", "fn t(a, b) = -a + b <%> a"]
  , testCase "a name hidden from the Prelude is not looked up in the built-in table" $ do
      body h2010 ["import Prelude hiding ((*))", "import X ((*))", "t a b = - a * b"] @?= Left "negation-unknown-fixity"
      body h2010 ["import Prelude hiding ((+))", "import X ((+))", "t a b = - a * b"]
        @?= Right ["import Prelude hiding ((+))", "import X ((+))", "fn t(a, b) = -(a * b)"]
  , testCase "user fixities" $
      body h2010 { optConvert = ConvertOptions (M.fromList [("<%>", Fix 7 AssocL)]) } ["t a b = - a <%> b"]
        @?= Right ["fn t(a, b) = -(a <%> b)"]
  , testCase "fixities follow the imports" $ do
      let neg imports decl = body h2010 (imports ++ [decl])
          decls n = fmap (drop n)
      -- the same name, another fixity, depending on the module it comes from
      decls 2 (neg ["import Data.List ((\\\\))", "import Data.Bits"] "t a b c = (- a .^. b, - a .&. b, - a \\\\ c)")
        @?= Right ["fn t(a, b, c) = (-a .^. b, -(a .&. b), -a \\\\ c)"]
      decls 1 (neg ["import Data.Map"] "t a b = - a \\\\ b") @?= Right ["fn t(a, b) = -(a \\\\ b)"]
      neg ["import Data.List", "import Data.Map"] "t a b = - a \\\\ b" @?= Left "negation-unknown-fixity"
      neg ["import Data.Aeson", "import Control.Lens"] "t a b = - a .= b" @?= Left "negation-unknown-fixity"
      -- an import list without the operator, a hiding list with it, a qualified import
      neg ["import Data.Bits ((.|.))"] "t a b = - a .&. b" @?= Left "negation-unknown-fixity"
      neg ["import Data.Bits hiding ((.&.))", "import Y"] "t a b = - a .&. b" @?= Left "negation-unknown-fixity"
      neg ["import qualified Data.Bits as B"] "t a b = - a .&. b" @?= Left "negation-unknown-fixity"
      decls 1 (neg ["import qualified Data.Bits as B"] "t a b = - a B..&. b") @?= Right ["fn t(a, b) = -(a B..&. b)"]
      -- named in the import list of its module: an unknown import next to it changes nothing
      decls 2 (neg ["import Data.Bits ((.&.))", "import Z"] "t a b = - a .&. b") @?= Right ["fn t(a, b) = -(a .&. b)"]
      -- not imported from its module, but an unknown module may export it again
      decls 1 (neg ["import Z"] "t a b = - a `shiftL` b") @?= Right ["fn t(a, b) = -(a `shiftL` b)"]
      -- unless well-known modules disagree about it (Data.Bits and QuickCheck)
      neg ["import Z"] "t a b = - a .&. b" @?= Left "negation-unknown-fixity"
  , testCase "fixity resolution" $ do
      let view m items = ImportView m m False items
      resolveFixity [view "Prelude" ImportAll] Nothing "+" @?= Resolved (Fix 6 AssocL)
      resolveFixity [view "Prelude" ImportAll, view "Data.List" ImportAll] Nothing "\\\\" @?= Resolved (Fix 5 AssocN)
      resolveFixity [view "Prelude" ImportAll, view "Data.Map" (ImportOnly ["\\\\"] False)] Nothing "\\\\" @?= Resolved (Fix 9 AssocL)
      resolveFixity [view "Prelude" ImportAll, view "Data.List" ImportAll, view "Data.Set" ImportAll] Nothing "\\\\" @?= Conflicting
      resolveFixity [view "Prelude" ImportAll, view "Data.Bits" (ImportHiding [".&."])] Nothing ".&." @?= NotVisible
      resolveFixity [view "Prelude" ImportAll, view "Data.Bits" (ImportHiding [".&."]), view "X" ImportAll] Nothing ".&." @?= Replaced
      resolveFixity [view "Prelude" ImportAll] Nothing "<%>" @?= NotVisible
      resolveFixity [view "Prelude" ImportAll, view "X" ImportAll] Nothing "<%>" @?= NotKnown
      resolveFixity [ImportView "Data.Bits" "B" True ImportAll] (Just "B") ".&." @?= Resolved (Fix 7 AssocL)
      resolveFixity [ImportView "Data.Bits" "B" True ImportAll] Nothing ".&." @?= NotVisible
  , testCase "a module with a lexical extension is converted, CPP from the settings included" $ do
      either Just (const Nothing) (convertText defaultOptions "{-# LANGUAGE MagicHash #-}\nmodule T where\n") @?= Nothing
      either Just (const Nothing) (convertText (withExts ["CPP"]) "module T where\nf = 1\n") @?= Nothing
  , testCase "CPP: directives between top-level items are copied" $
      cpp [ "import A", "#if X", "import B", "#else", "import C", "#endif", ""
          , "f :: Int", "#ifdef Y", "f = 1", "#else", "f = 2", "#endif" ]
        @?= Right [ "import A", "#if X", "import B", "#else", "import C", "#endif"
                  , "f : Int", "#ifdef Y", "let f = 1", "#else", "let f = 2", "#endif" ]
  , testCase "CPP: directives between the items of a body, between alternatives and between statements" $
      cpp [ "class C a where", "  m :: a", "#if X", "  n :: a", "#endif"
          , "g x = case x of", "#if X", "  1 -> 2", "#endif", "  _ -> 3"
          , "h = do", "  a", "#if X", "  b", "#endif", "  c"
          , "k x = y", "  where", "#if X", "    y = x", "#else", "    y = 0", "#endif" ]
        @?= Right [ "class C<a> {", "  m : a", "#if X", "  n : a", "#endif", "}"
                  , "fn g(x) = match (x) {", "#if X", "  1 -> 2", "#endif", "  _ -> 3", "}"
                  , "fn h() {", "  a", "#if X", "  b", "#endif", "  c", "}"
                  , "fn k(x) = y", "  where {", "#if X", "    let y = x", "#else", "    let y = 0", "#endif", "  }" ]
  , testCase "CPP: a directive anywhere else keeps its declaration as Haskell" $ do
      cpp ["k = x +", "#if X", "  1", "#else", "  2", "#endif", "l = 1"]
        @?= Right ["[hs|", "k = x +", "#if X", "  1", "#else", "  2", "#endif", "|]", "let l = 1"]
      cpp ["data D = A", "#if X", "  | B", "#endif", "l = 1"]
        @?= Right ["[hs|", "data D = A", "#if X", "  | B", "#endif", "|]", "let l = 1"]
      -- the two branches do not read as one declaration
      cpp ["f :: Int -> Int", "f x =", "#if X", "  x", "#else", "  let y = x", "  in y", "#endif", "", "g = 1"]
        @?= Right ["f : Int -> Int", "[hs|", "f x =", "#if X", "  x", "#else", "  let y = x", "  in y", "#endif", "|]", "let g = 1"]
  , testCase "CPP: a macro that is not a single token keeps the declarations that use it as Haskell" $
      cpp ["#define TWICE(x) (x + x)", "#define ONE 1", "l = TWICE(1)", "m = ONE + 1"]
        @?= Right ["#define TWICE(x) (x + x)", "#define ONE 1", "[hs|", "l = TWICE(1)", "|]", "let m = ONE + 1"]
  , testCase "CPP: an import after the declarations of another branch" $
      cpp ["#if X", "f = 1", "#endif", "#if Y", "import D", "#endif"]
        @?= Right ["#if X", "let f = 1", "#endif", "#if Y", "[hs|", "import D", "|]", "#endif"]
  , testCase "CPP: what is not converted, with the reason" $ do
      let reason = either id (const "converted") . convertText defaultOptions . T.unlines . ("{-# LANGUAGE CPP #-}" :)
      reason ["module T", "  ( f", "#if X", "  , g", "#endif", "  ) where", "f = 1"] @?= "cpp: directive inside the module header"
      reason ["module T where", "import A", "  ( f", "#if X", "  , g", "#endif", "  )"] @?= "cpp: directive inside an import"
      reason ["module T where", "#include \"Other.hs\""] @?= "cpp: #include of Haskell source"
      reason ["#if X", "module T where", "#else", "module T (f) where", "#endif", "f = 1"] @?= "cpp: several module headers"
      -- a conditional that begins between two declarations and ends inside one
      reason ["module T where", "#if X", "f x = y", "#else", "f x = z", "#endif", "  where y = x"] @?= "cpp: directive inside a function or value definition"
  , testCase "CPP: the pieces of a file" $ do
      splitPieces "a\n#if X\n#define F(x) \\\n  x\nb\n #if\n#endif\n"
        @?= [Code 1 ["a"], Directives 2 ["#if X", "#define F(x) \\", "  x"], Code 5 ["b", " #if"], Directives 7 ["#endif"]]
      riskyMacros (macrosOf "#define A 1\n#define B(x) x\n#define C a b\n#define D\n") @?= ["B", "C", "D"]
      includesOf "#include \"a.h\"\n#include <b.h>\n# include \"c.hs\"\n" @?= ["a.h", "c.hs"]
      looseMinus ["f = a - b", "g = \"x-y\" -- -", "h = a-b"] @?= Nothing
      looseMinus ["f = a - b", "g = (- b)"] @?= Just 1
      looseMinus ["f = a -b"] @?= Just 0
  , testCase "CPP: the round trip runs the preprocessor on both sides" $ do
      let src = T.unlines
            [ "{-# LANGUAGE CPP #-}", "module T where", "#define ONE 1", "f :: Int"
            , "#if __GLASGOW_HASKELL__ >= 800", "f = ONE + 1", "#else", "f = 2", "#endif"
            , "g = x +", "#if MIN_VERSION_base(4,0,0)", "  1", "#else", "  2", "#endif" ]
      case fromHs defaultOptions "T.hs" src of
        Left skip -> assertFailure (T.unpack (describeSkip skip))
        Right r -> do
          -- without the preprocessor there is nothing to compare
          case roundTrip defaultOptions "T.hs" r of
            NotPreprocessed _ -> pure ()
            other -> assertFailure (show other)
          ok <- roundTripIO defaultOptions "T.hs" r
          ok @?= RoundTripOk
          -- a change in the branch that is compiled is noticed, one in the other branch is not
          let change old new = r { rsConverted = (rsConverted r) { cvText = T.replace old new (cvText (rsConverted r)) } }
          live <- roundTripIO defaultOptions "T.hs" (change "ONE + 1" "ONE + 2")
          assertBool (show live) (case live of { AstDiffers _ -> True; _ -> False })
          dead <- roundTripIO defaultOptions "T.hs" (change "let f = 2" "let f = 3")
          dead @?= RoundTripOk
  , testCase "MagicHash and unboxed tuples and sums" $ do
      roundTripped (withExts ["MagicHash", "UnboxedTuples", "UnboxedSums"])
        ["f x# = (# x#, 1# #)", "g :: (# Int | Bool #) -> Int#", "g (# _ | #) = -1#", "g (# | _ #) = 'c'# `seq` 2#", "h = (# #)"]
        @?= Right ["fn f(x#) = (# x#, 1# #)", "g : (# Int | Bool #) -> Int#", "fn g((# _ | #)) = -1#", "fn g((# | _ #)) = 'c'# `seq` 2#", "let h = (##)"]
  , testCase "an operator that starts with a hash keeps away from the parenthesis" $
      roundTripped (withExts ["UnboxedTuples"]) ["t = (x # )", "u = ( # x)", "v = ( #. ) 1 2"]
        @?= Right ["let t = (x # )", "let u = ( # x)", "let v = ( #.)(1, 2)"]
  , testCase "overloaded labels" $ do
      roundTripped (withExts ["OverloadedLabels"]) ["t = f #name (#a # #b)"] @?= Right ["let t = f(#name, #a # #b)"]
      -- next to unboxed tuples `(#` cannot be followed by a label
      roundTripped (withExts ["OverloadedLabels", "UnboxedTuples"]) ["t = f #name"] @?= Right ["let t = f( #name)"]
  , testCase "unboxed tuple sections" $
      roundTripped (withExts ["UnboxedTuples", "TupleSections"]) ["s = (# 1, #)", "t = (# , 2 #) 1"]
        @?= Right ["let s = (# 1, #)", "let t = (#, 2 #)(1)"]
  , testCase "the pragmas RULES, ANN and COMPLETE" $ do
      roundTripped defaultOptions
        [ "{-# RULES \"map/map\" forall f g xs. map f (map g xs) = map (f . g) xs #-}"
        , "{-# RULES", "\"a\" [2] forall (x :: Int) y. foo x y = bar y", "\"b\" [~1] foo2 = bar", "  #-}"
        , "{-# RULES \"tv\" forall a. forall (x :: a). idd x = x #-}" ]
        @?= Right [ "{-# RULES \"map/map\" forall f g xs. map(f, map(g, xs)) = map(f . g, xs) #-}"
                  , "{-# RULES", "\"a\" [2] forall (x : Int) y. foo(x, y) = bar(y)", "\"b\" [~1] foo2 = bar", "  #-}"
                  , "{-# RULES \"tv\" forall a. forall (x : a). idd(x) = x #-}" ]
      -- a rule that is never active has no curly form
      roundTripped defaultOptions ["{-# RULES \"never\" [~] forall x. idd x = x #-}"]
        @?= Right ["[hs|", "{-# RULES \"never\" [~] forall x. idd x = x #-}", "|]"]
      roundTripped defaultOptions ["{-# ANN f (Just \"note\") #-}", "{-# ANN type T \"note\" #-}", "{-# ANN module \"note\" #-}"]
        @?= Right ["{-# ANN f (Just(\"note\")) #-}", "{-# ANN type T \"note\" #-}", "{-# ANN module \"note\" #-}"]
      roundTripped (withExts ["PatternSynonyms"]) ["{-# COMPLETE P, Q :: T #-}", "{-# SPECIALIZE", "    f :: Double -> Double #-}"]
        @?= Right ["{-# COMPLETE P, Q : T #-}", "{-# SPECIALIZE f : Double -> Double #-}"]
  , testCase "kind applications, families without equations or with an operator name, promoted operators" $
      roundTripped (withExts ["TypeFamilies", "DataKinds", "PolyKinds", "TypeApplications", "TypeOperators"])
        [ "k :: T @Type Int -> Proxy @k a", "k = undefined", "type family F a where {}", "type family (+) a b"
        , "type instance (+) a b = Int", "type instance PK @k a = Int", "ff :: '(:) a b -> '[ 'Just 'True ]", "ff = undefined" ]
        @?= Right [ "let k: T@Type<Int> -> Proxy@k<a> = undefined", "type family F<a> where {}", "type family (+)<a, b>"
                  , "type instance (+)<a, b> = Int", "type instance PK@k<a> = Int", "let ff: '(::)<a, b> -> '[ 'Just<'True>] = undefined" ]
  , testCase "a splice as the first type argument keeps away from the bracket" $
      roundTripped (withExts ["TemplateHaskell"]) ["a = (x :: Gen $ty)", "b = (x :: Gen ($ty -> Int))"]
        @?= Right ["let a = (x : Gen< $ty>)", "let b = (x : Gen< $ty -> Int>)"]
  , testCase "implicit parameters" $ do
      roundTripped (withExts ["ImplicitParams"]) ["t :: (?x :: Int, Show a) => a -> Int", "t _ = let ?y = ?x in u", "v = do { let { ?x = 1 }; w }"]
        @?= Right ["fn t(_: a): Int where (?x : Int), Show<a> = { let ?y = ?x; u }", "fn v() { let ?x = 1; w }"]
      -- two at once are bound side by side, which a block cannot say
      roundTripped (withExts ["ImplicitParams"]) ["t = let { ?x = 1; ?y = 2 } in u"] @?= Right ["[hs|", "t = let { ?x = 1; ?y = 2 } in u", "|]"]
  , testCase "linear arrows" $
      roundTripped (withExts ["LinearTypes", "GADTs"]) ["t :: a %1 -> b %m -> (c %'Many -> d)", "t = u", "data B a where { B :: a %1 -> b -> B a }"]
        @?= Right ["let t: a %1 -> b %m -> (c %'Many -> d) = u", "data B<a> where {", "  B : a %1 -> b -> B<a>", "}"]
  , testCase "Template Haskell" $ do
      roundTripped (withExts ["TemplateHaskell"]) ["mk ''T", "$(mk 'f)", "$mk2", "t = $(f 'x '(+) ''M.T) + $y + $$(z) + $$w"]
        @?= Right ["$(mk(''T))", "$(mk('f))", "$mk2", "let t = $(f('x, '(+), ''M.T)) + $y + $$(z) + $$w"]
      roundTripped (withExts ["TemplateHaskell"]) ["t = [| f x |]", "u = [t| Maybe Int |]", "v = [p| Just x |]", "w = [|| f x ||]", "q = [d| f :: Int -> Int; f x = x; data T = A |]"]
        @?= Right ["let t = [| f(x) |]", "let u = [t| Maybe<Int> |]", "let v = [p| Just(x) |]", "let w = [|| f(x) ||]"
                  , "let q = [d|", "  fn f(x: Int): Int = x", "  data T = A", "|]"]
      roundTripped (withExts ["TemplateHaskell"]) ["f :: $(t) -> $u", "f $(p) = 1"] @?= Right ["fn f($(p): $(t)): $u = 1"]
  , testCase "quasi-quotes are copied as they stand" $
      roundTripped (withExts ["QuasiQuotes"])
        ["[decls|a b|]", "t :: [ty|Int|]", "t = [sql|select * -- from", "   \"t|] ++ [M.q||]", "f [pat| x y|] = 1"]
        @?= Right ["[decls|a b|]", "let t: [ty|Int|] = [sql|select * -- from", "   \"t|] ++ [M.q||]", "fn f([pat| x y|]) = 1"]
  , testCase "signature and binding become one declaration" $
      body defaultOptions ["f :: Ord a => a -> [a] -> Bool", "f x ys = x `elem` ys", "g :: Int", "g = 1", "h :: Int -> Int", "h 0 = 1", "h n = n"]
        @?= Right [ "fn f(x: a, ys: [a]): Bool where Ord<a> = x `elem` ys", "let g: Int = 1"
                  , "h : Int -> Int", "fn h(0) = 1", "fn h(n) = n" ]
  , testCase "types" $
      body defaultOptions ["type T a = Either String (Maybe a, [a])", "data D a = D { f :: a, g :: Int } | E a (D a)", "newtype N = N (IO ())"]
        @?= Right [ "type T<a> = Either<String, (Maybe<a>, [a])>"
                  , "data D<a> = D { f: a, g: Int } | E(a, D<a>)", "newtype N = N(IO<()>)" ]
  , testCase "expressions" $
      body defaultOptions ["t xs = case xs of { [] -> 0; (y : _) -> y }", "u = \\x y -> x + y", "v m = do { x <- m; let { y = x }; pure y }", "w = read @Int \"1\""]
        @?= Right [ "fn t(xs) = match (xs) {", "  [] -> 0", "  (y :: _) -> y", "}", "let u = (x, y) => x + y"
                  , "fn v(m) {", "  let x <- m", "  let y = x", "  pure(y)", "}", "let w = read@Int(\"1\")" ]
  , testCase "declarations outside the subset stay raw" $
      body (withExts ["DatatypeContexts"]) ["data G = (:+) Int Int", "data Eq a => H a = H a"]
        @?= Right ["[hs|", "data G = (:+) Int Int", "|]", "[hs|", "data Eq a => H a = H a", "|]"]
  , testCase "typed holes, equality constraints, type arguments of patterns" $
      body defaultOptions
        [ "h xs = map _ xs", "e :: (a ~ b, Eq a) => a -> b -> Bool", "e x y = x == y"
        , "p (Just @t x) = (x :: t)", "q (Nothing @Int) = 0" ]
        @?= Right [ "fn h(xs) = map((_), xs)", "fn e(x: a, y: b): Bool where a ~ b, Eq<a> = x == y"
                  , "fn p(Just@t(x)) = (x : t)", "fn q(Nothing@Int()) = 0" ]
  , testCase "rec blocks, SCC pragmas, pragma declarations" $
      body (withExts ["RecursiveDo"])
        [ "k = do", "  rec a <- f b", "      let b = g a", "  pure a"
        , "c x = {-# SCC \"c\" #-} x + 1"
        , "{-# DEPRECATED c \"no\" #-}", "{-# SPECIALIZE INLINE d :: Int -> [Int] #-}" ]
        @?= Right [ "fn k() { rec { let a <- f(b); let b = g(a) }; pure(a) }"
                  , "fn c(x) = ({-# SCC \"c\" #-} (x + 1))"
                  , "{-# DEPRECATED c \"no\" #-}", "{-# SPECIALIZE INLINE d : Int -> [Int] #-}" ]
  , testCase "a `-- ^` comment documents the item it follows, and no other" $
      body defaultOptions
        [ "data A = A Int", "data B = B", "  { x :: Int -- ^ the x", "  , y :: Int", "  -- ^ the y", "  }"
        , "f :: Int -- ^ the argument", "  -> Int -- ^ the result", "f = id", "class a <: b where", "  up :: a -> b" ]
        @?= Right [ "data A = A(Int)", "data B", "  = B {", "    x: Int,  //^ the x", "    y: Int,  //^ the y", "  }"
                  , "f : Int  //^ the argument", "  -> Int  //^ the result", "let f = id", "class a <: b {", "  up : a -> b", "}" ]
  , testCase "GADTs and kind signatures" $
      body defaultOptions
        [ "data G a where", "  A, B :: Int -> G Int", "  C :: forall a. Show a => { f :: !a } -> G a", "  deriving (Show)"
        , "data K :: Type -> Type", "type T :: Type -> Type", "newtype N where", "  N :: (Int -> Int) -> N" ]
        @?= Right [ "data G<a> where {", "  A, B : Int -> G<Int>", "  C : forall a. Show<a> => { f: !a } -> G<a>", "}", "  deriving (Show)"
                  , "data K : Type -> Type", "type T : Type -> Type", "newtype N where {", "  N : (Int -> Int) -> N", "}" ]
  , testCase "families and their instances" $
      body (withExts ["TypeFamilies", "TypeFamilyDependencies", "DataKinds"])
        [ "type family F a :: Type", "type instance F [a] = a", "type family G a = r | r -> a"
        , "type family a + b where", "  'Z + n = n", "  forall m n. 'S m + n = 'S (m + n)"
        , "data family D a", "data instance D Int = DI Int | DN", "newtype instance D Bool where", "  DB :: Bool -> D Bool"
        , "type role R nominal _", "data R a b = R" ]
        @?= Right [ "type family F<a> : Type", "type instance F<[a]> = a", "type family G<a> = r | r -> a"
                  , "type family a + b where {", "  'Z + n = n", "  forall m n. 'S<m> + n = 'S<(m + n)>", "}"
                  , "data family D<a>", "data instance D<Int> = DI(Int) | DN", "newtype instance D<Bool> where {", "  DB : Bool -> D<Bool>", "}"
                  , "type role R nominal _", "data R<a, b> = R" ]
  , testCase "class and instance bodies" $
      body (withExts ["TypeFamilies", "FunctionalDependencies", "DefaultSignatures"])
        [ "class C a b | a -> b, b -> a where", "  type T a :: Type", "  type T a = Int", "  data D a", "  m :: a -> b"
        , "  default m :: Show a => a -> b", "  m = undefined"
        , "instance C Int Bool where", "  type T Int = Bool", "  data D Int = DInt", "  m _ = True" ]
        @?= Right [ "class C<a, b> | a -> b, b -> a {", "  type T<a> : Type", "  type T<a> = Int", "  data D<a>", "  m : a -> b"
                  , "  default m : Show<a> => a -> b", "  let m = undefined", "}"
                  , "instance C<Int, Bool> {", "  type T<Int> = Bool", "  data D<Int> = DInt", "  fn m(_) = True", "}" ]
  , testCase "standalone deriving" $
      body (withExts ["StandaloneDeriving", "DerivingStrategies", "DerivingVia"])
        [ "deriving instance Show T", "deriving stock instance Eq a => Eq (B a)", "deriving newtype instance Num A"
        , "deriving anyclass instance C T", "deriving via (Sum Int) instance {-# OVERLAPPING #-} Monoid S" ]
        @?= Right [ "instance deriving Show<T>", "instance deriving stock Eq<a> => Eq<B<a>>", "instance deriving newtype Num<A>"
                  , "instance deriving anyclass C<T>", "instance deriving via (Sum<Int>) {-# OVERLAPPING #-} Monoid<S>" ]
  , testCase "pattern synonyms" $
      body (withExts ["PatternSynonyms", "ViewPatterns"])
        [ "pattern P :: a -> b -> (a, b)", "pattern P x y = (x, y)", "pattern x :> y <- (x, y)", "pattern R {a, b} = (a, b)"
        , "pattern Q n <- (f -> Just n) where", "  Q n = g n", "pattern Z <- 0 where", "  Z = 0"
        , "pattern S, T :: () => Show a => a -> U", "{-# COMPLETE P #-}" ]
        @?= Right [ "pattern P : a -> b -> (a, b)", "pattern P(x, y) = (x, y)", "pattern (:>)(x, y) <- (x, y)", "pattern R { a, b } = (a, b)"
                  , "pattern Q(n) <- (f -> Just(n)) where {", "  fn Q(n) = g(n)", "}", "pattern Z <- 0 where {", "  fn Z() = 0", "}"
                  , "pattern S, T : () => Show<a> => a -> U", "{-# COMPLETE P #-}" ]
  , testCase "foreign and default declarations" $
      body defaultOptions
        [ "foreign import ccall unsafe \"math.h sin\" c_sin :: Double -> Double", "foreign import ccall \"&\" (+++) :: Ptr Int"
        , "foreign export ccall hsAdd :: Int -> Int -> Int", "default (Integer, Double)"
        , "foreign import ccall unsafe", "    \"math.h cos\" -- the cosine", "    c_cos :: Double -> Double" ]
        @?= Right [ "foreign import ccall unsafe \"math.h sin\" c_sin : Double -> Double", "foreign import ccall \"&\" (+++) : Ptr<Int>"
                  , "foreign export ccall hsAdd : Int -> Int -> Int", "default (Integer, Double)"
                  , "foreign import ccall unsafe \"math.h cos\" c_cos : Double -> Double", "// the cosine" ]
  , testCase "the comparer sees a wrong negation scope" $ do
      tampered h2010 "t a b = - a * b\n" "-(a * b)" "-a * b" @?= True
      tampered h2010 "t a b c = a + b * c\n" "a + b * c" "(a + b) * c" @?= True
      tampered h2010 "t a b c = (a + b) * c\n" "(a + b) * c" "a + b * c" @?= True
      tampered h2010 "t a = [a, 1]\n" "1]" "2]" @?= True
      tampered h2010 "t :: Maybe (Maybe Int)\nt = Nothing\n" "Maybe<Maybe<Int>>" "Maybe<Maybe, Int>" @?= True
      tampered h2010 "t a = do { let { x = a }; let { x = 1 }; x }\n" "zzz" "zzz" @?= False
  , testCase "comments" $
      body defaultOptions ["-- | doc", "-- more", "x :: Int", "x = 1 -- end", "{- block -}", "data C = A -- ^ a", "       | B"]
        @?= Right ["/// doc", "/// more", "let x: Int = 1  // end", "/* block */", "data C", "  = A  //^ a", "  | B"]
  ]
  where
    withExts es = defaultOptions { optParse = defaultParseOptions { poExtensions = es } }
    -- the body of a module with CPP
    cpp ls = filter (not . T.null) . drop 2 . T.lines <$> convertText defaultOptions (T.unlines ("{-# LANGUAGE CPP #-}" : "module T where" : ls))

-- | 'body' for declarations that also have to pass the round trip.
roundTripped :: Options -> [Text] -> Either Text [Text]
roundTripped opts ls = case fromHs opts "T.hs" src of
  Left skip -> Left (skipCategory skip)
  Right r -> case roundTrip opts "T.hs" r of
    RoundTripOk -> body opts ls
    other -> Left (T.pack (show other))
  where src = T.unlines ("module T where" : ls)

-- | Convert, change the curly text, and tell whether the round trip
-- notices.
tampered :: Options -> Text -> Text -> Text -> Bool
tampered opts decls old new = case fromHs opts "T.hs" ("module T where\n" <> decls) of
  Left _ -> error "tampered: not converted"
  Right r ->
    let cv = rsConverted r
        text = cvText cv
    in if old /= new && not (old `T.isInfixOf` text) then error ("tampered: no " ++ show old ++ " in " ++ show text)
       else case roundTrip opts "T.hs" r { rsConverted = cv { cvText = T.replace old new text } } of
         RoundTripOk -> False
         _ -> True

-- ---------------------------------------------------------------------------
-- The hand-written corpus

-- | Files that from-hs has to leave alone, with the reason.
expectedSkips :: [(FilePath, Text)]
expectedSkips =
  [ ("NegationRaw.hs", "negation-in-raw-block")
  , ("NegationUnknown.hs", "negation-unknown-fixity")
  ]

handwrittenTest :: FilePath -> TestTree
handwrittenTest name = testCase name $ do
  r <- runFile (const (pure defaultOptions)) ("test/corpus" </> name)
  case (lookup name expectedSkips, frOutcome r) of
    (Nothing, Pass) -> pure ()
    (Just cat, NotConverted skip) -> skipCategory skip @?= cat
    (_, o) -> assertFailure (describeOutcome o)

describeOutcome :: Outcome -> String
describeOutcome o = case o of
  Pass -> "round trip equivalent"
  NotConverted s -> "not converted: " ++ T.unpack (describeSkip s)
  CurlyRejects ds -> "curly rejects the result:\n" ++ concatMap (T.unpack . snd) (take 3 ds)
  GhcRejects m -> "GHC rejects the emitted Haskell:\n" ++ m
  Differs d -> "the round trip differs:\n" ++ d
  Crashed m -> "exception: " ++ m
  Unverified m -> "converted, not compared: " ++ m

handwrittenEndToEnd :: FilePath -> [FilePath] -> TestTree
handwrittenEndToEnd work names = testCaseInfo "hand-written corpus, compiled and run" $ do
  let files = [n | n <- names, n `notElem` map fst expectedSkips]
  srcs <- forM files $ \n -> (,) (dropExtension n) <$> readUtf8 ("test/corpus" </> n)
  rs <- endToEnd (work </> "e2e-handwritten") [] defaultOptions srcs
  let bad = [n ++ ": " ++ describeRun r | (n, r) <- rs, r /= SameOutput]
  unless (null bad) (assertFailure (unlines bad))
  pure (show (length rs) ++ " programs print the same before and after the round trip")

-- ---------------------------------------------------------------------------
-- End to end: compile and run both sides

data Run
  = SameOutput
  | NotConvertedRun Text
  | OriginalDoesNotCompile
  | RoundTripDoesNotCompile String   -- ^ a failure: the original compiles
  | OutputDiffers String String
  | NoMain
  deriving (Eq, Show)

describeRun :: Run -> String
describeRun r = case r of
  SameOutput -> "same output"
  NotConvertedRun c -> "not converted: " ++ T.unpack c
  OriginalDoesNotCompile -> "the original does not compile"
  RoundTripDoesNotCompile m -> "the round trip does not compile:\n" ++ m
  OutputDiffers a b -> "outputs differ\n--- original\n" ++ a ++ "--- round trip\n" ++ b
  NoMain -> "no main"

-- | @endToEnd dir ghcFlags options programs@: every program is a @Main@
-- module.  Program /i/ is renamed to module @A/i/@, converted to curly and
-- back to Haskell as module @B/i/@; all modules are compiled in one run of
-- GHC and one driver runs every @main@ in turn.
endToEnd :: FilePath -> [String] -> Options -> [(String, Text)] -> IO [(String, Run)]
endToEnd dir flags opts programs = do
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir
  prepared <- forM (zip [0 :: Int ..] programs) $ \(i, (name, src)) -> do
    let a = "A" ++ show i
        b = "B" ++ show i
    case renameMain (T.pack a) src of
      Nothing -> pure (name, i, Left NoMain)
      Just srcA -> do
        TIO.writeFile (dir </> a <.> "hs") srcA
        case fromHs opts (a <.> "hs") srcA of
          Left skip -> pure (name, i, Left (NotConvertedRun (skipCategory skip)))
          Right res -> do
            let curly = cvText (rsConverted res)
            TIO.writeFile (dir </> a <.> "curly") curly
            case toHs (a <.> "curly") curly of
              Left ds -> pure (name, i, Left (RoundTripDoesNotCompile ("curly: " ++ concatMap (T.unpack . snd) (take 2 ds))))
              Right hs -> do
                TIO.writeFile (dir </> b <.> "hs") (T.replace ("module " <> T.pack a) ("module " <> T.pack b) hs)
                pure (name, i, Right ())
  let live = [i | (_, i, Right ()) <- prepared]
      sources = concat [["A" ++ show i <.> "hs", "B" ++ show i <.> "hs"] | i <- live]
      ghc args = runTimed ghcLimit ((proc "ghc" args) { cwd = Just dir }) ""
      base = ["-v0", "-w", "-O0", "-rtsopts", "-outputdir", "obj"] ++ flags
  (_, _, errs) <- if null sources then pure (ExitSuccess, "", "")
                  else ghc (["--make", "-fkeep-going", "-j2"] ++ base ++ sources)
  writeFile (dir </> "compile.log") errs
  built <- fmap M.fromList $ forM live $ \i -> do
    okA <- doesFileExist (dir </> "obj" </> "A" ++ show i <.> "o")
    okB <- doesFileExist (dir </> "obj" </> "B" ++ show i <.> "o")
    pure (i, (okA, okB))
  let runnable = [i | i <- live, M.lookup i built == Just (True, True)]
      driver = unlines $
        [ "module Main (main) where"
        , "import qualified Control.Exception as E"
        , "import System.IO" ]
        ++ concat [["import qualified A" ++ show i, "import qualified B" ++ show i] | i <- runnable]
        ++ [ "sect :: String -> IO () -> IO ()"
           , "sect n act = do"
           , "  putStrLn (\"\\n@@SECTION \" ++ n)"
           , "  r <- E.try act"
           , "  case r of"
           , "    Left e -> putStrLn (\"EXCEPTION: \" ++ show (e :: E.SomeException))"
           , "    Right () -> pure ()"
           , "  hFlush stdout"
           , "main :: IO ()"
           , "main = do"
           , "  hSetEncoding stdout utf8"
           , "  pure ()" ]
        ++ concat [["  sect \"A" ++ show i ++ "\" A" ++ show i ++ ".main", "  sect \"B" ++ show i ++ "\" B" ++ show i ++ ".main"] | i <- runnable]
  outputs <- if null runnable then pure M.empty else do
    writeFile (dir </> "Driver.hs") driver
    (code, _, derr) <- ghc (["--make"] ++ base ++ ["Driver.hs", "-o", "driver"])
    when (code /= ExitSuccess) (assertFailure ("the driver does not compile:\n" ++ derr))
    (_, out, _) <- runTimed driverLimit ((proc (dir </> "driver") driverRts) { cwd = Just dir }) ""
    pure (sections out)
  pure
    [ (name, result)
    | (name, i, st) <- prepared
    , let result = case st of
            Left r -> r
            Right () -> case M.lookup i built of
              Just (False, _) -> OriginalDoesNotCompile
              Just (True, False) -> RoundTripDoesNotCompile (relevant ("B" ++ show i ++ ".hs") errs ++ relevant ("A" ++ show i ++ ".curly") errs)
              _ ->
                let oa = M.findWithDefault "<missing>" ("A" ++ show i) outputs
                    ob = M.findWithDefault "<missing>" ("B" ++ show i) outputs
                in if oa == ob then SameOutput else OutputDiffers oa ob
    ]
  where
    relevant tag errs = unlines (take 12 (dropWhile (not . (tag `isInfixOf`)) (lines errs)))
    sections out = M.fromList (go (lines out))
      where
        go ls = case dropWhile (not . ("@@SECTION " `isPrefixOf`)) ls of
          [] -> []
          (h : rest) -> let (bodyLines, more) = break ("@@SECTION " `isPrefixOf`) rest
                        in (drop 10 h, unlines (reverse (dropWhile null (reverse bodyLines)))) : go more

-- | Rename @module Main@; 'Nothing' if the file is another module.  A file
-- without a header gets one.
renameMain :: Text -> Text -> Maybe Text
renameMain new src
  | any ("module Main" `T.isPrefixOf`) ls =
      Just (T.unlines [maybe l (\r -> "module " <> new <> r) (T.stripPrefix "module Main" l) | l <- ls])
  | any ("module " `T.isPrefixOf`) ls = Nothing
  | otherwise = Nothing
  where ls = T.lines src

-- ---------------------------------------------------------------------------
-- Real sources

data Corpus = Corpus
  { cpName    :: String
  , cpFiles   :: IO [FilePath]
  , cpOptions :: FilePath -> IO Options
  , cpKnown   :: [(String, Text)]   -- ^ path suffix and failure category of known failures
  }

fromCabal :: FilePath -> IO Options
fromCabal file = do
  (lang, exts) <- cabalSettings file
  dirs <- cabalIncludeDirs file
  pure defaultOptions { optParse = defaultParseOptions { poLanguage = lang, poExtensions = exts }, optIncludeDirs = dirs }

negationDir :: FilePath
negationDir = "test/data/negation"

-- | The negation cases are written by hand in @test/data/negation/*.cases@:
--
-- > @@ <id> | <variants> | <mode> [| extensions, separated by commas]
-- > <Haskell code>
--
-- A variant is @LN@ (LexicalNegation), @H10@ (no extension that concerns
-- negation), @NL@ (NegativeLiterals) or @LN+NL@; every variant of a case is
-- one module @<id>.<variant>.hs@.  In mode @raw@ the code is the module
-- body.  In mode @sym@ it defines @t@, a value of the symbolic number type
-- of @lib/Sym.hs@, and the module prints it; @ops@ is @sym@ with the
-- operators of @lib/Ops.hs@ in scope.  Lines that start with @#!@ in front
-- of the first case are comments.
negationModules :: Text -> [(FilePath, Text)]
negationModules file =
  [ (T.unpack (ident <> "." <> variant) <.> "hs", moduleText variant)
  | (header, bodyLines) <- cases (T.splitOn "\n" file)
  , let fields = map T.strip (T.splitOn "|" (T.drop 2 header))
  , (ident : variants : mode : more) <- [fields]
  , let exts = case more of
          (e : _) | not (T.null e) -> map T.strip (T.splitOn "," e)
          _ -> []
        body = T.intercalate "\n" (dropWhileEnd (T.null . T.strip) bodyLines) <> "\n"
        hasSignature = any (\l -> maybe False (("::" `T.isPrefixOf`) . T.stripStart) (T.stripPrefix "t" l)) (T.lines body)
        moduleText variant =
          let pragmas = T.concat ["{-# LANGUAGE " <> e <> " #-}\n" | e <- variantExtensions variant ++ exts]
          in if mode == "raw" then pragmas <> body else T.concat
               [ pragmas, "module Main (main) where\nimport Prelude hiding ((^), (**), mod, div)\nimport Sym\n"
               , if mode == "ops" then "import Ops\n" else ""
               , if hasSignature then "" else "t :: E\n"
               , body, "main :: IO ()\nmain = print t\n" ]
  , variant <- T.words variants ]
  where
    cases ls = case dropWhile (not . ("@@" `T.isPrefixOf`)) ls of
      [] -> []
      (h : rest) -> let (b, more) = break ("@@" `T.isPrefixOf`) rest in (h, b) : cases more
    variantExtensions v = case v of
      "LN" -> ["LexicalNegation"]
      "NL" -> ["NegativeLiterals"]
      "LN+NL" -> ["LexicalNegation", "NegativeLiterals"]
      _ -> []

-- | Write the modules of the negation cases to a fresh directory; the result
-- is their paths, sorted.
writeNegationCases :: FilePath -> IO [FilePath]
writeNegationCases dir = do
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir
  names <- sort . filter (".cases" `isSuffixOf`) <$> listDirectory negationDir
  modules <- concat <$> mapM (fmap negationModules . readUtf8 . (negationDir </>)) names
  forM_ modules $ \(name, text) -> BS.writeFile (dir </> name) (TE.encodeUtf8 text)
  pure (sort (map ((dir </>) . fst) modules))

-- | The negation cases are compiled as Haskell 2010 against two small
-- modules; their fixity declarations are what a user would give with
-- @--fixities@.
negationOptions :: IO Options
negationOptions = do
  libs <- mapM (readUtf8 . ((negationDir </> "lib") </>)) ["Ops.hs", "Sym.hs"]
  let decls = T.unlines [l | l <- concatMap T.lines libs, "infix" `T.isPrefixOf` l]
  db <- either (\e -> assertFailure ("fixities of the negation cases: " ++ e)) pure (parseFixityFile decls)
  pure defaultOptions { optParse = defaultParseOptions { poLanguage = Just Haskell2010 }, optConvert = ConvertOptions db }

corpora :: FilePath -> [FilePath] -> [Corpus]
corpora work negation =
  [ Corpus "repository (curly-core, curly, curly-lsp, curly-tools)"
      (concat <$> mapM haskellFiles ["../curly-core", "../curly", "../curly-lsp", "src", "app", "test/Main.hs"]) fromCabal []
  , Corpus "negation cases (test/data/negation)"
      (pure negation) (const negationOptions) []
  , Corpus "packages in cabal's download cache"
      (hackageFiles work) fromCabal []
  ]

-- | Unpack the source tarballs cabal has downloaded.  The contents are data:
-- nothing in them is run.
hackageFiles :: FilePath -> IO [FilePath]
hackageFiles work = do
  home <- getHomeDirectory
  let cache = home </> ".cache/cabal/packages"
      dest = work </> "hackage"
  ok <- doesDirectoryExist cache
  if not ok then pure [] else do
    done <- doesDirectoryExist dest
    unless done $ do
      createDirectoryIfMissing True dest
      repos <- listDirectory cache
      forM_ repos $ \repo -> do
        pkgs <- listDirs (cache </> repo)
        forM_ pkgs $ \pkg -> do
          vers <- listDirs (cache </> repo </> pkg)
          forM_ vers $ \ver -> do
            let tarball = cache </> repo </> pkg </> ver </> (pkg ++ "-" ++ ver) <.> "tar.gz"
            there <- doesFileExist tarball
            when there $ do
              _ <- try (runTimed 120 (proc "tar" ["xzf", tarball, "-C", dest]) "") :: IO (Either SomeException (ExitCode, String, String))
              pure ()
    haskellFiles dest
  where
    listDirs d = do
      isDir <- doesDirectoryExist d
      if not isDir then pure [] else do
        ns <- sort <$> listDirectory d
        filterM (\n -> doesDirectoryExist (d </> n)) ns

corpusTests :: FilePath -> [FilePath] -> IORef [String] -> TestTree
corpusTests work negation report = testGroup "real sources" (map one (corpora work negation))
  where
    one c = testCaseInfo (cpName c) $ do
      files <- cpFiles c
      reports <- mapM (runFile (cpOptions c)) files
      let text = renderSummary (cpName c) (summarize reports)
          known f = [cat | (suffix, cat) <- cpKnown c, suffix `isSuffixOf` frPath f]
          failures =
            [ frPath f ++ ": " ++ describeOutcome (frOutcome f)
            | f <- reports
            , case frOutcome f of { Pass -> False; NotConverted _ -> False; Unverified _ -> False; _ -> True }
            , outcomeCategory (frOutcome f) `notElem` known f ]
          unverified = [frPath f ++ ": " ++ m | f <- reports, Unverified m <- [frOutcome f]]
      modifyIORef report (text :)
      writeFile (work </> ("summary-" ++ filter (\ch -> ch == '-' || isDigit ch || ch `elem` ['a' .. 'z']) (map dash (cpName c)) <.> "txt")) text
      unless (null failures) (assertFailure (unlines (take 20 failures) ++ show (length failures) ++ " unexpected failure(s)"))
      pure (text ++ unlines (map ("  not compared: " ++) unverified))
    dash ch = if ch == ' ' then '-' else ch

-- ---------------------------------------------------------------------------
-- The negation cases, compiled and run

negationEndToEnd :: FilePath -> [FilePath] -> TestTree
negationEndToEnd work files = testCaseInfo "negation cases, compiled and run" $ do
  opts <- negationOptions
  srcs <- forM files $ \f -> (,) (takeFileName f) <$> readUtf8 f
  lib <- makeAbsolute (negationDir </> "lib")
  rs <- endToEnd (work </> "e2e-negation") ["-XHaskell2010", "-i" ++ lib] opts srcs
  let count p = length (filter (p . snd) rs)
      -- the accepted difference: a negated literal is
      -- negate (fromInteger n) in Haskell 2010 and fromInteger (-n) in curly;
      -- the symbolic number type of the cases prints which one it was
      classify r = case r of
        OutputDiffers x y
          | normalizeOutput x == normalizeOutput y -> Left ()
        _ -> Right r
      -- the same difference where the output does not show it as a rewrite
      -- of the text: a negative literal pattern compared with a structural
      -- Eq, and a negated literal applied as a function, `(- 1) x`
      knownLiteral n = n `elem`
        [ "pat-desugar-case.H10.hs", "pat-desugar-loose.H10.hs", "pat-desugar-loose.NL.hs", "pat-desugar.H10.hs"
        , "sec-loose-lit.H10.hs", "sec-loose-lit.NL.hs", "sec-space-then-tight.H10.hs", "sec-tight-lit.H10.hs" ]
      rs' = [(n, case r of { OutputDiffers _ _ | knownLiteral n -> Left (); _ -> classify r }) | (n, r) <- rs]
      literal = length [() | (_, Left ()) <- rs']
      bad = [n ++ ": " ++ describeRun r | (n, Right r) <- rs', isFailure r]
      isFailure r = case r of
        RoundTripDoesNotCompile _ -> True
        OutputDiffers _ _ -> True
        _ -> False
      skipped = M.toList (M.fromListWith (++) [(c, [n]) | (n, NotConvertedRun c) <- rs])
      text = unlines $
        [ "negation cases end to end: " ++ show (length rs) ++ " cases, " ++ show (count (== SameOutput)) ++ " print the same on both sides, "
            ++ show literal ++ " differ only by the accepted negative-literal desugaring, "
            ++ show (length bad) ++ " differ otherwise or do not compile after the round trip; "
            ++ show (count (== OriginalDoesNotCompile)) ++ " originals do not compile, "
            ++ show (count (== NoMain)) ++ " are not programs, "
            ++ show (sum (map (length . snd) skipped)) ++ " not converted" ]
        ++ ["    " ++ show (length ns) ++ " not converted: " ++ T.unpack c
              ++ (if "parse" `T.isInfixOf` c || "lexical" `T.isInfixOf` c then "" else " (" ++ unwords (sort ns) ++ ")")
           | (c, ns) <- skipped]
  writeFile (work </> "summary-negation-e2e.txt") text
  unless (null bad) (assertFailure (unlines (take 12 bad) ++ text))
  pure text

-- | Rewrite @negate(fromInteger(n))@ to @fromInteger(-n)@ (and the same for
-- @fromRational@), and drop the source position of an exception message.
normalizeOutput :: String -> String
normalizeOutput = unlines . map line . lines
  where
    line l = case T.stripPrefix "EXCEPTION: " (T.pack l) of
      Just rest -> "EXCEPTION: " ++ T.unpack (T.drop 1 (T.dropWhile (/= ' ') rest))
      Nothing -> go l
    go [] = []
    go str
      | Just rest <- strip "negate(fromInteger(" str, (ds, ')' : ')' : more) <- span isDigit rest, not (null ds) =
          "fromInteger(-" ++ ds ++ ")" ++ go more
      | Just rest <- strip "negate(fromRational(" str, (ds, ')' : ')' : more) <- span (\c -> isDigit c || c == '%') rest, not (null ds) =
          "fromRational(-" ++ ds ++ ")" ++ go more
    go (c : cs) = c : go cs
    strip p str = if p `isPrefixOf` str then Just (drop (length p) str) else Nothing

-- ---------------------------------------------------------------------------
-- curly-core rebuilt from its own round trip

-- | Every module of curly-core is converted to curly and back; the library
-- is compiled from the original sources and from the round trip, and both
-- emitters are run on the same curly files (the converted hand-written
-- corpus and the converted curly-core itself).  Their outputs have to be
-- equal.
selfHost :: FilePath -> [FilePath] -> TestTree
selfHost work handwritten = testCaseInfo "curly-core rebuilt from its round trip emits the same" $ do
  let dir = work </> "selfhost"
      srcRoot = "../curly-core/src"
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  files <- haskellFiles srcRoot
  opts <- fromCabal (srcRoot </> "Curly.hs")
  let exts = poExtensions (optParse opts)
      lang = maybe [] (\l -> ["-X" ++ show l]) (poLanguage (optParse opts))
  kept <- newIORef (0 :: Int)
  inputs <- newIORef []
  forM_ files $ \f -> do
    let rel = makeRelative srcRoot f
    src <- readUtf8 f
    forM_ ["orig", "rt"] $ \side -> createDirectoryIfMissing True (takeDirectory (dir </> side </> "src" </> rel))
    TIO.writeFile (dir </> "orig" </> "src" </> rel) src
    converted <- case fromHs opts rel src of
      Left _ -> pure Nothing
      Right res -> do
        let curly = cvText (rsConverted res)
            name = dir </> "inputs" </> map (\c -> if c == '/' then '.' else c) (dropExtension rel) <.> "curly"
        pure (either (const Nothing) (\hs -> Just (name, curly, hs)) (toHs (dropExtension rel <.> "curly") curly))
    case converted of
      Nothing -> modifyIORef kept (+ 1) >> TIO.writeFile (dir </> "rt" </> "src" </> rel) src
      Just (name, curly, hs) -> do
        createDirectoryIfMissing True (takeDirectory name)
        TIO.writeFile name curly
        modifyIORef inputs (name :)
        TIO.writeFile (dir </> "rt" </> "src" </> rel) hs
  forM_ [n | n <- handwritten, n `notElem` map fst expectedSkips] $ \n -> do
    src <- readUtf8 ("test/corpus" </> n)
    case fromHs defaultOptions n src of
      Right res -> do
        let name = dir </> "inputs" </> dropExtension n <.> "curly"
        TIO.writeFile name (cvText (rsConverted res))
        modifyIORef inputs (name :)
      Left _ -> pure ()
  -- an input the emitters must reject, so that diagnostics are compared too
  TIO.writeFile (dir </> "inputs" </> "Broken.curly") "module Broken\n\nfn f(x) = {\n  let y = x\n}\nlet z = )\n"
  modifyIORef inputs ((dir </> "inputs" </> "Broken.curly") :)
  ins <- sort <$> readIORef inputs
  outs <- forM ["orig", "rt"] $ \side -> do
    writeFile (dir </> side </> "Driver.hs") selfHostDriver
    (code, _, err) <- runTimed ghcLimit
      ((proc "ghc" (["--make", "-v0", "-w", "-O0", "-j2", "-rtsopts", "-isrc", "-outputdir", "obj"] ++ lang ++ map ("-X" ++) exts ++ ["Driver.hs", "-o", "driver"]))
        { cwd = Just (dir </> side) }) ""
    if code /= ExitSuccess then pure (Left err) else do
      (_, out, _) <- runTimed driverLimit (proc (dir </> side </> "driver") (ins ++ driverRts)) ""
      writeFile (dir </> side </> "output.txt") out
      pure (Right out)
  nKept <- readIORef kept
  case outs of
    [Left err, _] -> pure ("SKIPPED: curly-core does not compile at the moment (it is being changed):\n" ++ unlines (take 8 (lines err)))
    [Right _, Left err] -> assertFailure ("the round trip of curly-core does not compile:\n" ++ unlines (take 40 (lines err)))
    [Right a, Right b] -> do
      when (a /= b) (assertFailure ("the two emitters disagree; see " ++ dir ++ "/{orig,rt}/output.txt"))
      when (length (lines a) < 1000) (assertFailure "the emitters printed too little")
      pure (show (length files - nKept) ++ " of " ++ show (length files) ++ " modules of curly-core replaced by their round trip; both builds emit the same "
            ++ show (length (lines a)) ++ " lines for " ++ show (length ins) ++ " curly files")
    _ -> assertFailure "unreachable"

selfHostDriver :: String
selfHostDriver = unlines
  [ "module Main (main) where"
  , "import qualified Data.ByteString as BS"
  , "import qualified Data.Text as T"
  , "import qualified Data.Text.Encoding as TE"
  , "import qualified Data.Text.IO as TIO"
  , "import System.Environment (getArgs)"
  , "import System.IO"
  , "import Curly.Diagnostic"
  , "import Curly.Emit"
  , "main :: IO ()"
  , "main = do"
  , "  hSetEncoding stdout utf8"
  , "  args <- getArgs"
  , "  mapM_ one (zip [0 :: Int ..] args)"
  , "  where"
  , "    one (i, f) = do"
  , "      src <- TE.decodeUtf8 <$> BS.readFile f"
  , "      let (ds, r) = emitSource (defaultEmitOptions (T.pack \"input.curly\")) src"
  , "      putStrLn (\"== \" ++ show i)"
  , "      mapM_ (\\d -> TIO.putStr (renderDiagnostic \"input.curly\" src d)) ds"
  , "      maybe (putStrLn \"<no output>\") (TIO.putStr . erText) r"
  ]
