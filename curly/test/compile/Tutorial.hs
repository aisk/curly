-- |
-- The tutorial (@docs/tutorial/en.md@) with a compiler.  The conventions of
-- its fenced blocks are described in @curly-core/test/TutorialTests.hs@,
-- which checks what needs no compiler, and that the translations have the
-- blocks of the English text; so only that text is compiled here.
--
-- * Every @curly@ block is a module.  All of them are compiled in one run
--   of GHC, with @-Wall -Werror@: a block with a header under its own name
--   (later blocks can import it), a block without one, or with @module
--   Main@, under a name made from its line.  Such a block gets the header
--   @export module BlockN@ in front of its first line, so that the lines and
--   columns stay what they are and one program can hold all of them.
-- * A block that is followed by an @output@ block is a program: its @main@
--   is run, and has to print exactly that output.
-- * A @curly-error@ block that curly itself accepts is compiled alone, as
--   the file whose name its diagnostic shows, with @-Wall@.  GHC has to
--   report something, and what it prints (after @curly diag@, for a
--   @curly-diag@ block) has to be the text of the block.  The text is
--   compared with GHC 9.6; another compiler has to report the same
--   positions.
--
-- The same blocks, and the programs of @programs@, are also compiled from
-- what @curly-tools to-hs --pretty@ makes of them ('prettyGroup'): the text
-- for readers has to be laid out without braces, has to compile with the
-- same flags, and the programs have to print the same.
module Tutorial
  ( tutorialTests
  , Module (..)
  , programModule
  , prettyGroup
  ) where

import Control.Monad (forM, forM_, when)
import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.List (intercalate, isPrefixOf, nub, (\\))
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
import System.Exit (ExitCode (..))
import System.FilePath
import System.Process
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Analyse
import Curly.Emit
import Curly.Lint
import Curly.ToHs
import Timed

tutorial :: FilePath
tutorial = ".." </> "docs" </> "tutorial" </> "en.md"

-- | The line that stands for @overloaded-strings = true@ in @curly.toml@.
overloadedMark :: Text
overloadedMark = "// curly.toml: overloaded-strings = true"

-- | The fenced blocks: the line of the opening fence, the tag, the body.
fencedBlocks :: Text -> [(Int, Text, Text)]
fencedBlocks = go . zip [1 ..] . T.lines
  where
    go [] = []
    go ((i, l) : rest)
      | Just tag <- T.stripPrefix "```" l =
          let (body, more) = break (("```" `T.isPrefixOf`) . snd) rest
          in (i, T.strip tag, T.unlines (map snd body)) : go (drop 1 more)
      | otherwise = go rest

data Module = Module
  { mName :: String          -- ^ the name it is compiled under
  , mSource :: Text          -- ^ the block, with a header if it had none
  , mOverloaded :: Bool
  , mOutput :: Maybe Text    -- ^ what it prints, if it is a program
  }

-- | A block as a module, and what is wrong with it if it cannot be one.
asModule :: (Int, Text) -> Maybe Text -> Either String Module
asModule (line, src) output = case (header, output) of
  (Just name, Just _) | name /= "Main" -> Left (at ++ "an `output` block after the module " ++ name ++ ", which is not a program")
  (Just name, _) | name /= "Main" -> Right (Module name src overloaded Nothing)
  (Just _, _) -> Right (Module block (T.unlines (map rename (T.lines src))) overloaded output)
  (Nothing, _) -> Right (Module block ("export module " <> T.pack block <> "; " <> src) overloaded output)
  where
    at = "line " ++ show line ++ ": "
    block = "Block" ++ show line
    overloaded = overloadedMark `T.isPrefixOf` src
    header = case mapMaybe (named . T.words) (T.lines src) of
      (name : _) -> Just name
      [] -> Nothing
    named ["module", name] = Just (T.unpack name)
    named ["export", "module", name] = Just (T.unpack name)
    named _ = Nothing
    rename l = if T.words l == ["module", "Main"] then "export module " <> T.pack block else l

-- | A program of the test-suite as a module that can be compiled next to
-- the others: under a name of its own, with everything exported.
programModule :: String -> Bool -> Text -> Text -> Module
programModule name overloaded src output
  | any isHeader ls = Module name (T.unlines (map (\l -> if isHeader l then header else exported l) ls)) overloaded (Just output)
  | otherwise = Module name (header <> "; " <> T.unlines (map exported ls)) overloaded (Just output)
  where
    ls = T.lines src
    isHeader l = T.words l `elem` [["module", "Main"], ["export", "module", "Main"]]
    -- a module that marks its exports keeps them, and exports `main` too
    marks = any (\l -> "export " `T.isPrefixOf` l && not (isHeader l)) ls
    header = (if marks then "module " else "export module ") <> T.pack name
    exported l = if marks && not listed && any (`T.isPrefixOf` l) ["let main:", "let main "] then "export " <> l else l
    -- an export list names `main` itself
    listed = any ("export {" `T.isPrefixOf`) ls

readText :: FilePath -> IO Text
readText f = TE.decodeUtf8 <$> BS.readFile f

writeText :: FilePath -> Text -> IO ()
writeText f t = createDirectoryIfMissing True (takeDirectory f) >> BS.writeFile f (TE.encodeUtf8 t)

translate :: Bool -> FilePath -> Text -> IO Text
translate overloaded path src = case emitSource (defaultEmitOptions (T.pack path)) { eoOverloadedStrings = overloaded } src of
  (_, Just r) -> pure (erText r)
  (diags, Nothing) -> assertFailure (path ++ ": emission failed:\n" ++ unlines (map show diags))

-- | What @curly-tools to-hs --pretty@ prints for a module.  It has to be the
-- text with layout, and GHC's parser has to have read it as the tree of the
-- plain translation.
translatePretty :: Bool -> FilePath -> Text -> IO Text
translatePretty overloaded path src = case toHsPretty (defaultEmitOptions (T.pack path)) { eoOverloadedStrings = overloaded } src of
  Left diags -> assertFailure (path ++ ": emission failed:\n" ++ concatMap (T.unpack . snd) diags)
  Right p -> do
    when (prForm p /= PrettyLayout || not (prVerified p)) $
      assertFailure (path ++ ": --pretty keeps the braces: " ++ show (prForm p) ++ maybe "" (("\n" ++) . snd) (prRejected p))
    when (any (`T.isInfixOf` prText p) ["{-# LINE", "{-# COLUMN"]) $ assertFailure (path ++ ": a position pragma is left")
    pure (prText p)

-- | Modules compiled from the text for readers, in one run of GHC with the
-- flags of the plain translation, and the output of those that are
-- programs.
prettyGroup :: String -> FilePath -> String -> Either String [Module] -> TestTree
prettyGroup ghc dir title modules =
  withResource (build translatePretty ghc dir modules) (const (pure ())) $ \built ->
    testGroup title $
      testCase "every module is laid out without braces and compiles" (built >>= either assertFailure (const (pure ())))
      : [ testCase (mName m) $ do
            programs <- built >>= either (const (assertFailure "the modules do not compile")) pure
            (code, out, err) <- runTimed 60 (proc ("." </> "main") [mName m, "+RTS", "-M512m", "-RTS"]) { cwd = Just programs } ""
            when (code /= ExitSuccess) $ assertFailure ("the program failed:\n" ++ err)
            T.pack out @?= expected
        | Right ms <- [modules], m <- ms, Just expected <- [mOutput m] ]

-- | All the modules in one directory, a program that runs the @main@ named
-- by its argument, and one run of GHC.  The result is the directory, or
-- what went wrong.
build :: (Bool -> FilePath -> Text -> IO Text) -> String -> FilePath -> Either String [Module] -> IO (Either String FilePath)
build _ _ _ (Left problem) = pure (Left problem)
build translator ghc dir (Right modules)
  | not (null twice) = pure (Left ("modules defined by more than one block: " ++ unwords twice))
  | otherwise = do
      forM_ modules $ \m -> do
        writeText (dir </> file m <.> "curly") (mSource m)
        writeText (dir </> file m <.> "hs") =<< translator (mOverloaded m) (file m <.> "curly") (mSource m)
      writeFile (dir </> "Main.hs") $ unlines $
        [ "module Main (main) where"
        , "import Control.Monad (void)"
        , "import System.Environment (getArgs)" ]
        ++ ["import qualified " ++ p | p <- programs]
        ++ [ "main :: IO ()"
           , "main = getArgs >>= \\args -> case args of" ]
        ++ ["  [" ++ show p ++ "] -> void " ++ p ++ ".main" | p <- programs]
        ++ ["  _ -> ioError (userError \"which program?\")"]
      (code, out, err) <- runTimed 600 (proc ghc
        (["-v0", "-j2", "-outputdir", "build", "-Wall", "-Werror", "-Wno-unused-top-binds", "-Wno-type-defaults"
         , "-Wno-missing-signatures", "-rtsopts", "-threaded", "Main.hs"] ++ others ++ ["-o", "main"])) { cwd = Just dir } ""
      pure (if code /= ExitSuccess || not (null (out ++ err)) then Left ("GHC:\n" ++ out ++ err) else Right dir)
  where
    file m = map (\c -> if c == '.' then pathSeparator else c) (mName m)
    programs = [mName m | m <- modules, mOutput m /= Nothing]
    others = map mName modules \\ programs
    twice = nub [n | (n, i) <- zip (map mName modules) [0 :: Int ..], n `elem` take i (map mName modules)]

-- | What GHC, or @curly diag@ after it, says about a block that curly accepts.
ghcDiagnostics :: String -> FilePath -> Text -> Text -> Text -> IO String
ghcDiagnostics ghc dir tag name src = do
  let file = T.unpack name
  writeText (dir </> file) src
  hs <- translate (overloadedMark `T.isPrefixOf` src) file src
  writeText (dir </> "Main.hs") hs
  (_, out, err) <- runTimed 300 (proc ghc ["-v0", "-Wall", "-outputdir", "build", "-no-link", "Main.hs"]) { cwd = Just dir } ""
  when (null (out ++ err)) $ assertFailure "GHC has nothing to say about a block that is marked as wrong"
  if tag /= "curly-diag" then pure (out ++ err) else do
    (code, shown, problems) <- runTimed 60 (proc "curly" ["diag"]) { cwd = Just dir } (out ++ err)
    when (code /= ExitSuccess) $ assertFailure ("curly diag:\n" ++ shown ++ problems)
    pure (shown ++ problems)

-- | The lines @file:line:col: severity@ of a compiler's output.
positions :: String -> [String]
positions text = [unwords (take 2 (words l)) | l <- lines text, isPosition l]
  where
    isPosition l = case break (== ':') l of
      (file, ':' : rest) -> not (null file) && ' ' `notElem` file && take 1 rest /= " " && all isDigit (takeWhile (/= ':') rest)
                            && not (null (takeWhile (/= ':') rest))
      _ -> False

trimBlankLines :: String -> String
trimBlankLines = intercalate "\n" . reverse . dropWhile blank . reverse . dropWhile blank . lines
  where blank = all (== ' ')

tutorialTests :: String -> FilePath -> IO TestTree
tutorialTests ghc workDir = do
  blocks <- fencedBlocks <$> readText tutorial
  version <- (\(_, out, _) -> out) <$> runTimed 60 (proc ghc ["--numeric-version"]) ""
  let next = drop 1 (map Just blocks) ++ [Nothing]
      modules = [ asModule (line, src) (case following of { Just (_, "output", out) -> Just out; _ -> Nothing })
                | ((line, "curly", src), following) <- zip blocks next ]
      wrong = [ (line, src, tag, shown)
              | ((line, "curly-error", src), Just (_, tag, shown)) <- zip blocks next
              , tag `elem` ["diagnostic", "curly-diag"]
              , null (anDiagnostics (analyseSource defaultLintConfig (defaultEmitOptions "Source.curly") src)) ]
      dir = workDir </> "tutorial"
  pure $ testGroup "tutorial"
    [ withResource (build translate ghc (dir </> "programs") (sequence modules)) (const (pure ())) $ \built ->
        testGroup ("the code blocks: " ++ ghc ++ " -Wall -Werror in one run; the programs print the output shown") $
          testCase (show (length modules) ++ " blocks compile") (built >>= either assertFailure (const (pure ())))
          : [ testCase ("line " ++ drop 5 (mName m)) $ do
                programs <- built >>= either (const (assertFailure "the blocks do not compile")) pure
                (code, out, err) <- runTimed 60 (proc ("." </> "main") [mName m, "+RTS", "-M512m", "-RTS"]) { cwd = Just programs } ""
                when (code /= ExitSuccess) $ assertFailure ("the program failed:\n" ++ err)
                T.pack out @?= expected
            | Right m <- modules, Just expected <- [mOutput m] ]
    , prettyGroup ghc (dir </> "pretty")
        ("the code blocks as to-hs --pretty prints them: " ++ ghc ++ " -Wall -Werror in one run; the programs print the output shown")
        (sequence modules)
    , testGroup ("the mistakes: " ++ ghc ++ " -Wall reports what is shown")
        [ testCase ("line " ++ show line) $ do
            let name = T.takeWhile (/= ':') (T.strip shown)
            said <- ghcDiagnostics ghc (dir </> ("mistake-" ++ show line)) tag name src
            if "9.6." `isPrefixOf` version
              then trimBlankLines said @?= trimBlankLines (T.unpack shown)
              else positions said @?= positions (T.unpack shown)
        | (line, src, tag, shown) <- wrong ]
    , testCase "there are programs and mistakes to check" $ do
        ms <- forM modules (either assertFailure pure)
        assertBool "no program with output" (any ((/= Nothing) . mOutput) ms)
        assertBool "no mistake for GHC" (not (null wrong))
    ]
