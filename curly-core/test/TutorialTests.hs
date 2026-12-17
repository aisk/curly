-- |
-- The tutorials (@docs/tutorial/en.md@ and its translations) as tests.
--
-- The fenced blocks of a tutorial follow a convention:
--
-- [@curly@]        a complete source file.  "GuideTests" and "FormatTests"
--                  treat it like the blocks of the other documents: it
--                  parses and lints without a diagnostic, is translated, and
--                  is formatted.  The test-suite @compile@ of the package
--                  curly compiles every one of them with GHC.
-- [@output@]       stands directly after a @curly@ block that is a program
--                  and holds what it prints (checked by @compile@).
-- [@curly-error@]  a file that is wrong on purpose.  It is followed by a
--                  @diagnostic@ or a @curly-diag@ block.
-- [@diagnostic@]   what @curly check@ prints for the block before it, under
--                  the file name the block shows; if curly has nothing to
--                  say, what GHC prints (checked by @compile@).
-- [@curly-diag@]   what @curly diag@ makes of GHC's messages for the block
--                  before it (checked by @compile@).
--
-- A first line @\/\/ curly.toml: overloaded-strings = true@ stands for that
-- setting.  Blocks with other tags (@sh@, @text@, @cabal@, ...) are not
-- looked at.
--
-- Here, without a compiler: the blocks come in the pairs described; the
-- diagnostics of curly for a @curly-error@ block are exactly the ones shown;
-- and the blocks of a translation are, in order and byte for byte, those of
-- the English text.  A translation that does not exist yet is skipped.
module TutorialTests
  ( tutorialTests
  , tutorialFiles
  , fencedBlocks
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Analyse
import Curly.Diagnostic
import Curly.Emit
import Curly.Lint

-- | The master and its translations, relative to @docs@.
tutorialFiles :: [FilePath]
tutorialFiles = ["tutorial/en.md", "tutorial/ja.md", "tutorial/zh.md"]

-- | The fenced blocks of a Markdown text: the line of the opening fence, the
-- tag, the body.
fencedBlocks :: Text -> [(Int, Text, Text)]
fencedBlocks = go . zip [1 ..] . T.lines
  where
    go [] = []
    go ((i, l) : rest)
      | Just tag <- T.stripPrefix "```" l =
          let (body, more) = break (("```" `T.isPrefixOf`) . snd) rest
          in (i, T.strip tag, T.unlines (map snd body)) : go (drop 1 more)
      | otherwise = go rest

-- | The tests for the tutorials that exist; 'Nothing' stands for a file that
-- is not there.
tutorialTests :: [(FilePath, Maybe Text)] -> TestTree
tutorialTests files = testGroup "tutorials" $
  [ testGroup file (structure blocks : map (ownDiagnostics file) (errorPairs blocks))
  | (file, Just text) <- files, let blocks = fencedBlocks text ]
  ++
  [ case (lookup master files, translation) of
      (Just (Just en), Just text) -> testCase (file ++ ": the code blocks are those of " ++ master) $
        sameBlocks (fencedBlocks en) (fencedBlocks text)
      (_, Nothing) -> testCase (file ++ " (skipped: the file does not exist yet)") (pure ())
      _ -> testCase (file ++ ": the code blocks are those of " ++ master) (assertFailure (master ++ " is missing"))
  | (file, translation) <- files, file /= master ]
  where
    master = "tutorial/en.md"

-- | Every block that depends on the one before it has the right one there.
structure :: [(Int, Text, Text)] -> TestTree
structure blocks = testCase "outputs and diagnostics follow their blocks" $
  case concat (zipWith wrong ((0, "", "") : blocks) blocks) ++ concat (zipWith alone blocks (drop 1 blocks ++ [(0, "", "")])) of
    [] -> pure ()
    problems -> assertFailure (unlines problems)
  where
    wrong (_, before, _) (line, tag, _)
      | tag == "output" && before /= "curly" = [at line "an `output` block that does not follow a `curly` block"]
      | tag `elem` ["diagnostic", "curly-diag"] && before /= "curly-error" =
          [at line ("a `" ++ T.unpack tag ++ "` block that does not follow a `curly-error` block")]
      | otherwise = []
    alone (line, tag, _) (_, after, _)
      | tag == "curly-error" && after `notElem` ["diagnostic", "curly-diag"] =
          [at line "a `curly-error` block without a `diagnostic` or `curly-diag` block after it"]
      | otherwise = []
    at line what = "line " ++ show line ++ ": " ++ what

-- | The @curly-error@ blocks with the blocks that show their diagnostics.
errorPairs :: [(Int, Text, Text)] -> [((Int, Text), (Text, Text))]
errorPairs blocks =
  [ ((line, src), (tag, shown))
  | ((line, "curly-error", src), (_, tag, shown)) <- zip blocks (drop 1 blocks)
  , tag `elem` ["diagnostic", "curly-diag"] ]

-- | What curly itself says about a block that is wrong on purpose is what
-- the tutorial shows.  A block curly accepts is left to GHC, in the
-- test-suite that has one.
ownDiagnostics :: FilePath -> ((Int, Text), (Text, Text)) -> TestTree
ownDiagnostics file ((line, src), (tag, shown)) = testCase (file ++ ":" ++ show line ++ ": the diagnostics of curly") $
  case (anDiagnostics (analyseSource defaultLintConfig (defaultEmitOptions (T.pack name)) src), tag) of
    ([], _) -> pure ()
    (diags, "diagnostic") -> assertEqual "the diagnostics shown are not the ones curly reports"
      (T.unpack shown) (T.unpack (renderDiagnostics name src diags))
    (diags, _) -> assertFailure
      ("a `curly-diag` block shows messages of GHC, but curly itself reports:\n" ++ T.unpack (renderDiagnostics name src diags))
  where
    name = T.unpack (T.takeWhile (/= ':') (T.strip shown))

sameBlocks :: [(Int, Text, Text)] -> [(Int, Text, Text)] -> Assertion
sameBlocks master translation =
  case [ (m, t) | (m, t) <- zip (map Just master ++ repeat Nothing) (map Just translation ++ [Nothing])
       , fmap content m /= fmap content t ] of
    [] -> assertEqual "the number of code blocks" (length master) (length translation)
    ((m, t) : _) -> assertFailure $
      "the code blocks differ; the first difference:\n" ++ describe "master" m ++ describe "translation" t
  where
    content (_, tag, body) = (tag, body)
    describe who Nothing = who ++ ": no further block\n"
    describe who (Just (line, tag, body)) =
      who ++ ", line " ++ show line ++ ", ```" ++ T.unpack tag ++ "\n" ++ T.unpack body
