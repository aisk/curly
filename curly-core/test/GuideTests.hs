-- |
-- The code blocks of the documentation (@docs/language.md@,
-- @docs/tooling.md@, the tutorials of @docs/tutorial@) as tests.  A fenced block tagged @curly@ is a complete
-- file: it has to parse and lint without a diagnostic, and the emitter has
-- to translate it to output that satisfies the emission invariants.  Blocks
-- with any other tag are not looked at.
--
-- The documents in 'pendingGuides' are still written in the notation from
-- before the language was cut down to one dialect.  They are skipped, also by
-- "FormatTests", until all their blocks are right; then the entry has to go.
module GuideTests
  ( guideTests
  , pendingGuides
  , curlyBlocks
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Check
import Curly.Diagnostic
import Curly.Emit
import Curly.Lint
import Curly.Parser

-- | The @curly@ blocks of a Markdown text, with the line of the opening fence.
curlyBlocks :: Text -> [(Int, Text)]
curlyBlocks = go . zip [1 ..] . T.lines
  where
    go [] = []
    go ((i, l) : rest)
      | Just tag <- T.stripPrefix "```" l =
          let (body, more) = break (("```" `T.isPrefixOf`) . snd) rest
              others = go (drop 1 more)
          in if T.strip tag == "curly" then (i, T.unlines (map snd body)) : others else others
      | otherwise = go rest

pendingGuides :: [FilePath]
pendingGuides = []

guideTests :: [(FilePath, Text)] -> TestTree
guideTests guides = testGroup "code blocks of the documentation"
  [ if file `elem` pendingGuides
      then testCase (file ++ " (skipped: not rewritten yet)") $
        assertBool "every block is right now: remove the file from pendingGuides" $
          not (all (null . problems file) (curlyBlocks text))
      else testGroup file
        [ testCase ("line " ++ show line) $ case problems file (line, src) of
            "" -> pure ()
            why -> assertFailure why
        | (line, src) <- curlyBlocks text ]
  | (file, text) <- guides ]

-- | What is wrong with a block, empty if nothing is.
problems :: FilePath -> (Int, Text) -> String
problems file (line, src)
  | not (null diags) = T.unpack (renderDiagnostics name src diags)
  | otherwise = case emitSource (defaultEmitOptions "guide.curly") src of
      (ds, Nothing) -> T.unpack (renderDiagnostics name src ds)
      (_, Just r) -> T.unpack (T.unlines (map (renderViolation name) (checkOutput (CheckOptions "guide.curly" PositionsFull) src (erText r))))
  where
    name = file ++ ":" ++ show line
    result = parseModule src
    diags = parseDiagnostics result ++ lintModule defaultLintConfig result
