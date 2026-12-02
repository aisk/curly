-- |
-- The code blocks of the documentation (@docs/language.md@,
-- @docs/tooling.md@) as tests.  A fenced block tagged @curly@ is a complete
-- file: it has to parse and lint without a diagnostic, and the emitter has
-- to translate it to output that satisfies the emission invariants.  Blocks
-- with any other tag are not looked at.
module GuideTests
  ( guideTests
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

guideTests :: [(FilePath, Text)] -> TestTree
guideTests guides = testGroup "code blocks of the documentation"
  [ testGroup file
      [ testCase ("line " ++ show line) $ do
          let name = file ++ ":" ++ show line
              result = parseModule src
              diags = parseDiagnostics result ++ lintModule defaultLintConfig result
          assertBool (T.unpack (renderDiagnostics name src diags)) (null diags)
          case emitSource (defaultEmitOptions "guide.curly") src of
            (ds, Nothing) -> assertFailure (T.unpack (renderDiagnostics name src ds))
            (_, Just r) ->
              case checkOutput (CheckOptions "guide.curly" PositionsFull) src (erText r) of
                [] -> pure ()
                vs -> assertFailure (T.unpack (T.unlines (map (renderViolation name) vs)))
      | (line, src) <- curlyBlocks text ]
  | (file, text) <- guides ]
