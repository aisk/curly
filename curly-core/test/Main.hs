-- | The fast test-suite (no compiler involved): lexer, parser, diagnostics,
-- losslessness, emitter, invariant checker, lint, the code blocks of the
-- documentation, the formatter, the reading of build output with its hints, and the rewriting
-- of the types in GHC's messages.
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import System.FilePath ((</>))
import Test.Tasty

import CheckTests
import ExampleTests
import Examples
import GuideTests
import EmitTests
import ExtensionTests
import FormatTests
import GhcTests
import LexerTests
import LintTests
import LosslessTests
import NegativeTests
import ParserTests
import PragmaTests
import PropertyTests
import RewriteTests

main :: IO ()
main = do
  -- cabal runs the suite in the package directory
  examples <- loadExamples "test/data/examples"
  cells <- loadCells "test/data/cells.txt"
  guides <- mapM (\f -> (,) f . TE.decodeUtf8 <$> BS.readFile (".." </> "docs" </> f)) ["language.md", "tooling.md"]
  cases <- TE.decodeUtf8 <$> BS.readFile "test/data/grammar-cases.txt"
  extras <- extraInputs
  ghc <- ghcTests
  rewrite <- rewriteTests
  sources <- repositorySources
  format <- formatTests sources guides
  defaultMain $ testGroup "curly-core"
    [ lexerTests
    , parserTests
    , grammarCaseTests cases
    , negativeTests
    , losslessTests
    , exampleTests examples cells
    , emitTests examples cells extras
    , checkTests
    , lintTests examples extras
    , pragmaTests
    , extensionTests
    , propertyTests [(n, s) | (n, s) <- extras]
    , guideTests guides
    , format
    , ghc
    , rewrite
    ]
