-- | The fast test-suite (no compiler involved): lexer, parser, diagnostics,
-- losslessness, emitter, invariant checker, lint, the code blocks of the
-- documentation, the conventions of the tutorials, the formatter, the reading of build output with its hints, and the rewriting
-- of the types in GHC's messages.
module Main (main) where

import Control.Monad (forM)
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Tasty

import CheckTests
import ConfigTests
import ExampleTests
import Examples
import GuideTests
import EmitTests
import FormatTests
import GhcTests
import LexerTests
import LintTests
import LosslessTests
import NegativeTests
import ParserTests
import PropertyTests
import RewriteTests
import TutorialTests

main :: IO ()
main = do
  -- cabal runs the suite in the package directory
  examples <- loadExamples "test/data/examples"
  cells <- loadCells "test/data/cells.txt"
  let readDoc f = TE.decodeUtf8 <$> BS.readFile (".." </> "docs" </> f)
  -- the tutorials that exist: the master, and the translations once they are written
  tutorials <- forM tutorialFiles $ \f -> do
    exists <- doesFileExist (".." </> "docs" </> f)
    (,) f <$> if exists then Just <$> readDoc f else pure Nothing
  guides <- (++ [(f, text) | (f, Just text) <- tutorials]) <$> mapM (\f -> (,) f <$> readDoc f) ["language.md", "tooling.md"]
  cases <- TE.decodeUtf8 <$> BS.readFile "test/data/grammar-cases.txt"
  extras <- extraInputs
  ghc <- ghcTests
  rewrite <- rewriteTests
  sources <- repositorySources
  format <- formatTests sources [g | g@(file, _) <- guides, file `notElem` pendingGuides]
  defaultMain $ testGroup "curly-core"
    [ lexerTests
    , grammarCaseTests cases
    , negativeTests
    , losslessTests
    , exampleTests examples cells
    , emitTests examples cells extras
    , checkTests
    , lintTests examples extras
    , configTests
    , propertyTests [(n, s) | (n, s) <- extras]
    , guideTests guides
    , tutorialTests tutorials
    , format
    , ghc
    , rewrite
    ]
