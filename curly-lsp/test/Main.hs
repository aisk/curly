module Main (main) where

import Test.Tasty

import qualified BuildTests
import qualified FormatTests
import qualified JsonTests
import qualified OutlineTests
import qualified PositionTests
import qualified ProcessTests
import qualified ProtocolTests

main :: IO ()
main = defaultMain (testGroup "curly-lsp" [JsonTests.tests, PositionTests.tests, ProtocolTests.tests, BuildTests.tests, OutlineTests.tests, FormatTests.tests, ProcessTests.tests])
