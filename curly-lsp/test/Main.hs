module Main (main) where

import Test.Tasty

import qualified JsonTests
import qualified PositionTests
import qualified ProcessTests
import qualified ProtocolTests

main :: IO ()
main = defaultMain (testGroup "curly-lsp" [JsonTests.tests, PositionTests.tests, ProtocolTests.tests, ProcessTests.tests])
