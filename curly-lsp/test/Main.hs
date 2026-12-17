module Main (main) where

import System.Environment (lookupEnv)
import Test.Tasty

import qualified BuildTests
import qualified CompleteTests
import qualified FakeHls
import qualified FormatTests
import qualified HlsTests
import qualified JsonTests
import qualified OutlineTests
import qualified PositionTests
import qualified ProcessTests
import qualified ProxyTests
import qualified ProtocolTests

-- The executable is also the stand-in for haskell-language-server that the
-- tests of the proxy start: see "FakeHls".
main :: IO ()
main = do
  fake <- lookupEnv FakeHls.variable
  case fake of
    Just dir -> FakeHls.run dir
    Nothing -> defaultMain $ testGroup "curly-lsp"
      [ JsonTests.tests, PositionTests.tests, ProtocolTests.tests, BuildTests.tests, OutlineTests.tests, FormatTests.tests, CompleteTests.tests
      , ProxyTests.tests, ProcessTests.tests, HlsTests.tests ]
