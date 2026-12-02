-- | The executable as a process, over its standard input and output.
module ProcessTests (tests) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isDigit)
import Data.List (isInfixOf, isPrefixOf)
import System.Exit (ExitCode (..))
import System.IO
import System.Process
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Lsp.Json
import TestUtil

tests :: TestTree
tests = testGroup "process"
  [ testCase "a session over stdio" $ withServer [] $ \input output wait -> do
      send input (initialize [])
      reply <- receive output
      path ["result", "serverInfo", "name"] reply @?= Just (JString "curly-lsp")
      path ["result", "capabilities", "textDocumentSync", "change"] reply @?= Just (JInt 1)
      send input (notify "initialized" (JObject []))

      send input (didOpen uri "curly" 1 "module A (a)\n\nfn a(xs: [Int]): Int = {\n\tlet s = \"😀😀\"; f x\n}\n")
      first <- receive output
      field "method" first @?= Just (JString "textDocument/publishDiagnostics")
      map summaries (published uri [first]) @?= [[(3, 0, 3, 1, 2, "lex/tab"), (3, 19, 3, 20, 1, "syntax/juxtaposition")]]

      send input (didChange uri 2 "module A (a)\n\nfn a(xs: [Int]): Int = {\n    let s = \"😀😀\"; f(s)\n}\n")
      second <- receive output
      map summaries (published uri [second]) @?= [[]]
      path ["params", "version"] second @?= Just (JInt 2)

      send input (request 2 "textDocument/hover" (JObject []))
      hover <- receive output
      (path ["error", "code"] hover, field "id" hover) @?= (Just (JInt (-32601)), Just (JInt 2))

      send input (didChange uri 3 "module A (a)\n\nfn a(): Int = (1 +\n")
      third <- receive output
      map (length . summaries) (published uri [third]) @?= [2]
      send input (didClose uri)
      closed <- receive output
      map summaries (published uri [closed]) @?= [[]]

      send input (request 3 "shutdown" JNull)
      bye <- receive output
      (field "id" bye, field "result" bye) @?= (Just (JInt 3), Just JNull)
      send input (notify "exit" JNull)
      code <- wait
      code @?= ExitSuccess
      rest <- BS.hGetContents output
      rest @?= ""
  , testCase "a message written a few bytes at a time" $ withServer ["--stdio"] $ \input output wait -> do
      let bytes = framed (initialize ["utf-32"])
      mapM_ (\i -> BS.hPut input (BS.take 7 (BS.drop i bytes)) >> hFlush input) [0, 7 .. BS.length bytes - 1]
      reply <- receive output
      path ["result", "capabilities", "positionEncoding"] reply @?= Just (JString "utf-32")
      send input (notify "exit" JNull)
      code <- wait
      code @?= ExitFailure 1   -- exit without shutdown
  , testCase "the end of the input without exit: code 1" $ withServer [] $ \input output wait -> do
      send input (initialize [])
      _ <- receive output
      hClose input
      code <- wait
      code @?= ExitFailure 1
  , testCase "lint options on the command line" $ withServer ["--no-lint=nullary-lambda"] $ \input output _ -> do
      send input (initialize [])
      _ <- receive output
      send input (didOpen uri "curly" 1 "module A (s)\n\nlet s = g(() => 9)\n")
      first <- receive output
      map summaries (published uri [first]) @?= [[]]
  , testCase "--version, --help and a wrong option" $ do
      (code, out, _) <- readProcessWithExitCode "curly-lsp" ["--version"] ""
      (code, "curly-lsp " `isPrefixOf` out) @?= (ExitSuccess, True)
      (code', out', _) <- readProcessWithExitCode "curly-lsp" ["--help"] ""
      (code', "usage: curly-lsp" `isPrefixOf` out') @?= (ExitSuccess, True)
      (code'', out'', err) <- readProcessWithExitCode "curly-lsp" ["--no-lint=nonsense"] ""
      (code'', out'') @?= (ExitFailure 2, "")
      assertBool err ("unknown lint rule" `isInfixOf` err)
  ]
  where
    uri = "file:///work/src/A.curly"

-- | Run the server (cabal puts it on the PATH); the action gets its stdin,
-- its stdout and a way to wait for its exit code.
withServer :: [String] -> (Handle -> Handle -> IO ExitCode -> IO a) -> IO a
withServer args action =
  withCreateProcess (proc "curly-lsp" args) { std_in = CreatePipe, std_out = CreatePipe } $ \i o _ process ->
    case (i, o) of
      (Just input, Just output) -> do
        hSetBinaryMode input True
        hSetBinaryMode output True
        action input output (limited "the server to exit" (waitForProcess process))
      _ -> assertFailure "no pipes"

limited :: String -> IO a -> IO a
limited what io = timeout (30 * 1000000) io >>= maybe (assertFailure ("timed out waiting for " ++ what)) pure

send :: Handle -> Value -> IO ()
send h v = BS.hPut h (framed v) >> hFlush h

-- | Read one message, with the header parsed here and not by the code under test.
receive :: Handle -> IO Value
receive h = limited "a message" $ do
  header <- BC.hGetLine h
  blank <- BC.hGetLine h
  let (name, value) = BC.splitAt 16 header
      digits = BC.takeWhile isDigit value
  assertEqual "header" ("Content-Length: ", "\r", "\r") (name, BC.drop (BC.length digits) value, blank)
  body <- BS.hGet h (read (BC.unpack digits))
  either (\e -> assertFailure ("not JSON: " ++ e)) pure (decode body)
