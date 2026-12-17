-- | The executable as a process, over its standard input and output.
--
-- The tests of the build run real commands in a scratch directory below
-- @dist-newstyle@.  One of them translates a file with @curly build@ and
-- compiles it with GHC, without cabal and without code generation; the
-- compiler is @CURLY_TEST_GHC@ (default @ghc-9.6.6@), and the same is done
-- with every compiler named in @CURLY_TEST_OTHER_GHCS@ (separated by
-- blanks).
module ProcessTests
  ( tests
    -- * For other tests that run the server
  , withServer
  , withServerIn
  , workspace
  , send
  , receive
  , receiveUntil
  , waitFor
  , isLog
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (forM_, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isDigit)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath
import System.IO
import System.Process
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Lsp.Json
import Curly.Lsp.Uri
import TestUtil
import Timed

tests :: TestTree
tests = testGroup "process" (sessions ++ [testGroup "build" building])

sessions :: [TestTree]
sessions =
  [ testCase "a session over stdio" $ withServer [] $ \input output wait -> do
      send input (initialize [])
      reply <- receive output
      path ["result", "serverInfo", "name"] reply @?= Just (JString "curly-lsp")
      path ["result", "capabilities", "textDocumentSync", "change"] reply @?= Just (JInt 1)
      send input (notify "initialized" (JObject []))

      send input (didOpen uri "curly" 1 "module A\nexport { a }\nfn a(xs: [Int]): Int {\n\tlet s = \"😀😀\"; f x\n}\n")
      first <- receive output
      field "method" first @?= Just (JString "textDocument/publishDiagnostics")
      map summaries (published uri [first]) @?= [[(3, 0, 3, 1, 2, "lex/tab"), (3, 19, 3, 20, 1, "syntax/juxtaposition")]]

      send input (didChange uri 2 "module A\nexport { a }\nfn a(xs: [Int]): Int {\n    let s = \"😀😀\"; f(s)\n}\n")
      second <- receive output
      map summaries (published uri [second]) @?= [[]]
      path ["params", "version"] second @?= Just (JInt 2)

      send input (request 2 "textDocument/hover" (JObject []))
      hover <- receive output
      (path ["error", "code"] hover, field "id" hover) @?= (Just (JInt (-32601)), Just (JInt 2))

      send input (didChange uri 3 "module A\nexport { a }\nfn a(): Int = (1 +\n")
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
      send input (didOpen uri "curly" 1 "module A\nexport { s }\nlet s = g(() => 9)\n")
      first <- receive output
      map summaries (published uri [first]) @?= [[]]
  , testCase "--version, --help and a wrong option" $ do
      (code, out, _) <- quick "curly-lsp" ["--version"] ""
      (code, "curly-lsp " `isPrefixOf` out) @?= (ExitSuccess, True)
      (code', out', _) <- quick "curly-lsp" ["--help"] ""
      (code', "usage: curly-lsp" `isPrefixOf` out') @?= (ExitSuccess, True)
      (code'', out'', err) <- quick "curly-lsp" ["--no-lint=nonsense"] ""
      (code'', out'') @?= (ExitFailure 2, "")
      assertBool err ("unknown lint rule" `isInfixOf` err)
  ]
  where
    uri = "file:///work/src/A.curly"

-- ---------------------------------------------------------------------------

-- Scratch space: inside dist-newstyle, each test in a fresh directory.
workspace :: String -> [(FilePath, Text)] -> IO FilePath
workspace name files = do
  dir <- (</> name) <$> (createDirectoryIfMissing True (".." </> "dist-newstyle" </> "curly-lsp-tests") >> canonicalizePath (".." </> "dist-newstyle" </> "curly-lsp-tests"))
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  forM_ files $ \(f, content) -> do
    createDirectoryIfMissing True (takeDirectory (dir </> f))
    BS.writeFile (dir </> f) (TE.encodeUtf8 content)
  createDirectoryIfMissing True dir
  pure dir

-- | @initialize@ in a workspace, with the build switched on.
buildSession :: FilePath -> Text -> Value
buildSession dir command = initializeWith (Just (pathToUri dir)) $ JObject
  [("curly", JObject [("build", JObject [("enable", JBool True), ("command", JString command)])])]

-- | Read messages up to and including the first one that satisfies the
-- predicate.
receiveUntil :: Handle -> (Value -> Bool) -> IO [Value]
receiveUntil h done = do
  m <- receive h
  if done m then pure [m] else (m :) <$> receiveUntil h done

isLog :: Text -> Value -> Bool
isLog prefix m =
  field "method" m == Just (JString "window/logMessage")
    && maybe False (prefix `T.isPrefixOf`) (path ["params", "message"] m >>= asText)

-- Line 4 starts with a tab and has two characters outside the Basic
-- Multilingual Plane in front of the error; line 9 makes a mistake curly
-- has a hint for.
program, programFixed :: Text
program = T.unlines
  [ "module Main"
  , "export { main }"
  , "fn count(x: Int): Int {"
  , "\tlet s = \"😀😀\"; x + s"
  , "}"
  , ""
  , "fn bump(n: Int): Int = n + 1"
  , ""
  , "fn total(): Int = bump() + 1"
  , ""
  , "fn main(): IO<()> = print(count(total()))"
  ]
programFixed = T.replace "x + s" "x + length(s)" (T.replace "bump()" "bump(1)" program)

building :: [TestTree]
building =
  [ testCase "curly build and GHC: the diagnostics land on the curly ranges" $ do
      ghc <- fromMaybe "ghc-9.6.6" <$> lookupEnv "CURLY_TEST_GHC"
      others <- maybe [] words <$> lookupEnv "CURLY_TEST_OTHER_GHCS"
      forM_ (ghc : others) $ \compiler -> do
        dir <- workspace ("ghc-" ++ compiler) [("src/Main.curly", program)]
        let uri = pathToUri (dir </> "src" </> "Main.curly")
            -- the server runs the command in a process group of its own: the
            -- compiler gets its limit from coreutils
            command = T.pack ("curly build -q && timeout -k 5 300 " ++ compiler ++ " -fno-code -igen gen/Main.hs")
        withServer [] $ \input output wait -> do
          send input (buildSession dir command)
          _ <- receive output
          -- opening the first curly source asks for a build
          send input (didOpen uri "curly" 1 program)
          first <- receiveUntil output (isLog "curly-lsp: the build ended")
          map summaries (published uri first) @?= [[(3, 0, 3, 1, 2, "lex/tab")]]
          merged <- receive output
          let fromGhc = [s | s@(_, _, _, _, _, code) <- concatMap summaries (published uri [merged]), code /= "lex/tab"]
          -- `s` after the tab and the two characters; `bump` of `bump()`
          map (\(l1, c1, l2, c2, sev, _) -> (l1, c1, l2, c2, sev)) fromGhc @?= [(3, 21, 3, 22, 1), (8, 18, 8, 22, 1)]
          let texts = [t | d <- fromMaybe [] (path ["params", "diagnostics"] merged >>= asArray), field "source" d == Just (JString "ghc"), Just t <- [field "message" d >>= asText]]
          assertBool (show texts) (case texts of
            [mismatch, few] -> "Couldn't match" `T.isInfixOf` mismatch && not ("curly:" `T.isInfixOf` mismatch)
                                 && "\n\ncurly: `bump()` passes no argument" `T.isInfixOf` few
            _ -> False)

          -- an edit above both: they move with their lines, before any build
          send input (didChange uri 2 ("// a new first line\n" <> program))
          moved <- receive output
          [l | (l, _, _, _, _, code) <- concatMap summaries (published uri [moved]), code /= "lex/tab"] @?= [4, 9]

          -- fixed and saved: the next build takes them back
          BS.writeFile (dir </> "src" </> "Main.curly") (TE.encodeUtf8 programFixed)
          send input (didChange uri 3 programFixed)
          _ <- receive output
          send input (didSave uri)
          again <- receiveUntil output (isLog "curly-lsp: the build ended with exit code 0")
          published uri again @?= []

          send input (request 3 "shutdown" JNull)
          _ <- receive output
          send input (notify "exit" JNull)
          code <- wait
          code @?= ExitSuccess
  , testCase "the command runs in the workspace folder, without the server's standard input and output" $ do
      dir <- workspace "handles" []
      let uri = pathToUri (dir </> "A.curly")
          -- what it writes to its standard output must not reach the client
          command = "pwd > where.txt; cat > stdin.txt; echo '{\"jsonrpc\":\"2.0\"}'; echo to-stderr >&2"
      withServer [] $ \input output wait -> do
        send input (buildSession dir command)
        _ <- receive output
        send input (didOpen uri "curly" 1 "let x = 1\n")
        msgs <- receiveUntil output (isLog "curly-lsp: the build ended with exit code 0")
        [m | m <- msgs, field "method" m == Nothing] @?= []
        whereRun <- readFile (dir </> "where.txt")
        equalFilePath (takeWhile (/= '\n') whereRun) dir @? whereRun
        stdinSeen <- readFile (dir </> "stdin.txt")
        stdinSeen @?= ""
        send input (notify "exit" JNull)
        _ <- wait
        pure ()
  , testCase "a save while a build runs interrupts it and starts another" $ do
      dir <- workspace "replace" []
      let uri = pathToUri (dir </> "A.curly")
          command = "echo start >> log.txt; sleep 2; echo end >> log.txt"
      withServer [] $ \input output wait -> do
        send input (buildSession dir command)
        _ <- receive output
        send input (didOpen uri "curly" 1 "let x = 1\n")
        waitFor "the first build to start" ((== ["start"]) . lines <$> readLog dir)
        send input (didSave uri)
        _ <- receiveUntil output (isLog "curly-lsp: the build ended with exit code 0")
        entries <- lines <$> readLog dir
        entries @?= ["start", "start", "end"]
        send input (notify "exit" JNull)
        _ <- wait
        pure ()
  , testCase "the end of the session interrupts a build that is running" $ do
      dir <- workspace "interrupt" []
      let uri = pathToUri (dir </> "A.curly")
      withServer ["--build-command=echo $$ > pid.txt; exec sleep 30"] $ \input output wait -> do
        send input (initializeWith (Just (pathToUri dir)) JNull)
        _ <- receive output
        send input (didOpen uri "curly" 1 "let x = 1\n")
        waitFor "the build to start" (doesFileExist (dir </> "pid.txt") >>= \e -> if e then not . null . words <$> readFile (dir </> "pid.txt") else pure False)
        pid <- head . words <$> readFile (dir </> "pid.txt")
        (alive, _, _) <- quick "kill" ["-0", pid] ""
        alive @?= ExitSuccess
        send input (request 3 "shutdown" JNull)
        _ <- receiveUntil output (\m -> field "id" m == Just (JInt 3))
        send input (notify "exit" JNull)
        code <- wait
        code @?= ExitSuccess
        waitFor "the command to end" ((/= ExitSuccess) . (\(c, _, _) -> c) <$> quick "kill" ["-0", pid] "")
  , testCase "a command that fails without a diagnostic is shown" $ do
      dir <- workspace "fails" []
      withServer [] $ \input output wait -> do
        send input (buildSession dir "echo 'no such target' >&2; exit 3")
        _ <- receive output
        send input (didOpen (pathToUri (dir </> "A.curly")) "curly" 1 "let x = 1\n")
        msgs <- receiveUntil output (\m -> field "method" m == Just (JString "window/showMessage"))
        messages "window/showMessage" msgs @?=
          [(2, "curly-lsp: the build failed (exit code 3) and its output has no diagnostic with a position. It ends:\nno such target")]
        send input (notify "exit" JNull)
        _ <- wait
        pure ()
  , testCase "--help names the build options" $ do
      (_, out, _) <- quick "curly-lsp" ["--help"] ""
      assertBool out ("--build-command=CMD" `isInfixOf` out && "curly build && cabal build" `isInfixOf` out)
      (code, _, err) <- quick "curly-lsp" ["--build-command="] ""
      (code, "needs a command" `isInfixOf` err) @?= (ExitFailure 2, True)
  ]
  where
    readLog dir = do
      exists <- doesFileExist (dir </> "log.txt")
      if exists then BC.unpack <$> BS.readFile (dir </> "log.txt") else pure ""

-- | Poll a condition for up to 30 seconds.
waitFor :: String -> IO Bool -> IO ()
waitFor what condition = go (300 :: Int)
  where
    go 0 = assertFailure ("timed out waiting for " ++ what)
    go n = do
      ok <- condition
      if ok then pure () else threadDelay 100000 >> go (n - 1)

-- | Run the server (cabal puts it on the PATH); the action gets its stdin,
-- its stdout and a way to wait for its exit code.  The whole session has ten
-- minutes, and the server is killed with its process group when the action
-- ends, however it ends.
withServer :: [String] -> (Handle -> Handle -> IO ExitCode -> IO a) -> IO a
withServer = withServerIn []

-- | 'withServer' with variables added to the environment of the server.
withServerIn :: [(String, String)] -> [String] -> (Handle -> Handle -> IO ExitCode -> IO a) -> IO a
withServerIn variables args action = do
  inherited <- getEnvironment
  let environment = variables ++ [kv | kv@(k, _) <- inherited, k `notElem` map fst variables]
  withCreateProcess (proc "curly-lsp" args) { std_in = CreatePipe, std_out = CreatePipe, create_group = True, env = Just environment } $ \i o _ process ->
    case (i, o) of
      (Just input, Just output) -> do
        hSetBinaryMode input True
        hSetBinaryMode output True
        (timeout (600 * 1000000) (action input output (limited "the server to exit" (waitForProcess process)))
           >>= maybe (assertFailure "the session with the server did not finish within ten minutes") pure)
          `finally` killGroup process
      _ -> assertFailure "no pipes"

-- | A short-lived child: its output, with a limit of a minute.
quick :: FilePath -> [String] -> String -> IO (ExitCode, String, String)
quick exe args = runTimed 60 (proc exe args)

limited :: String -> IO a -> IO a
limited what io = timeout (120 * 1000000) io >>= maybe (assertFailure ("timed out waiting for " ++ what)) pure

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
