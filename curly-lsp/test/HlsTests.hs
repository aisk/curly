-- | The proxy for haskell-language-server as a process: @curly-lsp --hls=...@
-- with a scripted peer behind it ("FakeHls", which is this test executable
-- under an environment variable), and, if @CURLY_TEST_HLS@ is set, with the
-- real one.
--
-- @CURLY_TEST_HLS@ names three programs, separated by blanks: a
-- haskell-language-server, the compiler it was built for and a cabal, for
-- example @"haskell-language-server-9.12.4 ghc-9.12.4 cabal-3.14.2.0"@.  The
-- test copies @examples/gen-dir@ to a scratch directory, translates it with
-- @curly build@ and opens its sources.  Then it does the same with a
-- project of two packages, a program whose curly module imports a curly
-- module of a library, once as it is and once with a @hie.yaml@ that names
-- the components.  It runs without the network (the packages need nothing
-- but libraries that come with the compiler), keeps cabal's and the
-- language server's caches in the scratch directory, runs one language
-- server at a time and gives each ten minutes and a heap of 2 GB at most.
module HlsTests (tests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM, forM_, unless, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef
import Data.List (sort)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath
import System.IO
import System.Posix.Signals (nullSignal, sigKILL, signalProcess, signalProcessGroup)
import System.Process (CreateProcess (..), proc)
import GHC.Clock (getMonotonicTime)
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Lsp.Json
import Curly.Lsp.Uri
import qualified FakeHls
import ProcessTests (isLog, receive, receiveUntil, send, waitFor, withServerIn, workspace)
import TestUtil
import Timed (runTimed)

tests :: TestTree
tests = testGroup "hls" [testGroup "a scripted peer" scripted, real]

-- ---------------------------------------------------------------------------
-- The scripted peer

aText, bText :: Text
aText = "module A\nexport { twice, mistake }\nimport B { helper }\n\nfn twice(n: Int): Int = helper(n) + helper(n)\n\nlet mistake = (x: Int) => { return x }\n"
bText = "module B\nexport { helper }\nfn helper(n: Int): Int = n * 2\n"

-- | A workspace with two modules and their generated files, and a
-- directory for the peer to write to.
project :: String -> IO (FilePath, FilePath)
project name = do
  dir <- workspace name
    [ ("src/A.curly", aText), ("src/B.curly", bText)
    -- the content does not matter: the proxy hands over its own translation
    , ("gen/A.hs", "module A where\n"), ("gen/B.hs", "module B where\n")
    , ("fake/.keep", "") ]
  pure (dir, dir </> "fake")

-- | The server with the scripted peer as its haskell-language-server.
withFake :: FilePath -> [String] -> (Handle -> Handle -> IO ExitCode -> IO a) -> IO a
withFake fake args action = do
  self <- getExecutablePath
  withServerIn [(FakeHls.variable, fake)] (("--hls=" ++ self) : args) action `finally` reap fake

-- The peer must not outlive its test.
reap :: FilePath -> IO ()
reap fake = do
  pid <- peerPid fake
  forM_ pid $ \p -> void (try (signalProcess sigKILL p) :: IO (Either SomeException ()))

peerPid :: (Read a) => FilePath -> IO (Maybe a)
peerPid fake = do
  exists <- doesFileExist (fake </> "pid")
  -- read now: the next process writes the file again
  if exists then Just . read . BC.unpack <$> BS.readFile (fake </> "pid") else pure Nothing

alive :: FilePath -> IO Bool
alive fake = do
  pid <- peerPid fake
  case pid of
    Nothing -> pure False
    Just p -> either (\e -> const False (e :: SomeException)) (const True) <$> try (signalProcess nullSignal p)

open :: Handle -> FilePath -> Text -> IO ()
open input dir text = do
  send input (initializeWith (Just (pathToUri dir)) (JObject []))
  send input (notify "initialized" (JObject []))
  send input (didOpen (pathToUri (dir </> "src/A.curly")) "curly" 1 text)

isPublish :: Text -> (Value -> Bool) -> Value -> Bool
isPublish uri ok m =
  field "method" m == Just (JString "textDocument/publishDiagnostics")
    && path ["params", "uri"] m == Just (JString uri) && maybe False ok (field "params" m)

sources :: Value -> [Text]
sources params = sort [s | d <- fromMaybe [] (field "diagnostics" params >>= asArray), Just s <- [field "source" d >>= asText]]

methodsOf :: [Value] -> [Text]
methodsOf = mapMaybe (\m -> field "method" m >>= asText)

scripted :: [TestTree]
scripted =
  [ testCase "a session: documents, diagnostics, requests, the end" $ do
      (dir, fake) <- project "hls-session"
      let aUri = pathToUri (dir </> "src/A.curly")
      withFake fake [] $ \input output wait -> do
        open input dir aText
        -- curly's lint warning and the diagnostic of the peer end up in one list
        before <- receiveUntil output (isPublish aUri (\p -> sources p == ["curly", "fake"]))
        assertBool "nothing for a URI that is no file" $
          null [() | m <- before, Just (JString u) <- [path ["params", "uri"] m], "file://src" `T.isPrefixOf` u]
        let shownProgress = [m | m <- before, field "method" m `elem` map (Just . JString) ["window/workDoneProgress/create", "$/progress"]]
        assertBool "no progress for a client that has none" (null shownProgress)
        -- a request under an identifier the peer uses too
        send input (request 1 "textDocument/hover" (JObject
          [("textDocument", JObject [("uri", JString aUri)]), ("position", JObject [("line", JInt 4), ("character", JInt 26)])]))
        hover <- last <$> receiveUntil output (\m -> field "id" m == Just (JInt 1) && isJust (field "result" m))
        -- the peer was asked about the place of `helper` in the text it has
        texts <- mapMaybe (\m -> path ["params", "textDocument", "text"] m >>= asText) <$> FakeHls.received fake
        let (front, body) = T.breakOnEnd "twice" (head (filter ("twice" `T.isInfixOf`) texts))
            upTo = front <> fst (T.breakOn "helper" body)
            atHelper = T.concat [T.pack (show (T.count "\n" upTo)), ":", T.pack (show (T.length (T.takeWhileEnd (/= '\n') upTo) + 2))]
        path ["result", "contents", "value"] hover @?= Just (JString ("hover " <> atHelper <> " " <> pathToUri (dir </> "src/A.curly")))
        send input (request 2 "textDocument/completion" (JObject
          [("textDocument", JObject [("uri", JString aUri)]), ("position", JObject [("line", JInt 4), ("character", JInt 30)])]))
        completion <- last <$> receiveUntil output (\m -> field "id" m == Just (JInt 2))
        -- the name the module imports first, then what the peer has
        case path ["result", "items"] completion >>= asArray of
          Just (own : item : _) -> do
            field "label" own @?= Just (JString "helper")
            field "insertText" item @?= Just (JString "fromFake")
            (field "textEdit" item, field "command" item) @?= (Nothing, Nothing)
          other -> assertFailure (show other)
        send input (request 3 "shutdown" JNull)
        _ <- receiveUntil output (\m -> field "id" m == Just (JInt 3))
        send input (notify "exit" JNull)
        code <- wait
        code @?= ExitSuccess
      waitFor "the peer to be gone" (not <$> alive fake)
      got <- FakeHls.received fake
      -- both modules, though the editor opened one
      sort [u | m <- got, field "method" m == Just (JString "textDocument/didOpen"), Just (JString u) <- [path ["params", "textDocument", "uri"] m]]
        @?= [pathToUri (dir </> "gen/A.hs"), pathToUri (dir </> "gen/B.hs")]
      -- its two requests were answered, under its identifiers
      sort [n | m <- got, field "method" m == Nothing, Just (JInt n) <- [field "id" m]] @?= [1, 2]
      assertBool ("it was told to leave: " ++ show (methodsOf got)) (["shutdown", "exit"] == drop (length (methodsOf got) - 2) (methodsOf got))
  , testCase "completion in texts that do not translate: the peer has the word, and the translation again afterwards" $ do
      (dir, fake) <- project "hls-typing"
      let aUri = pathToUri (dir </> "src/A.curly")
          typed more = aText <> T.unlines more
          states :: [(String, Text, Int, Text, [Text])]
          states =
            [ ("an open call bracket", typed ["fn thrice(count: Int): Int = twice(co"], 7, "co", ["count"])
            , ("an open block", typed ["fn thrice(n: Int): IO<Unit> {", "  forM_(items) { item =>", "    putS"], 9, "putS", [])
            , ("an incomplete let", typed ["fn thrice(n: Int): Int {", "  let m = "], 8, "", ["n"])
            , ("behind a qualifier", typed ["fn thrice(n: Int): Int {", "  let m = M."], 8, "M.", [])
            , ("behind the dot of a record", typed ["fn thrice(n: Int): Int = twice(n.fie"], 7, "fie", [])
            , ("a type annotation", typed ["fn thrice(n: In"], 7, "In", [])
            , ("an import list", T.replace "import B { helper }" "import B { helper, hel" aText, 2, "hel", [])
            , ("the module of an import", T.replace "import B { helper }" "import B { helper }\nimport Data." aText, 3, "Data.", [])
            , ("a string interpolation", typed ["fn thrice(n: Int): String = \"${n}: ${sho"], 7, "sho", [])
            , ("the end of the file", aText <> "fn thrice(n: Int): Int = twice(helper(", 7, "", ["n"])
            ]
          labelsOf m = [l | i <- fromMaybe [] (path ["result", "items"] m >>= asArray), Just l <- [field "label" i >>= asText]]
          completionAt ident text line = request ident "textDocument/completion" (JObject
            [ ("textDocument", JObject [("uri", JString aUri)])
            , ("position", JObject [("line", JInt (toInteger line)), ("character", JInt (toInteger (T.length (T.splitOn "\n" text !! line))))]) ])
      shownToEditor <- withFake fake [] $ \input output wait -> do
        open input dir aText
        opened <- receiveUntil output (isPublish aUri (\p -> sources p == ["curly", "fake"]))
        during <- forM (zip [10 ..] states) $ \(ident, (name, text, line, word, own)) -> do
          send input (didChange aUri (ident - 8) text)
          send input (completionAt ident text line)
          got <- receiveUntil output (\m -> field "id" m == Just (JInt ident))
          let offered = labelsOf (last got)
          assertBool (name ++ ": the peer saw " ++ show word ++ ", offered " ++ show offered) (any ((word <> "|") `T.isPrefixOf`) offered)
          assertEqual (name ++ ": the names of the syntax tree come first") own (take (length own) offered)
          pure got
        -- requests on each other's heels, one of them cancelled: an answer for each
        let text = typed ["fn thrice(count: Int): Int = twice(co"]
        send input (didChange aUri 30 text)
        forM_ [40 .. 44] $ \ident -> send input (completionAt ident text 7)
        send input (notify "$/cancelRequest" (JObject [("id", JInt 44)]))
        send input (completionAt 45 text 7)
        hurried <- receiveUntil output (\m -> field "id" m == Just (JInt 45))
        sort [n | m <- hurried, Just (JInt n) <- [field "id" m]] @?= [40 .. 45]
        send input (request 3 "shutdown" JNull)
        end <- receiveUntil output (\m -> field "id" m == Just (JInt 3))
        send input (notify "exit" JNull)
        code <- wait
        code @?= ExitSuccess
        pure (opened ++ concat during ++ hurried ++ end)
      -- the diagnostic the peer has for a probe never reaches the editor, and its own stays
      assertBool "nothing about the probes" $
        null [() | m <- shownToEditor, d <- fromMaybe [] (path ["params", "diagnostics"] m >>= asArray), field "source" d == Just (JString "pragmas")]
      got <- FakeHls.received fake
      let changes = [ (version, text)
                    | m <- got, path ["params", "textDocument", "uri"] m == Just (JString (pathToUri (dir </> "gen/A.hs")))
                    , Just version <- [path ["params", "textDocument", "version"] m >>= asInteger]
                    , Just text <- [ path ["params", "textDocument", "text"] m >>= asText
                                   , path ["params", "contentChanges"] m >>= asArray >>= \cs -> case cs of
                                       [c] -> field "text" c >>= asText
                                       _ -> Nothing ] ]
          probing = T.isPrefixOf "{-# LANGUAGE CurlyLspCompletion #-}" . snd
          translation = snd (head changes)
      assertBool "the versions go up" (and (zipWith (<) (map fst changes) (drop 1 (map fst changes))))
      assertBool ("a probe for every state: " ++ show (length (filter probing changes))) (length (filter probing changes) >= length states + 1)
      -- behind every probe the translation, and never two probes in a row
      assertBool "the translation behind every probe" $
        and [not (probing x) || snd y == translation | (x, y) <- zip changes (drop 1 changes)] && not (probing (last changes))
      assertBool "nothing but the translation and probes" (all (\c -> probing c || snd c == translation) changes)
      let asked = [m | m <- got, field "method" m == Just (JString "textDocument/completion")]
      assertBool "the requests reached the peer" (length asked >= length states + 1)
  , testCase "the peer dies: the user is told, it is started again and gets the documents again" $ do
      (dir, fake) <- project "hls-crash"
      let aUri = pathToUri (dir </> "src/A.curly")
      withFake fake [] $ \input output wait -> do
        open input dir aText
        _ <- receiveUntil output (isPublish aUri (\p -> sources p == ["curly", "fake"]))
        first <- peerPid fake :: IO (Maybe Int)
        send input (didChange aUri 2 (aText <> "\nlet why: String = \"CRASH\"\n"))
        later <- receiveUntil output (isLog "curly-lsp: fake-hls 0 is running")
        case messages "window/showMessage" later of
          [(2, text)] -> assertBool (T.unpack text) ("ended unexpectedly (exit code 3)" `T.isInfixOf` text)
          other -> assertFailure (show other)
        -- its diagnostics went away with it
        assertBool "taken back" (any (isPublish aUri (\p -> sources p == ["curly"])) later)
        second <- peerPid fake
        assertBool "another process" (isJust second && second /= first)
        -- and come back from the new one
        _ <- receiveUntil output (isPublish aUri (\p -> sources p == ["curly", "fake"]))
        send input (request 3 "shutdown" JNull)
        _ <- receiveUntil output (\m -> field "id" m == Just (JInt 3))
        send input (notify "exit" JNull)
        code <- wait
        code @?= ExitSuccess
      got <- FakeHls.received fake
      length [() | m <- got, field "method" m == Just (JString "initialize")] @?= 2
      waitFor "the peer to be gone" (not <$> alive fake)
  , testCase "no such program: the user is told once and the server goes on as without it" $ do
      (dir, _) <- project "hls-missing"
      let aUri = pathToUri (dir </> "src/A.curly")
      withServerIn [] ["--hls=" ++ dir </> "no-such-program"] $ \input output wait -> do
        open input dir aText
        got <- receiveUntil output (\m -> field "method" m == Just (JString "window/showMessage"))
        case messages "window/showMessage" got of
          [(2, text)] -> assertBool (T.unpack text) ("could not be started" `T.isInfixOf` text)
          other -> assertFailure (show other)
        send input (didChange aUri 2 "module A\nexport { a }\nlet a: Int = f x\n")
        changed <- receiveUntil output (isPublish aUri (const True))
        map summaries (published aUri changed) @?= [[(2, 15, 2, 16, 1, "syntax/juxtaposition")]]
        send input (request 2 "textDocument/hover" (JObject
          [("textDocument", JObject [("uri", JString aUri)]), ("position", JObject [("line", JInt 2), ("character", JInt 3)])]))
        hover <- receive output
        (field "id" hover, field "result" hover) @?= (Just (JInt 2), Just JNull)
        send input (request 3 "shutdown" JNull)
        bye <- receive output
        field "id" bye @?= Just (JInt 3)
        send input (notify "exit" JNull)
        code <- wait
        code @?= ExitSuccess
  , testCase "the editor goes away without a word: the peer is ended with the server" $ do
      (dir, fake) <- project "hls-orphan"
      let aUri = pathToUri (dir </> "src/A.curly")
      withFake fake [] $ \input output wait -> do
        open input dir aText
        _ <- receiveUntil output (isPublish aUri (\p -> sources p == ["curly", "fake"]))
        running <- alive fake
        assertBool "the peer runs" running
        hClose input
        code <- wait
        code @?= ExitFailure 1
        waitFor "the peer to be gone" (not <$> alive fake)
  ]

-- ---------------------------------------------------------------------------
-- The real one

real :: TestTree
real = testCaseInfo "haskell-language-server on a copy of examples/gen-dir and on two packages (CURLY_TEST_HLS)" $ do
  named <- maybe [] words <$> lookupEnv "CURLY_TEST_HLS"
  case named of
    [] -> pure "not run: CURLY_TEST_HLS is not set"
    [hls, ghc, cabal] -> do
      one <- session hls ghc cabal
      two <- several False hls ghc cabal
      three <- several True hls ghc cabal
      pure (one ++ two ++ three)
    _ -> assertFailure "CURLY_TEST_HLS wants three words: a haskell-language-server, its compiler and a cabal"

-- | A client that reads in the background: everything the server sent, in
-- order, and the number for the next request.
data Client = Client Handle (IORef [Value]) (IORef Integer)

-- Wait for a message that came after the first @from@ ones.
await :: Client -> String -> Int -> Int -> (Value -> Bool) -> IO Value
await (Client _ inbox _) what seconds from ok = go (seconds * 200)
  where
    go :: Int -> IO Value
    go 0 = assertFailure ("timed out waiting for " ++ what)
    go n = do
      got <- drop from . reverse <$> readIORef inbox
      case filter ok got of
        (m : _) -> pure m
        [] -> threadDelay 5000 >> go (n - 1)

seen :: Client -> IO Int
seen (Client _ inbox _) = length <$> readIORef inbox

ask :: Client -> Text -> Value -> IO Value
ask c@(Client input _ counter) method params = do
  n <- atomicModifyIORef' counter (\i -> (i + 1, i))
  from <- seen c
  send input (request n method params)
  m <- await c (T.unpack method) 120 from (\m -> field "id" m == Just (JInt n) && field "method" m == Nothing)
  case field "error" m of
    Just e -> assertFailure (T.unpack method ++ ": " ++ show e)
    Nothing -> pure (fromMaybe JNull (field "result" m))

-- Ask again until the answer is good; the answer and how many seconds it took.
askUntil :: Client -> Int -> Text -> Value -> (Value -> Bool) -> IO (Value, Double)
askUntil c seconds method params ok = do
  start <- getMonotonicTime
  let go = do
        r <- ask c method params
        now <- getMonotonicTime
        if ok r then pure (r, now - start)
          else if now - start > fromIntegral seconds then assertFailure (T.unpack method ++ " kept answering " ++ take 300 (show r))
          else threadDelay 300000 >> go
  go

timed :: IO a -> IO (a, Double)
timed io = do
  start <- getMonotonicTime
  r <- io
  end <- getMonotonicTime
  pure (r, end - start)

session :: FilePath -> FilePath -> FilePath -> IO String
session hls ghc cabal = do
  dir <- workspace "hls-real" []
  let proj = dir </> "proj"
  -- the project: a copy of the example, translated
  forM_ ["cabal.project", "curly.toml", "wordfreq.cabal", "src/Main.curly", "src/WordFreq/Count.curly"] $ \f -> do
    createDirectoryIfMissing True (takeDirectory (proj </> f))
    copyFile (".." </> "examples" </> "gen-dir" </> f) (proj </> f)
  (built, _, problems) <- runTimed 60 ((proc "curly" ["build", "-q"]) { cwd = Just proj }) ""
  assertEqual problems ExitSuccess built
  (environment, pidFile) <- programs dir hls ghc cabal
  let bin = dir </> "bin"
      mainFile = proj </> "src/Main.curly"
      countFile = proj </> "src/WordFreq/Count.curly"
      mainUri = pathToUri mainFile
      countUri = pathToUri countFile
  mainText <- TE.decodeUtf8 <$> BS.readFile mainFile
  countText <- TE.decodeUtf8 <$> BS.readFile countFile
  peak <- newIORef (0 :: Int)
  let group = do
        exists <- doesFileExist pidFile
        if exists then Just . read . BC.unpack <$> BS.readFile pidFile else pure Nothing
      killAll = group >>= mapM_ (\g -> void (try (signalProcessGroup sigKILL g) :: IO (Either SomeException ())))
      groupAlive = group >>= maybe (pure False) (\g -> either (\e -> const False (e :: SomeException)) (const True) <$> try (signalProcessGroup nullSignal g))
  info <- (withServerIn environment ["--hls=" ++ bin </> "hls"] $ \input output wait -> do
    inbox <- newIORef []
    counter <- newIORef 2
    let c = Client input inbox counter
        reader = do
          m <- try (receive output) :: IO (Either SomeException Value)
          case m of
            Right v -> atomicModifyIORef' inbox (\vs -> (v : vs, ())) >> reader
            Left _ -> pure ()
        sample = do
          g <- group
          forM_ g $ \pid -> do
            kb <- groupMemory (fromIntegral pid)
            atomicModifyIORef' peak (\p -> let m = max p kb in m `seq` (m, ()))
          threadDelay 250000
          sample
        at uri l ch = JObject [("textDocument", JObject [("uri", JString uri)]), ("position", JObject [("line", JInt l), ("character", JInt ch)])]
        location uri (l1, c1) (l2, c2) = JObject
          [ ("uri", JString uri)
          , ("range", JObject [ ("start", JObject [("line", JInt l1), ("character", JInt c1)])
                              , ("end", JObject [("line", JInt l2), ("character", JInt c2)]) ]) ]
        typeErrors params = [s | s@(_, _, _, _, 1, _) <- summaries params]
        diagnosticsOf uri from what ok = await c what 120 from (isPublish uri ok)
    _ <- forkIO reader
    _ <- forkIO sample
    send input (request 1 "initialize" (JObject
      [ ("processId", JNull), ("rootUri", JString (pathToUri proj))
      , ("capabilities", JObject [("window", JObject [("workDoneProgress", JBool True)])])
      , ("initializationOptions", JObject []) ]))
    capabilities <- await c "initialize" 60 0 (\m -> field "id" m == Just (JInt 1))
    path ["result", "capabilities", "hoverProvider"] capabilities @?= Just (JBool True)
    send input (notify "initialized" (JObject []))
    start <- getMonotonicTime
    send input (didOpen mainUri "curly" 1 mainText)
    _ <- await c "the language server to run" 120 0 $ \m ->
      isLog "curly-lsp: " m && maybe False (" is running for 2 curly module(s)" `T.isInfixOf`) (path ["params", "message"] m >>= asText)
    running <- getMonotonicTime

    -- hover: the first answer comes when the project is loaded
    (hover, _) <- askUntil c 300 "textDocument/hover" (at mainUri 11 17) (/= JNull)
    loaded <- getMonotonicTime
    let hoverText = fromMaybe "" (path ["contents", "value"] hover >>= asText)
    assertBool ("the type in curly notation: " ++ T.unpack hoverText) ("countWords : Text -> Map<Text, Int>" `T.isInfixOf` hoverText)
    assertBool ("the source, not the generated file: " ++ T.unpack hoverText)
               (T.pack countFile `T.isInfixOf` hoverText && not ("gen/" `T.isInfixOf` hoverText))
    field "range" hover @?= field "range" (location mainUri (11, 15) (11, 25))
    (_, hoverTime) <- timed (ask c "textDocument/hover" (at mainUri 13 20))

    -- definitions: in the module, and in another one
    (same, sameTime) <- timed (ask c "textDocument/definition" (at mainUri 11 28))
    same @?= JArray [location mainUri (7, 3) (7, 9)]
    (other, otherWait) <- askUntil c 60 "textDocument/definition" (at mainUri 11 17) (`notElem` [JNull, JArray []])
    other @?= JArray [location countUri (14, 10) (14, 20)]

    -- references: in the module, and from the definition in the other module
    let including = JObject [("includeDeclaration", JBool True)]
        references uri l ch = case at uri l ch of
          JObject members -> JObject (members ++ [("context", including)])
          v -> v
    (local, referencesTime) <- timed (ask c "textDocument/references" (references mainUri 11 8))
    local @?= JArray [location mainUri (11, 6) (11, 12), location mainUri (12, 15) (12, 21)]
    (across, acrossWait) <- askUntil c 60 "textDocument/references" (references countUri 14 12)
      (\r -> location mainUri (11, 15) (11, 25) `elem` fromMaybe [] (asArray r))
    assertBool ("the definition itself: " ++ show across) (location countUri (14, 10) (14, 20) `elem` fromMaybe [] (asArray across))

    -- a type error, behind a character that is two UTF-16 units
    before <- seen c
    let wrong = T.replace "TIO.putStrLn(c.word <> \": \" <> tshow(c.times))" "TIO.putStrLn(\"😀\" <> c.times)" mainText
    assertBool "the example has the line" (wrong /= mainText)
    (planted, errorTime) <- timed $ do
      send input (didChange mainUri 2 wrong)
      diagnosticsOf mainUri before "the type error" (not . null . typeErrors)
    map (\(l1, c1, l2, c2, _, _) -> (l1, c1, l2, c2)) (typeErrors (fromMaybe JNull (field "params" planted))) @?= [(13, 25, 13, 32)]
    let errorSources = [s | d <- fromMaybe [] (path ["params", "diagnostics"] planted >>= asArray), Just s <- [field "source" d >>= asText]]
    assertBool ("from the type checker: " ++ show errorSources) (errorSources == ["typecheck"])
    corrected <- seen c
    (_, fixTime) <- timed $ do
      send input (didChange mainUri 3 mainText)
      diagnosticsOf mainUri corrected "the error to go" (null . typeErrors)

    -- completion: a name of the Prelude, a name of the other module, a qualified name
    let typed = T.replace "    TIO.putStrLn(c.word" "    putStrL\n    countW\n    TIO.putStrLn(c.word" mainText
        labels r = [l | i <- items r, Just l <- [field "label" i >>= asText]]
        items r = fromMaybe [] (asArray r) ++ fromMaybe [] (field "items" r >>= asArray)
    send input (didChange mainUri 4 typed)
    (prelude, completionTime) <- timed (ask c "textDocument/completion" (at mainUri 13 11))
    assertBool ("putStrLn among " ++ show (labels prelude)) ("putStrLn" `elem` labels prelude)
    assertBool "nothing that edits" (all (\i -> all (\k -> field k i == Nothing) ["textEdit", "additionalTextEdits", "command"]) (items prelude))
    resolved <- ask c "completionItem/resolve" (head [i | i <- items prelude, field "label" i == Just (JString "putStrLn")])
    let detail = fromMaybe "" (field "detail" resolved >>= asText)
    assertBool ("the type of the item in curly notation: " ++ show detail) (": String -> IO<Unit>" `T.isPrefixOf` detail)
    imported <- ask c "textDocument/completion" (at mainUri 14 10)
    assertBool ("countWords among " ++ show (labels imported)) ("countWords" `elem` labels imported)
    send input (didChange mainUri 5 mainText)
    send input (didOpen countUri "curly" 1 countText)
    let partial = T.replace "M.insertWith((+), w, 1, seen)" "M.insertW((+), w, 1, seen)" countText
    assertBool "the example has the call" (partial /= countText)
    send input (didChange countUri 2 partial)
    qualified <- ask c "textDocument/completion" (at countUri 15 30)
    assertBool ("insertWith among " ++ show (labels qualified)) ("insertWith" `elem` labels qualified)
    send input (didChange countUri 3 countText)

    -- completion while typing: texts that do not translate, the cursor at the ¦
    let line = "    TIO.putStrLn(c.word <> \": \" <> tshow(c.times))"
        swap old new base = let (front, rest) = T.breakOn old base in front <> new <> T.drop (T.length old) rest
        cut old new base = fst (T.breakOn old base) <> new <> "\n"
        behind old new base = let (front, rest) = T.breakOn old base
                                  (upTo, more) = T.breakOn "\n" rest
                              in front <> upTo <> "\n" <> new <> more
        append new base = base <> "\n" <> new <> "\n"
        inMain = (mainUri, mainText)
        inCount = (countUri, countText)
        states :: [(String, (Text, Text), Text -> Text, [Text])]
        states =
          [ ("an open call bracket", inMain, swap line "    TIO.putStrLn(c.word <> \": \" <> tsh¦", ["tshow"])
          , ("a local name in an open call", inMain, behind "let counts =" "  let best = top(3, cou¦", ["counts"])
          , ("an open block at the end of the file", inMain, cut line "    TIO.putS¦", ["putStrLn"])
          , ("an incomplete let behind a qualifier", inCount, behind "let counted =" "  let keys = M.¦", ["assocs"])
          , ("a qualified name in an open call", inCount, behind "let counted =" "  let keys = sum(M.ele¦", ["elems"])
          , ("the variable of an unfinished arm", inCount, append "fn describe(c: Count): Text = match (c.times) {\n  0 -> T.pack(\"none\")\n  many -> tshow(ma¦", ["many"])
          , ("the result type of a declaration", inCount, append "fn total(counts: M.Map<Text, Int>): In¦", ["Int"])
          , ("a qualified type", inCount, append "fn total(counts: M.Ma¦", ["Map"])
          , ("a type of the module", inCount, append "fn render(c: Cou¦", ["Count"])
          , ("behind the dot of a record", inMain, swap line "    TIO.putStrLn(c.wo¦", ["word"])
          , ("an import list", inCount, swap "import Data.List { sortBy }" "import Data.List { sortBy, sortO¦", ["sortOn"])
          , ("the module of an import", inCount, behind "import Data.Text as T" "import Data.Li¦", ["List"])
          , ("a string interpolation", inMain, swap line "    TIO.putStrLn(\"${c.word}: ${tsh¦", ["tshow"])
          , ("a field in a string interpolation", inMain, swap line "    TIO.putStrLn(\"${c.word}: ${tshow(c.ti¦)}\")", ["times"])
          , ("a parameter at the end of the file", inCount, append "fn total(counts: M.Map<Text, Int>): Int = sum(M.elems(cou¦", ["counts"])
          , ("the parameter of a lambda", inCount, swap ", w, 1, seen), M.empty, tokens(text))" ", w, 1, se¦", ["seen"])
          , ("a loop variable", inMain, swap ("  forM_(top(3, counts)) { c =>\n" <> line) "  for (let entry <- top(3, counts)) {\n    TIO.putStrLn(ent¦", ["entry"])
          , ("a constraint", inCount, swap "where Show<a> = T.pack(show(x))" "where Sh¦", ["Show"])
          , ("damage elsewhere in the file", inCount, swap "  take(n, sortBy(comparing" "fn broken(: Int = 1\n  take(n, sortB¦y(comparing", ["sortBy"])
          , ("a local function", inCount, swap "  take(n, sortBy(comparing(c => (Down(c.times), c.word)), counted))" "  fn score(c: Count): Int = c.times\n  take(n, sortBy(comparing(sco¦", ["score"])
          ]
    beforeTyping <- seen c
    typingTimes <- forM (zip [10 ..] states) $ \(version, (name, (uri, base), edit, wanted)) -> do
      let (front, back) = T.breakOn "¦" (edit base)
          text = front <> T.drop 1 back
          l = toInteger (T.count "\n" front)
          ch = toInteger (T.length (T.takeWhileEnd (/= '\n') front))
      assertBool (name ++ ": the example has the place") (not (T.null back))
      send input (didChange uri (2 * version) text)
      (offered, time) <- timed (ask c "textDocument/completion" (at uri l ch))
      assertBool (name ++ ": " ++ show wanted ++ " among " ++ show (labels offered)) (all (`elem` labels offered) wanted)
      assertBool (name ++ ": nothing that edits") (all (\i -> all (\k -> field k i == Nothing) ["textEdit", "additionalTextEdits", "command"]) (items offered))
      send input (didChange uri (2 * version + 1) base)
      pure time
    -- afterwards the language server has the translation again: the answers are those of before
    (again, _) <- askUntil c 60 "textDocument/hover" (at mainUri 11 17) (/= JNull)
    field "range" again @?= field "range" (location mainUri (11, 15) (11, 25))
    there <- ask c "textDocument/definition" (at mainUri 11 28)
    there @?= JArray [location mainUri (7, 3) (7, 9)]
    -- and an error that comes now is at its place
    planting <- seen c
    send input (didChange mainUri 80 wrong)
    replanted <- diagnosticsOf mainUri planting "the type error again" (not . null . typeErrors)
    map (\(l1, c1, l2, c2, _, _) -> (l1, c1, l2, c2)) (typeErrors (fromMaybe JNull (field "params" replanted))) @?= [(13, 25, 13, 32)]
    cleared <- seen c
    send input (didChange mainUri 81 mainText)
    _ <- diagnosticsOf mainUri cleared "the error to go again" (null . typeErrors)
    typingMessages <- drop beforeTyping . reverse <$> readIORef inbox
    assertBool "nothing of the probes is shown" $
      null [d | m <- typingMessages, d <- fromMaybe [] (path ["params", "diagnostics"] m >>= asArray)
              , field "source" d == Just (JString "pragmas") || maybe False ("CurlyLspCompletion" `T.isInfixOf`) (field "message" d >>= asText)]

    -- the outline is curly's own, with the language server running
    outline <- ask c "textDocument/documentSymbol" (JObject [("textDocument", JObject [("uri", JString mainUri)])])
    [n | s <- fromMaybe [] (asArray outline), Just n <- [field "name" s >>= asText]] @?= ["sample", "main"]

    everything <- reverse <$> readIORef inbox
    assertBool "no diagnostics for anything but the two sources" $
      null [u | m <- everything, field "method" m == Just (JString "textDocument/publishDiagnostics")
              , Just (JString u) <- [path ["params", "uri"] m], u `notElem` [mainUri, countUri]]
    let progress = length [() | m <- everything, field "method" m == Just (JString "$/progress")]

    n <- atomicModifyIORef' counter (\i -> (i + 1, i))
    send input (request n "shutdown" JNull)
    _ <- await c "shutdown" 60 0 (\m -> field "id" m == Just (JInt n))
    send input (notify "exit" JNull)
    code <- wait
    code @?= ExitSuccess
    waitFor "the language server to be gone" (not <$> groupAlive)
    kb <- readIORef peak
    let ms :: Double -> String
        ms t = show (round (t * 1000) :: Int) ++ " ms"
        s1 :: Double -> String
        s1 t = show (fromIntegral (round (t * 10) :: Int) / 10 :: Double) ++ " s"
    pure (unlines
      [ "start: the language server answered initialize after " ++ s1 (running - start) ++ ", the first hover after " ++ s1 (loaded - start)
      , "hover " ++ ms hoverTime ++ ", definition " ++ ms sameTime ++ " (in another module: first answer after " ++ s1 otherWait ++ ")"
      , "references " ++ ms referencesTime ++ " (from another module: first complete answer after " ++ s1 acrossWait ++ ")"
      , "a type error " ++ ms errorTime ++ " after the change, gone " ++ ms fixTime ++ " after the correction; completion " ++ ms completionTime
      , "completion while typing, " ++ show (length typingTimes) ++ " texts that do not translate: median "
          ++ ms (sort typingTimes !! (length typingTimes `div` 2)) ++ ", slowest " ++ ms (maximum typingTimes)
      , "progress notifications passed on: " ++ show progress
      , "peak memory of the language server and its children: " ++ show (kb `div` 1024) ++ " MB" ]))
    `finally` killAll
  left <- groupAlive
  assertBool "no process of the language server is left" (not left)
  pure info

-- | The programs under the names the language server looks for, in @bin@ of
-- the scratch directory, and the language server itself as @bin/hls@: its
-- process group in a file, ten minutes, 2 GB of heap.  The environment for
-- the server, and the file with the process group.
programs :: FilePath -> FilePath -> FilePath -> FilePath -> IO ([(String, String)], FilePath)
programs dir hls ghc cabal = do
  let bin = dir </> "bin"
      pidFile = dir </> "hls.pid"
  createDirectoryIfMissing True bin
  let ghcPkg = case T.stripPrefix "ghc" (T.pack (takeFileName ghc)) of
        Just rest -> replaceFileName ghc ("ghc-pkg" ++ T.unpack rest)
        Nothing -> "ghc-pkg"
  forM_ [("ghc", ghc), ("cabal", cabal), ("ghc-pkg", ghcPkg)] $ \(name, program) -> do
    found <- findExecutable program
    case found of
      Just file -> createFileLink file (bin </> name)
      Nothing -> unless (name == "ghc-pkg") (assertFailure (program ++ " is not on the PATH"))
  server <- findExecutable hls >>= maybe (assertFailure (hls ++ " is not on the PATH")) pure
  writeFile (bin </> "hls") (unlines
    [ "#!/bin/sh", "echo $$ > '" ++ pidFile ++ "'"
    , "exec timeout -k 5 600 '" ++ server ++ "' \"$@\" +RTS -M2g -RTS" ])
  permissions <- getPermissions (bin </> "hls")
  setPermissions (bin </> "hls") (setOwnerExecutable True permissions)
  writeFile (dir </> "cabal-config") "jobs: 2\n"
  searchPath <- fromMaybe "" <$> lookupEnv "PATH"
  pure ( [ ("PATH", bin ++ [searchPathSeparator] ++ searchPath)
         , ("CABAL_DIR", dir </> "cabal"), ("CABAL_CONFIG", dir </> "cabal-config"), ("XDG_CACHE_HOME", dir </> "cache") ]
       , pidFile )

-- | A project of two packages: the curly module of the program imports the
-- curly module of the library.  With a @hie.yaml@ that names the two
-- components, or without one.
several :: Bool -> FilePath -> FilePath -> FilePath -> IO String
several cradle hls ghc cabal = do
  dir <- workspace (if cradle then "hls-real-cradle" else "hls-real-packages") []
  let proj = dir </> "proj"
      countText = T.unlines
        [ "/// Counting words."
        , "module Words.Count"
        , ""
        , "/// How often a word is in a list."
        , "export fn tally(word: String, ws: [String]): Int ="
        , "  length(filter(w => w == word, ws))"
        , ""
        , "/// The length of the longest word."
        , "export fn longest(ws: [String]): Int = maximum(map(length, ws))" ]
      mainText = T.unlines
        [ "module Main"
        , ""
        , "import Words.Count"
        , ""
        , "let sample: [String] = words(\"the quick brown fox jumps over the lazy dog\")"
        , ""
        , "let main: IO<Unit> = do {"
        , "  let ws = sample"
        , "  putStrLn(\"the: \" <> show(tally(\"the\", ws)))"
        , "  print(longest(ws))"
        , "}" ]
      package name component = T.unlines
        ([ "cabal-version: 2.4", "name: " <> name, "version: 0.1.0.0", "build-type: Simple", "" ] ++ component
          ++ [ "    default-language: Haskell2010", "    ghc-options: -Wall", "    hs-source-dirs: gen" ])
  forM_ ([ ("cabal.project", "packages: lib app\n")
         , ("lib/words.cabal", package "words" ["library", "    exposed-modules: Words.Count", "    build-depends: base >=4.17 && <5"])
         , ("lib/src/Words/Count.curly", countText)
         , ("app/report.cabal", package "report" ["executable report", "    main-is: Main.hs", "    build-depends: base >=4.17 && <5, words"])
         , ("app/src/Main.curly", mainText) ]
         ++ [ ("hie.yaml", T.unlines
                [ "cradle:", "  cabal:"
                , "    - path: \"lib/gen\"", "      component: \"lib:words\""
                , "    - path: \"app/gen\"", "      component: \"report:exe:report\"" ]) | cradle ]) $ \(f, content) -> do
    createDirectoryIfMissing True (takeDirectory (proj </> f))
    BS.writeFile (proj </> f) (TE.encodeUtf8 content)
  -- each package has its own generated directory
  forM_ ["lib", "app"] $ \p -> do
    (built, _, problems) <- runTimed 60 ((proc "curly" ["build", "-q"]) { cwd = Just (proj </> p) }) ""
    assertEqual problems ExitSuccess built
  (environment, pidFile) <- programs dir hls ghc cabal
  let mainUri = pathToUri (proj </> "app/src/Main.curly")
      countUri = pathToUri (proj </> "lib/src/Words/Count.curly")
      group = do
        exists <- doesFileExist pidFile
        if exists then Just . read . BC.unpack <$> BS.readFile pidFile else pure Nothing
      killAll = group >>= mapM_ (\g -> void (try (signalProcessGroup sigKILL g) :: IO (Either SomeException ())))
      groupAlive = group >>= maybe (pure False) (\g -> either (\e -> const False (e :: SomeException)) (const True) <$> try (signalProcessGroup nullSignal g))
  info <- (withServerIn environment ["--hls=" ++ dir </> "bin" </> "hls"] $ \input output wait -> do
    inbox <- newIORef []
    counter <- newIORef 2
    let c = Client input inbox counter
        reader = do
          m <- try (receive output) :: IO (Either SomeException Value)
          case m of
            Right v -> atomicModifyIORef' inbox (\vs -> (v : vs, ())) >> reader
            Left _ -> pure ()
        at uri l ch = JObject [("textDocument", JObject [("uri", JString uri)]), ("position", JObject [("line", JInt l), ("character", JInt ch)])]
        location uri (l1, c1) (l2, c2) = JObject
          [ ("uri", JString uri)
          , ("range", JObject [ ("start", JObject [("line", JInt l1), ("character", JInt c1)])
                              , ("end", JObject [("line", JInt l2), ("character", JInt c2)]) ]) ]
        typeErrors params = [(l1, c1, l2, c2) | (l1, c1, l2, c2, 1, _) <- summaries params]
        errorsOf uri from what ok = do
          m <- await c what 120 from (isPublish uri (ok . typeErrors))
          pure (typeErrors (fromMaybe JNull (field "params" m)))
    _ <- forkIO reader
    send input (request 1 "initialize" (JObject
      [ ("processId", JNull), ("rootUri", JString (pathToUri proj)), ("capabilities", JObject []), ("initializationOptions", JObject []) ]))
    _ <- await c "initialize" 60 0 (\m -> field "id" m == Just (JInt 1))
    send input (notify "initialized" (JObject []))
    start <- getMonotonicTime
    send input (didOpen mainUri "curly" 1 mainText)
    _ <- await c "the language server to run" 120 0 $ \m ->
      isLog "curly-lsp: " m && maybe False (" is running for 2 curly module(s)" `T.isInfixOf`) (path ["params", "message"] m >>= asText)

    -- hover on a name of the other package
    (hover, _) <- askUntil c 300 "textDocument/hover" (at mainUri 8 29) (/= JNull)
    loaded <- getMonotonicTime
    let hoverText = fromMaybe "" (path ["contents", "value"] hover >>= asText)
    assertBool ("the type in curly notation: " ++ T.unpack hoverText) ("tally : (String, [String]) -> Int" `T.isInfixOf` hoverText)
    assertBool ("nothing of a generated file: " ++ T.unpack hoverText) (not ("gen/" `T.isInfixOf` hoverText))
    field "range" hover @?= field "range" (location mainUri (8, 27) (8, 32))

    -- its definition is in the source of the other package
    (definition, _) <- askUntil c 60 "textDocument/definition" (at mainUri 8 29) (`notElem` [JNull, JArray []])
    definition @?= JArray [location countUri (4, 10) (4, 15)]
    second <- ask c "textDocument/definition" (at mainUri 9 9)
    second @?= JArray [location countUri (8, 10) (8, 17)]

    -- references, asked for in the library: the definition and the use in the program
    let including = JObject [("includeDeclaration", JBool True)]
        references uri l ch = case at uri l ch of
          JObject members -> JObject (members ++ [("context", including)])
          v -> v
    (uses, _) <- askUntil c 60 "textDocument/references" (references countUri 4 12)
      (\r -> location mainUri (8, 27) (8, 32) `elem` fromMaybe [] (asArray r))
    sort (map show (fromMaybe [] (asArray uses))) @?= sort (map show [location countUri (4, 10) (4, 15), location mainUri (8, 27) (8, 32)])

    -- a type error in the program
    before <- seen c
    let wrong = T.replace "print(longest(ws))" "print(longest(3))" mainText
    send input (didChange mainUri 2 wrong)
    planted <- errorsOf mainUri before "the type error in the program" (not . null)
    planted @?= [(9, 16, 9, 17)]
    corrected <- seen c
    send input (didChange mainUri 3 mainText)
    _ <- errorsOf mainUri corrected "the error in the program to go" null

    -- completion of a name of the library, in a text that does not translate
    send input (didChange mainUri 4 (T.replace "  print(longest(ws))" "  print(longe" mainText))
    offered <- ask c "textDocument/completion" (at mainUri 9 13)
    let labels = [l | i <- fromMaybe [] (asArray offered) ++ fromMaybe [] (field "items" offered >>= asArray), Just l <- [field "label" i >>= asText]]
    assertBool ("longest among " ++ show labels) ("longest" `elem` labels)
    send input (didChange mainUri 5 mainText)

    -- a type error in the library
    send input (didOpen countUri "curly" 1 countText)
    inLibrary <- seen c
    send input (didChange countUri 2 (T.replace "map(length, ws)" "map(length, 1 + ws)" countText))
    broken <- errorsOf countUri inLibrary "the type error in the library" (not . null)
    broken @?= [(8, 59, 8, 60)]
    mended <- seen c
    send input (didChange countUri 3 countText)
    _ <- errorsOf countUri mended "the error in the library to go" null

    everything <- reverse <$> readIORef inbox
    assertBool "no diagnostics for anything but the two sources" $
      null [u | m <- everything, field "method" m == Just (JString "textDocument/publishDiagnostics")
              , Just (JString u) <- [path ["params", "uri"] m], u `notElem` [mainUri, countUri]]
    n <- atomicModifyIORef' counter (\i -> (i + 1, i))
    send input (request n "shutdown" JNull)
    _ <- await c "shutdown" 60 0 (\m -> field "id" m == Just (JInt n))
    send input (notify "exit" JNull)
    code <- wait
    code @?= ExitSuccess
    waitFor "the language server to be gone" (not <$> groupAlive)
    pure ("two packages" ++ (if cradle then " with a hie.yaml" else "")
            ++ ": the first hover, on a name of the other package, after "
            ++ show (fromIntegral (round ((loaded - start) * 10) :: Int) / 10 :: Double) ++ " s; definitions, references, completion and type errors in both\n"))
    `finally` killAll
  left <- groupAlive
  assertBool "no process of the language server is left" (not left)
  pure info

-- The resident memory, in kB, of the processes of a process group.
groupMemory :: Int -> IO Int
groupMemory group = do
  entries <- listDirectory "/proc"
  fmap sum $ forM [e | e <- entries, all (`elem` ['0' .. '9']) e] $ \pid -> do
    -- read at once: the process may be gone a moment later
    stat <- try (BC.unpack <$> BS.readFile ("/proc" </> pid </> "stat")) :: IO (Either SomeException String)
    case stat of
      -- pid (name) state ppid pgrp ...: the name can have blanks and parentheses
      Right text | (_ : _ : pgrp : _) <- words (reverse (takeWhile (/= ')') (reverse text))), pgrp == show group -> rss pid
      _ -> pure 0
  where
    rss pid = do
      status <- try (BC.unpack <$> BS.readFile ("/proc" </> pid </> "status")) :: IO (Either SomeException String)
      pure (case status of
        Right text -> sum [read kb | ("VmRSS:" : kb : _) <- map words (lines text)]
        Left _ -> 0)
