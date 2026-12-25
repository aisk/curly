-- | The proxy for haskell-language-server, with the server driven as a pure
-- function: the test reads what the server wants sent to the other language
-- server and plays its answers, so every message of both sides is in view.
-- Also the two things the proxy is built on: the map from source positions
-- to the generated text, and the modules of a project.
module ProxyTests (tests) where

import Control.Monad (forM, forM_, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
import System.FilePath
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Emit
import Curly.HsLex
import Curly.Lsp.Build
import Curly.Lsp.Hls
import Curly.Lsp.Json
import Curly.Lsp.Position
import Curly.Lsp.Probe (probeMarker)
import Curly.Lsp.Project
import Curly.Lsp.Server
import Curly.Lsp.SourceMap
import Curly.Parser
import Curly.Token
import Curly.Cst (nodeTokens)
import Curly.Position
import TestUtil

tests :: TestTree
tests = testGroup "proxy"
  [ testGroup "source map" sourceMaps
  , testGroup "project" projects
  , testGroup "start" starting
  , testGroup "documents" documents
  , testGroup "diagnostics" diagnostics
  , testGroup "requests" requests
  , testGroup "completion while typing" typing
  , testGroup "requests of the other server" serverRequests
  , testGroup "failures" failures
  , testGroup "settings" settings
  ]

-- ---------------------------------------------------------------------------
-- Fixtures

rootUri, aUri, bUri :: Text
rootUri = "file:///work"
aUri = "file:///work/src/A.curly"
bUri = "file:///work/src/B.curly"

aGen, bGen :: Text
aGen = "file:///work/gen/A.hs"
bGen = "file:///work/gen/B.hs"

aText, bText :: Text
aText = T.unlines
  [ "module A"
  , "export { twice, greet }"
  , "import B { helper }"
  , ""
  , "fn twice(n: Int): Int = helper(n) + helper(n)"
  , ""
  , "fn greet(name: String): String = \"😀😀\" ++ name"
  ]
bText = "module B\nexport { helper }\nfn helper(n: Int): Int = n * 2\n"

-- | The map between a source and the Haskell the proxy hands over for it.
mapOf :: FilePath -> Text -> SourceMap
mapOf output source = case emitSource (defaultEmitOptions (T.pack output)) source of
  (_, Just result) -> sourceMap source (erText result)
  (ds, Nothing) -> error ("the fixture does not translate: " ++ show ds)

-- | The Haskell the proxy has to hand over for a source.
haskellOf :: FilePath -> Text -> Text
haskellOf output = plainText . mapOf output

-- | The place in the generated text for one in the source, both as lines
-- and characters from 0 (in the source: code points, a tab up to the next
-- multiple of eight).
inA, inB :: (Int, Int) -> (Int, Int)
inA = generated aText
inB = generated bText

generated :: Text -> (Int, Int) -> (Int, Int)
generated source (l, c) = toGenerated Utf32 (mapOf "/work/gen/M.hs" source) (l + 1, c + 1)

modules :: [Module]
modules =
  [ Module "/work/src/A.curly" "/work/gen/A.hs" True (Just aText) False
  , Module "/work/src/B.curly" "/work/gen/B.hs" True (Just bText) False ]

-- | The settings a client sends to switch the proxy on.
hlsOn :: [(Text, Value)] -> Value
hlsOn more = JObject [("curly", JObject [("hls", JObject (("enable", JBool True) : more))])]

initializeHls :: Value -> Value
initializeHls options = request 1 "initialize" $ JObject
  [ ("processId", JNull)
  , ("rootUri", JString rootUri)
  , ("capabilities", JObject [("window", JObject [("workDoneProgress", JBool True)])])
  , ("initializationOptions", options)
  ]

-- ---------------------------------------------------------------------------
-- Driving

type Driver = IORef Session

newDriver :: IO Driver
newDriver = newIORef newSession

config :: Config
config = defaultConfig { cfgBackoff = 1000, cfgProcessId = Just 4242 }

event :: Driver -> Event -> IO ([Value], [Effect])
event driver e = do
  session <- readIORef driver
  let (session', out, effects, _) = step config session e
  writeIORef driver session'
  pure (unframe (BL.toStrict (B.toLazyByteString out)), effects)

-- | A message of the editor.
client :: Driver -> Value -> IO ([Value], [Effect])
client driver = event driver . Received . framed

-- | A message of the other language server, of a generation.
server :: Driver -> Int -> Value -> IO ([Value], [Effect])
server driver generation = event driver . HlsOutput generation . framed

-- | The messages for the other language server among effects.
toServer :: [Effect] -> [Value]
toServer effects = concat [unframe bytes | HlsSend _ bytes <- effects]

methodsOf :: [Value] -> [Text]
methodsOf = mapMaybe (\m -> field "method" m >>= asText)

withMethod :: Text -> [Value] -> [Value]
withMethod method = filter (\m -> field "method" m == Just (JString method))

answer :: Integer -> Value -> Value
answer n result = JObject [("jsonrpc", JString "2.0"), ("id", JInt n), ("result", result)]

-- | A session up to the point where the other server has the documents:
-- the driver, the generation of the process, and what was sent to it after
-- its answer to @initialize@.
ready :: Value -> [Module] -> Text -> IO (Driver, Int, [Value])
ready options found text = do
  driver <- newDriver
  _ <- client driver (initializeHls options)
  (_, scan) <- client driver (didOpen aUri "curly" 1 text)
  assertBool "a scan is asked for" (not (null [() | ScanProject _ <- scan]))
  (_, started) <- event driver (Scanned (Scan found))
  generation <- case [startGeneration s | StartHls s <- started] of
    [g] -> pure g
    other -> assertFailure ("one process is started, not " ++ show (length other))
  (_, opened) <- server driver generation (answer 1 (JObject [("capabilities", JObject
    [("completionProvider", JObject [("resolveProvider", JBool True)])])]))
  pure (driver, generation, toServer opened)

position :: Int -> Int -> Value
position l c = JObject [("line", JInt (toInteger l)), ("character", JInt (toInteger c))]

range :: (Int, Int) -> (Int, Int) -> Value
range (l1, c1) (l2, c2) = JObject [("start", position l1 c1), ("end", position l2 c2)]

at :: Text -> Int -> Int -> Value
at uri l c = JObject [("textDocument", JObject [("uri", JString uri)]), ("position", position l c)]

diagnostic :: (Int, Int) -> (Int, Int) -> Text -> Value
diagnostic s e message = JObject
  [ ("range", range s e), ("severity", JInt 1), ("code", JString "GHC-83865"), ("source", JString "typecheck")
  , ("message", JString message) ]

publishFor :: Text -> [Value] -> Value
publishFor uri ds = notify "textDocument/publishDiagnostics" (JObject [("uri", JString uri), ("diagnostics", JArray ds)])

-- | (start line, start character, end line, end character, source) of the
-- last diagnostics published for a document.
shown :: Text -> [Value] -> Maybe [(Integer, Integer, Integer, Integer, Text)]
shown uri out = case published uri out of
  [] -> Nothing
  ps -> Just
    [ (l1, c1, l2, c2, fromMaybe "" (field "source" d >>= asText))
    | d <- fromMaybe [] (field "diagnostics" (last ps) >>= asArray)
    , let (l1, c1, l2, c2, _, _) = head (summaries (JObject [("diagnostics", JArray [d])])) ]

-- ---------------------------------------------------------------------------

sourceMaps :: [TestTree]
sourceMaps =
  [ testCase "every name of the source is found in the generated text, and back" $
      forM_ [aText, bText, shifted, loops, marks, shows, tries] $ \source -> do
        let parsed = parseModule source
            sm = mapOf "/work/gen/M.hs" source
            index = lineIndex (plainText sm)
            names = [t | t <- nodeTokens (parseTree parsed), tokKind t `elem` [TkVarId, TkConId], not (tokAuto t), not (isKeyword (tokText t))]
        assertBool "the fixture has names" (length names > 5)
        forM_ names $ \t -> do
          let Span s e = tokSpan t
              -- the cursor behind the name, as when it has just been typed
              behind = positionToOffset Utf16 index (toGenerated Utf16 sm (posLine e, posCol e))
              front = behind - T.length (tokText t)
              place = T.unpack (tokText t) ++ " at " ++ show (posLine s, posCol s)
              text = T.take (T.length (tokText t) + 2) (T.drop (front - 1) (" " <> plainText sm))
          assertBool (place ++ ": the generated text has " ++ show text)
                     ((if tokText t == "Unit" then "(  )" else tokText t) == T.take (T.length (tokText t)) (T.drop front (plainText sm)))
          -- the names of an export list have no place in the translation: they stand for the definition
          unless (posLine s `elem` [n | (n, l) <- zip [1 ..] (T.lines source), "export {" `T.isPrefixOf` l]) $ (place, rangeToSource sm (offsetToLsp Utf32 index front, offsetToLsp Utf32 index behind))
            @?= (place, ((posLine s - 1, posCol s), (posLine e - 1, posCol e)))
  , testCase "the text has no position pragmas and is otherwise the one that is built" $ do
      let plain = haskellOf "/work/gen/M.hs" shifted
      -- the entries of the export list stand at their places in the source
      assertBool (T.unpack plain) ("module M ( area, describe) where" `T.isInfixOf` T.unwords (T.words plain))
      assertBool (T.unpack plain) (not (any (`T.isInfixOf` plain) ["{-# LINE", "{-# COLUMN"]))
      assertBool "its header" ("{-# LANGUAGE GHC2021" `T.isPrefixOf` plain)
  , testCase "without the pragmas the tokens are the same, those of every program of the repository" $ do
      let dirs = [".." </> "curly" </> "test" </> "compile" </> "programs", ".." </> "curly-tools" </> "test" </> "samples", ".." </> "examples" </> "gen-dir" </> "src"]
      files <- concat <$> mapM (\d -> map (d </>) . filter ((== ".curly") . takeExtension) <$> listDirectory d) dirs
      assertBool "there are some" (length files > 8)
      forM_ files $ \file -> do
        source <- TE.decodeUtf8 <$> BS.readFile file
        case emitSource (defaultEmitOptions "M.hs") source of
          (_, Just result) -> do
            let tokens = [hsText t | t <- hsLex defaultHsLexOptions { hsQuasiQuotes = True, hsThQuotes = True } (erText result), not (isPosition (hsText t))]
                plain = [hsText t | t <- hsLex defaultHsLexOptions { hsQuasiQuotes = True, hsThQuotes = True } (plainText (sourceMap source (erText result)))]
            (file, plain) @?= (file, tokens)
          (ds, Nothing) -> assertFailure (file ++ ": " ++ show ds)
  , testCase "a position in the generated text in UTF-16 units and in code points" $ do
      let source = "module M\nexport { s, t }\nlet s: String = \"\128512\"; let t: String = s\n"
          sm = mapOf "/work/gen/M.hs" source
          -- behind the last `s`: column 39 in code points
          (line, character) = toGenerated Utf16 sm (3, 39)
          physical = T.splitOn "\n" (plainText sm) !! line
          codePoints = length (takeWhile (< character) (scanl (+) 0 (map (units Utf16 . T.singleton) (T.unpack physical))))
      T.takeEnd 2 (T.take codePoints physical) @?= " s"
      (line, toSource sm (toGenerated Utf32 sm (3, 38))) @?= (2, (2, 38))
  , testCase "what the translation adds belongs to the source next to it" $ do
      let sm = mapOf "/work/gen/M.hs" "module M\nfn f(x: Int): Int {\n  if (x > 1) { return 2 }\n  x\n}\n"
          index = lineIndex (plainText sm)
          spot = T.length (fst (T.breakOn "else" (plainText sm)))
          (line, _) = toSource sm (offsetToLsp Utf32 index spot)
      assertBool ("line " ++ show line) (line `elem` [2, 3])
  , testCase "GHC's places in a message" $ do
      let sm = mapOf "/work/gen/M.hs" aText
          (l, c) = toGenerated Utf32 sm (5, 4)
      spanToSource sm ((l + 1, c + 1), (l + 1, c + 6)) @?= ((5, 4), (5, 9))
  ]
  where
    isPosition t = any (`T.isPrefixOf` t) ["{-# LINE ", "{-# COLUMN "]
    isKeyword = (`elem` ["export", "var", "stock", "break", "continue", "while", "for", "yield", "try", "catch", "finally"])
    loops = T.unlines
      [ "module M"
      , "fn search(limit: Int, items: [Int]): Maybe<Int> {"
      , "  var total = 0"
      , "  for (let item <- items, item > 1) {"
      , "    if (item > limit) { return Nothing }"
      , "    total = total + item"
      , "  }"
      , "  Just(total)"
      , "}"
      ]
    -- results of actions: their statements are written in front of the
    -- statement that uses them
    marks = T.unlines
      [ "module M"
      , "fn count(h: Handle, paths: [String]): IO<Int> {"
      , "  var n = 0"
      , "  while (not(atEnd(h)?)) { n = n + length(nextLine(h)?) }"
      , "  let sizes = (for (let p <- paths, exists(p)?) { yield length(readText(p)?.body) })?"
      , "  print(sum(sizes) + n + parse(input?)?)"
      , "  pure(n)"
      , "}"
      ]
    -- a `try`: its parts stand in the order of the source, in the function
    -- that the rest of the loop body is
    tries = T.unlines
      [ "module M"
      , "fn load(out: Handle, paths: [String]): IO<Int> {"
      , "  var n = 0"
      , "  for (let p <- paths) {"
      , "    let text = (try { readText(p) } catch (e: IOException) {"
      , "      report(e)"
      , "      continue"
      , "    } finally {"
      , "      flush(out)"
      , "    })?"
      , "    n = n + length(text)"
      , "  }"
      , "  try { finish(n) } catch (Failed(why)) { report(why) } catch (_: Other) { pure(Unit) }"
      , "  pure(n)"
      , "}"
      ]
    -- show insertions: the function that shows stands at the `#`
    shows = T.unlines
      [ "module M"
      , "fn report(name: String, sizes: [Int]): String ="
      , "  \"${name}: #{length(sizes)} files, #{sum(sizes) + 1} bytes, largest #{maximum(sizes)}\""
      , "fn card(name: String, n: Int): String = \"\"\""
      , "  name:  ${name}"
      , "    size: #{n} of #{n * 2}"
      , "  \"\"\""
      ]
    -- annotations that the translation moves into a signature, so that
    -- columns shift and COLUMN pragmas appear
    shifted = T.unlines
      [ "module M"
      , "export { area, describe }"
      , "data Shape { Circle { radius: Double }, Square { side: Double } }"
      , ""
      , "fn area(s: Shape): Double = match (s) {"
      , "  Circle { radius } -> pi * radius * radius"
      , "  Square { side } -> side * side"
      , "}"
      , ""
      , "fn describe(shapes: [Shape],"
      , "            label: String): String {"
      , "  let total = sum(map(area, shapes))"
      , "  label ++ show(total)"
      , "}"
      ]

projects :: [TestTree]
projects =
  [ testCase "the manifest names the pairs; a source it does not know goes by its path" $ do
      dir <- scratch "project-manifest"
      write (dir </> "lib/Data/Queue.curly") "module Data.Queue\n"
      write (dir </> "lib/curly.toml") "overloaded-strings = true\n"
      write (dir </> "src/New.curly") "module New\n"
      write (dir </> "src/.hidden/Skip.curly") "module Skip\n"
      write (dir </> "gen/Data/Queue.hs") "module Data.Queue where\n"
      write (dir </> "gen/.curly-manifest") "curly-manifest 1\nversion\t0.1.0.0\noptions\tline-path=relative\nfile\t0123456789abcdef\tData/Queue.hs\tlib/Data/Queue.curly\nfile\tffff\t../evil.hs\tsrc/Evil.curly\n"
      Scan found <- scanProject (ScanRequest dir defaultLayout)
      found @?=
        [ Module (dir </> "lib/Data/Queue.curly") (dir </> "gen/Data/Queue.hs") True (Just "module Data.Queue\n") True
        , Module (dir </> "src/New.curly") (dir </> "gen/New.hs") False (Just "module New\n") False ]
  , testCase "the packages below the root, with another output directory" $ do
      dir <- scratch "project-packages"
      write (dir </> "cabal.project") "packages: one two\n"
      write (dir </> "one/one.cabal") "name: one\n"
      write (dir </> "one/src/A.curly") "module A\n"
      write (dir </> "one/out/A.hs") ""
      write (dir </> "two/two.cabal") "name: two\n"
      write (dir </> "two/code/B.curly") "module B\n"
      Scan found <- scanProject (ScanRequest dir (Layout "out" ["src", "code"]))
      [(modSource m, modOutput m, modExists m) | m <- found] @?=
        [ (dir </> "one/src/A.curly", dir </> "one/out/A.hs", True)
        , (dir </> "two/code/B.curly", dir </> "two/out/B.hs", False) ]
  , testCase "a file that is not a manifest names nothing" $ do
      manifestEntries "something else\nfile\th\tA.hs\tsrc/A.curly\n" @?= []
      manifestEntries "curly-manifest 1\r\nfile\th\tA.hs\tsrc/A.curly\r\nfile\th\t/abs/B.hs\tsrc/B.curly\n" @?= [("A.hs", "src/A.curly")]
  ]
  where
    scratch name = do
      top <- createDirectoryIfMissing True (".." </> "dist-newstyle" </> "curly-lsp-tests") >> canonicalizePath (".." </> "dist-newstyle" </> "curly-lsp-tests")
      let dir = top </> name
      exists <- doesDirectoryExist dir
      if exists then removeDirectoryRecursive dir else pure ()
      createDirectoryIfMissing True dir
      pure dir
    write file content = do
      createDirectoryIfMissing True (takeDirectory file)
      BS.writeFile file (TE.encodeUtf8 content)

starting :: [TestTree]
starting =
  [ testCase "off by default: no capability, no scan, and hover is not a method" $ do
      driver <- newDriver
      (out, _) <- client driver (initializeHls (JObject []))
      map (path ["result", "capabilities", "hoverProvider"]) out @?= [Nothing]
      (_, effects) <- client driver (didOpen aUri "curly" 1 aText)
      effects @?= []
      (hover, passed) <- client driver (request 5 "textDocument/hover" (at aUri 4 25))
      (map (path ["error", "code"]) hover, passed) @?= ([Just (JInt (-32601))], [])
  , testCase "off: completion has the names of the syntax tree, and nothing to resolve" $ do
      driver <- newDriver
      (out, _) <- client driver (initializeHls (JObject []))
      map (path ["result", "capabilities", "completionProvider", "resolveProvider"]) out @?= [Just (JBool False)]
      let text = typed ["fn thrice(count: Int): Int = twice(co"]
      _ <- client driver (didOpen aUri "curly" 1 text)
      (reply, effects) <- client driver (request 5 "textDocument/completion" (at aUri 7 37))
      effects @?= []
      -- all of them: the editor does the choosing in an answer that is complete
      map (path ["result", "isIncomplete"]) reply @?= [Just (JBool False)]
      take 5 (concatMap labels reply) @?= ["count", "twice", "greet", "thrice", "helper"]
      [path ["result", "items"] m >>= asArray >>= \is -> pure [(field "kind" i, field "detail" i) | i <- take 2 is] | m <- reply]
        @?= [Just [(Just (JInt 6), Just (JString "local")), (Just (JInt 3), Nothing)]]
      (resolve, _) <- client driver (request 6 "completionItem/resolve" (JObject [("label", JString "count")]))
      map (path ["error", "code"]) resolve @?= [Just (JInt (-32601))]
      -- a document that is not a curly source
      _ <- client driver (didOpen "file:///work/app/Plain.hs" "haskell" 1 "module Plain where\n")
      (plain, _) <- client driver (request 7 "textDocument/completion" (at "file:///work/app/Plain.hs" 0 8))
      plain @?= [answer 7 JNull]
  , testCase "switched on: the capabilities, and a scan when a curly document is opened" $ do
      driver <- newDriver
      (out, _) <- client driver (initializeHls (hlsOn [("outDir", JString "out"), ("sourceDirs", JArray [JString "lib"])]))
      let capability k = path ["result", "capabilities", k] (head out)
      map capability ["hoverProvider", "definitionProvider", "referencesProvider"] @?= replicate 3 (Just (JBool True))
      (capability "completionProvider" >>= field "resolveProvider") @?= Just (JBool True)
      map capability ["renameProvider", "codeActionProvider"] @?= [Nothing, Nothing]
      (_, nothing) <- client driver (didOpen "file:///work/src/Plain.hs" "haskell" 1 "module Plain where\n")
      nothing @?= []
      (_, effects) <- client driver (didOpen aUri "curly" 1 aText)
      effects @?= [ScanProject (ScanRequest "/work" (Layout "out" ["lib"]))]
  , testCase "the process is started in the root and asked to initialize" $ do
      driver <- newDriver
      _ <- client driver (initializeHls (hlsOn [("path", JString "my-hls"), ("arguments", JArray [JString "-d"])]))
      _ <- client driver (didOpen aUri "curly" 1 aText)
      (out, effects) <- event driver (Scanned (Scan modules))
      out @?= []
      [s | StartHls s <- effects] @?= [HlsStart 1 "my-hls" ["--lsp", "-d"] "/work" 0]
      case toServer effects of
        [m] -> do
          (field "method" m, field "id" m) @?= (Just (JString "initialize"), Just (JInt 1))
          path ["params", "rootUri"] m @?= Just (JString rootUri)
          path ["params", "processId"] m @?= Just (JInt 4242)
          path ["params", "capabilities", "workspace", "applyEdit"] m @?= Just (JBool False)
          path ["params", "capabilities", "window", "workDoneProgress"] m @?= Just (JBool True)
          path ["params", "capabilities", "textDocument", "completion", "completionItem", "snippetSupport"] m @?= Just (JBool False)
          -- the style of generated text is nobody's business
          path ["params", "initializationOptions", "haskell", "plugin", "hlint", "globalOn"] m @?= Just (JBool False)
        other -> assertFailure ("one message, not " ++ show other)
  , testCase "all modules are opened, without position pragmas" $ do
      (_, _, opened) <- ready (hlsOn []) modules aText
      methodsOf opened @?= ["initialized", "workspace/didChangeConfiguration", "textDocument/didOpen", "textDocument/didOpen"]
      let docs = [fromMaybe JNull (path ["params", "textDocument"] m) | m <- withMethod "textDocument/didOpen" opened]
      map (field "uri") docs @?= [Just (JString aGen), Just (JString bGen)]
      map (field "languageId") docs @?= replicate 2 (Just (JString "haskell"))
      map (field "text") docs @?= [Just (JString (haskellOf "/work/gen/A.hs" aText)), Just (JString (haskellOf "/work/gen/B.hs" bText))]
  , testCase "the editor's text counts, not the file's; a module that does not translate is left out" $ do
      let edited = T.replace "helper(n) + helper(n)" "helper(n)" aText
          broken = [head modules, (modules !! 1) { modText = Just "module B\nexport { helper\n" }]
      (_, _, opened) <- ready (hlsOn []) broken edited
      [path ["params", "textDocument", "text"] m | m <- withMethod "textDocument/didOpen" opened]
        @?= [Just (JString (haskellOf "/work/gen/A.hs" edited))]
  , testCase "no generated file: nothing is started and the user is told once" $ do
      driver <- newDriver
      _ <- client driver (initializeHls (hlsOn []))
      _ <- client driver (didOpen aUri "curly" 1 aText)
      let missing = [m { modExists = False } | m <- modules]
      (out, effects) <- event driver (Scanned (Scan missing))
      effects @?= []
      case messages "window/showMessage" out of
        [(2, text)] -> assertBool (T.unpack text) ("/work/gen/A.hs" `T.isInfixOf` text && "curly build" `T.isInfixOf` text)
        other -> assertFailure (show other)
      -- a save looks again; the message is not repeated, and with the file there the process starts
      (_, again) <- client driver (didSave aUri)
      again @?= [ScanProject (ScanRequest "/work" defaultLayout)]
      (quiet, none) <- event driver (Scanned (Scan missing))
      (messages "window/showMessage" quiet, none) @?= ([], [])
      _ <- client driver (didSave aUri)
      (_, started) <- event driver (Scanned (Scan modules))
      length [() | StartHls _ <- started] @?= 1
  , testCase "without a workspace root nothing happens" $ do
      driver <- newDriver
      _ <- client driver (initializeWith Nothing (hlsOn []))
      (_, effects) <- client driver (didOpen aUri "curly" 1 aText)
      effects @?= []
  ]

documents :: [TestTree]
documents =
  [ testCase "a change that translates is handed on in full; one with syntax errors is not" $ do
      (driver, _, _) <- ready (hlsOn []) modules aText
      let longer = aText <> "\nfn thrice(n: Int): Int = helper(n) * 3\n"
      (_, e1) <- client driver (didChange aUri 2 longer)
      case toServer e1 of
        [m] -> do
          field "method" m @?= Just (JString "textDocument/didChange")
          path ["params", "textDocument"] m @?= Just (JObject [("uri", JString aGen), ("version", JInt 2)])
          path ["params", "contentChanges"] m @?= Just (JArray [JObject [("text", JString (haskellOf "/work/gen/A.hs" longer))]])
        other -> assertFailure (show other)
      (out, e2) <- client driver (didChange aUri 3 (longer <> "fn broken(: Int = (\n"))
      toServer e2 @?= []
      assertBool "curly's own diagnostics go on" (maybe False (not . null) (shown aUri out))
      (_, e3) <- client driver (didChange aUri 4 aText)
      [path ["params", "textDocument", "version"] m | m <- toServer e3] @?= [Just (JInt 3)]
  , testCase "a change that leaves the Haskell as it is sends nothing" $ do
      (driver, _, _) <- ready (hlsOn []) modules (aText <> "// a remark\n")
      (_, effects) <- client driver (didChange aUri 2 (aText <> "// another 1\n"))
      toServer effects @?= []
  , testCase "a save is passed on after the text, and the project is looked at again" $ do
      (driver, _, _) <- ready (hlsOn []) modules aText
      let longer = aText <> "\nfn thrice(n: Int): Int = helper(n) * 3\n"
      (_, effects) <- event driver (Received (framed (didChange aUri 2 longer) <> framed (didSave aUri)))
      methodsOf (toServer effects) @?= ["textDocument/didChange", "textDocument/didSave"]
      path ["params", "textDocument", "uri"] (last (toServer effects)) @?= Just (JString aGen)
      assertBool "a scan" (ScanProject (ScanRequest "/work" defaultLayout) `elem` effects)
  , testCase "a new module is opened, a module that is gone is closed, a file that changed is sent" $ do
      (driver, _, _) <- ready (hlsOn []) modules aText
      _ <- client driver (didSave aUri)
      let c = Module "/work/src/C.curly" "/work/gen/C.hs" True (Just "module C\nexport { c }\nlet c: Int = 1\n") False
          b' = (modules !! 1) { modText = Just (bText <> "\nlet extra: Int = 2\n") }
      (_, e1) <- event driver (Scanned (Scan [head modules, b', c]))
      [(field "method" m, path ["params", "textDocument", "uri"] m) | m <- toServer e1]
        @?= [ (Just (JString "textDocument/didChange"), Just (JString bGen))
            , (Just (JString "textDocument/didOpen"), Just (JString "file:///work/gen/C.hs")) ]
      _ <- client driver (didSave aUri)
      (_, e2) <- event driver (Scanned (Scan [head modules, c]))
      [(field "method" m, path ["params", "textDocument", "uri"] m) | m <- toServer e2]
        @?= [(Just (JString "textDocument/didClose"), Just (JString bGen))]
  , testCase "a document the editor closes stays open on the other side, with the text of the file" $ do
      (driver, _, _) <- ready (hlsOn []) modules aText
      let edited = aText <> "\nfn thrice(n: Int): Int = helper(n) * 3\n"
      _ <- client driver (didChange aUri 2 edited)
      (_, effects) <- client driver (didClose aUri)
      assertBool "a scan" (not (null [() | ScanProject _ <- effects]))
      (_, back) <- event driver (Scanned (Scan modules))
      [(field "method" m, path ["params", "contentChanges"] m) | m <- toServer back]
        @?= [(Just (JString "textDocument/didChange"), Just (JArray [JObject [("text", JString (haskellOf "/work/gen/A.hs" aText))]]))]
  ]

diagnostics :: [TestTree]
diagnostics =
  [ testCase "published under the curly URI, together with curly's own, columns converted" $ do
      -- a lint warning of curly's, and a smiley in front of the place GHC complains about
      let text = aText <> "\nlet noisy: IO<Unit> = do {\n  let line = getLine; g(x => { return x })\n  putStrLn(\"😀\" ++ line)\n}\n"
      (driver, generation, _) <- ready (hlsOn []) modules text
      (out, _) <- server driver generation (publishFor aGen
        [diagnostic (generated text (10, 18)) (generated text (10, 22)) "• Couldn't match type: IO String\n                 with: [Char]\n  Expected: String\n    Actual: IO String\n• In the second argument of ‘(++)’, namely ‘line’"])
      -- GHC's column 19 is the 18th code point; the smiley before it is two UTF-16 units
      shown aUri out @?= Just [(9, 31, 9, 39, "curly"), (10, 19, 10, 23, "typecheck")]
      let message = [m | d <- fromMaybe [] (field "diagnostics" (last (published aUri out)) >>= asArray)
                       , field "source" d == Just (JString "typecheck"), Just m <- [field "message" d >>= asText]]
      case message of
        [m] -> do
          assertBool ("types in curly notation: " ++ T.unpack m) ("IO<String>" `T.isInfixOf` m)
          assertBool ("the hint: " ++ T.unpack m) ("let line = getLine?" `T.isInfixOf` m)
        other -> assertFailure (show other)
  , testCase "a tab counts as GHC counts it" $ do
      let text = "module A\nexport { v }\nlet v: Int =\n\t1 + nope\n"
      (driver, generation, _) <- ready (hlsOn []) modules text
      -- behind a tab the first column is 9
      (out, _) <- server driver generation (publishFor aGen [diagnostic (generated text (3, 12)) (generated text (3, 16)) "Variable not in scope: nope"])
      [d | d@(_, _, _, _, source) <- fromMaybe [] (shown aUri out), source == "typecheck"] @?= [(3, 5, 3, 9, "typecheck")]
  , testCase "code points for a client that asked for them" $ do
      driver <- newDriver
      _ <- client driver (request 1 "initialize" (JObject
        [ ("rootUri", JString rootUri), ("initializationOptions", hlsOn [])
        , ("capabilities", JObject [("general", JObject [("positionEncodings", JArray [JString "utf-32"])])]) ]))
      _ <- client driver (didOpen aUri "curly" 1 aText)
      _ <- event driver (Scanned (Scan modules))
      _ <- server driver 1 (answer 1 (JObject []))
      (out, _) <- server driver 1 (publishFor aGen [diagnostic (inA (6, 41)) (inA (6, 45)) "no"])
      shown aUri out @?= Just [(6, 41, 6, 45, "typecheck")]
      (_, effects) <- client driver (request 2 "textDocument/hover" (at aUri 6 41))
      [path ["params", "position"] m | m <- toServer effects] @?= [Just (uncurry position (inA (6, 41)))]
  , testCase "a module that is not open in the editor gets its diagnostics too" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      (out, _) <- server driver generation (publishFor bGen [diagnostic (inB (2, 25)) (inB (2, 30)) "no"])
      shown bUri out @?= Just [(2, 25, 2, 30, "typecheck")]
      (gone, _) <- server driver generation (publishFor bGen [])
      shown bUri gone @?= Just []
  , testCase "what is not about a generated file of the project is dropped" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      forM_ ["file://src/A.curly", aUri, "file:///work/gen/Other.hs", "file:///elsewhere/gen/A.hs", "untitled:1"] $ \uri -> do
        (out, effects) <- server driver generation (publishFor uri [diagnostic (0, 0) (1, 0) "Loading the module failed"])
        (uri, out, effects) @?= (uri, [], [])
  , testCase "the same diagnostics again publish nothing" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      (first, _) <- server driver generation (publishFor aGen [diagnostic (inA (4, 24)) (inA (4, 30)) "no"])
      (again, _) <- server driver generation (publishFor aGen [diagnostic (inA (4, 24)) (inA (4, 30)) "no"])
      (length (published aUri first), again) @?= (1, [])
  , testCase "after an edit that does not translate they move with their lines" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      _ <- server driver generation (publishFor aGen [diagnostic (inA (4, 24)) (inA (4, 30)) "no"])
      (out, effects) <- client driver (didChange aUri 2 ("fn broken(: Int = (\n" <> aText))
      toServer effects @?= []
      [d | d@(_, _, _, _, source) <- fromMaybe [] (shown aUri out), source == "typecheck"] @?= [(5, 24, 5, 30, "typecheck")]
  , testCase "GHC's diagnostics of a build give way to those of the other server, curly's stay" $ do
      driver <- newDriver
      _ <- client driver (initializeHls (JObject [("curly", JObject
        [("hls", JObject [("enable", JBool True)]), ("build", JObject [("enable", JBool True)])])]))
      (_, opened) <- client driver (didOpen aUri "curly" 1 aText)
      let build = head [r | StartBuild r <- opened]
          output = "src/A.curly:5:25: error: [GHC-88464]\n    Variable not in scope: helper\nsrc/B.curly:3:5: warning: [lint/x]\n    a remark of curly\nsrc/B.curly:3:26: error: [GHC-1]\n    wrong\n"
      (built, _) <- event driver (Finished (BuildResult (reqGeneration build) "/work" (Right 1) output []
        (M.fromList [("/work/src/A.curly", aText), ("/work/src/B.curly", bText)])))
      fmap (map fifth) (shown aUri built) @?= Just ["ghc"]
      fmap (map fifth) (shown bUri built) @?= Just ["curly", "ghc"]
      (_, started) <- event driver (Scanned (Scan modules))
      let generation = head [startGeneration s | StartHls s <- started]
      _ <- server driver generation (answer 1 (JObject []))
      (out, _) <- server driver generation (publishFor aGen [diagnostic (inA (4, 24)) (inA (4, 30)) "no"] )
      fmap (map fifth) (shown aUri out) @?= Just ["typecheck"]
      (outB, _) <- server driver generation (publishFor bGen [])
      fmap (map fifth) (shown bUri outB) @?= Just ["curly"]
  , testCase "with raw messages the text is GHC's" $ do
      let text = aText <> "\nlet noisy: IO<Unit> = do {\n  let line = getLine\n  putStrLn(line)\n}\n"
      driver <- newDriver
      _ <- client driver (initializeHls (JObject [("curly", JObject
        [("hls", JObject [("enable", JBool True)]), ("build", JObject [("rawMessages", JBool True)])])]))
      _ <- client driver (didOpen aUri "curly" 1 text)
      _ <- event driver (Scanned (Scan modules))
      _ <- server driver 1 (answer 1 (JObject []))
      let message = "• Couldn't match type: IO String\n                 with: [Char]"
      (out, _) <- server driver 1 (publishFor aGen [diagnostic (generated text (10, 11)) (generated text (10, 15)) message])
      [m | d <- fromMaybe [] (field "diagnostics" (last (published aUri out)) >>= asArray)
         , field "source" d == Just (JString "typecheck"), Just m <- [field "message" d >>= asText]] @?= [message]
  ]
  where fifth (_, _, _, _, source) = source

requests :: [TestTree]
requests =
  [ testCase "hover: the generated URI, GHC's column, an identifier of the proxy; the answer back" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      -- on `name` at the end of line 7: two smileys in front, 41 code points, 43 units
      (out, effects) <- client driver (request 1 "textDocument/hover" (at aUri 6 43))
      out @?= []
      let (helperLine, helperColumn) = (\(l, c) -> (l + 1, c + 1)) (inB (2, 3))
          helperAt = T.concat ["/work/gen/B.hs:", T.pack (show helperLine), ":", T.pack (show helperColumn)]
      ident <- case toServer effects of
        [m] -> do
          field "method" m @?= Just (JString "textDocument/hover")
          field "params" m @?= Just (uncurry (at aGen) (inA (6, 41)))
          assertBool "not the identifier of the editor" (field "id" m /= Just (JInt 1))
          pure (fromMaybe JNull (field "id" m))
        other -> assertFailure (show other)
      (reply, _) <- event driver (HlsOutput generation (framed (JObject
        [ ("jsonrpc", JString "2.0"), ("id", ident)
        , ("result", JObject
            [ ("contents", JObject
                [ ("kind", JString "markdown")
                , ("value", JString ("```haskell\nhelper :: Map String [Int] -> Int\n```\n*Defined at " <> helperAt <> "* [here](file:///work/gen/B.hs#L" <> T.pack (show helperLine) <> ")")) ])
            , ("range", range (inA (6, 41)) (inA (6, 45))) ]) ])))
      reply @?=
        [ JObject
            [ ("jsonrpc", JString "2.0"), ("id", JInt 1)
            , ("result", JObject
                [ ("contents", JObject
                    [ ("kind", JString "markdown")
                    , ("value", JString "```haskell\nhelper : Map<String, [Int]> -> Int\n```\n*Defined at /work/src/B.curly:3:4* [here](file:///work/src/B.curly#L3)") ])
                , ("range", range (6, 43) (6, 47)) ]) ] ]
  , testCase "definition and references: locations in generated files become locations in sources" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      forM_ [("textDocument/definition", []), ("textDocument/references", [("context", JObject [("includeDeclaration", JBool True)])])] $ \(method, more) -> do
        let with base = case base of
              JObject members -> JObject (members ++ more)
              other -> other
        (_, effects) <- client driver (request 9 method (with (at aUri 4 26)))
        ident <- case toServer effects of
          [m] -> do
            field "method" m @?= Just (JString method)
            field "params" m @?= Just (with (uncurry (at aGen) (inA (4, 26))))
            pure (fromMaybe JNull (field "id" m))
          other -> assertFailure (show other)
        (reply, _) <- server driver generation (JObject
          [ ("jsonrpc", JString "2.0"), ("id", ident)
          , ("result", JArray
              [ JObject [("uri", JString bGen), ("range", range (inB (2, 3)) (inB (2, 9)))]
              , JObject [("uri", JString aGen), ("range", range (inA (6, 41)) (inA (6, 45)))]
              , JObject [("uri", JString "file:///work/app/Plain.hs"), ("range", range (1, 2) (1, 3))]
              , JObject [("uri", JString "file://src/A.curly"), ("range", range (0, 0) (0, 1))] ]) ])
        map (field "result") reply @?=
          [ Just (JArray
              [ JObject [("uri", JString bUri), ("range", range (2, 3) (2, 9))]
              , JObject [("uri", JString aUri), ("range", range (6, 43) (6, 47))]
              , JObject [("uri", JString "file:///work/app/Plain.hs"), ("range", range (1, 2) (1, 3))] ]) ]
        map (field "id") reply @?= [Just (JInt 9)]
  , testCase "locations: a place that only the translation has is left out, and none is there twice" $ do
      let exporting = "module B\nexport fn helper(n: Int): Int = n * 2\n"
          haskell = haskellOf "/work/gen/B.hs" exporting
          there = generated exporting
          -- the export list that the translation writes into the module header
          header = [ (l, T.length front)
                   | (l, text) <- zip [0 ..] (T.lines haskell), "module B" `T.isInfixOf` text
                   , let (front, found) = T.breakOn "B.helper" text, not (T.null found) ]
      (driver, generation, _) <- ready (hlsOn [])
        [head modules, Module "/work/src/B.curly" "/work/gen/B.hs" True (Just exporting) False] aText
      (_, effects) <- client driver (request 9 "textDocument/references" (at aUri 4 26))
      (l, ch) <- case header of
        [place] -> pure place
        other -> assertFailure ("the fixture has one export list: " ++ show other)
      (reply, _) <- server driver generation (answer' (head (toServer effects)) (JArray
        [ JObject [("uri", JString bGen), ("range", range (l, ch) (l, ch + 8))]
        , JObject [("uri", JString bGen), ("range", range (there (1, 10)) (there (1, 16)))]
        , JObject [("uri", JString bGen), ("range", range (there (1, 10)) (there (1, 16)))]
        , JObject [("uri", JString aGen), ("range", range (inA (4, 24)) (inA (4, 30)))] ]))
      map (field "result") reply @?=
        [ Just (JArray
            [ JObject [("uri", JString bUri), ("range", range (1, 10) (1, 16))]
            , JObject [("uri", JString aUri), ("range", range (4, 24) (4, 30))] ]) ]
  , testCase "a single location, and none" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      (_, e1) <- client driver (request 3 "textDocument/definition" (at aUri 4 26))
      (one, _) <- server driver generation (JObject
        [ ("jsonrpc", JString "2.0"), ("id", fromMaybe JNull (field "id" (head (toServer e1))))
        , ("result", JObject [("uri", JString bGen), ("range", range (inB (2, 3)) (inB (2, 9)))]) ])
      map (field "result") one @?= [Just (JObject [("uri", JString bUri), ("range", range (2, 3) (2, 9))])]
      (_, e2) <- client driver (request 4 "textDocument/definition" (at aUri 0 0))
      (none, _) <- server driver generation (answer' (head (toServer e2)) JNull)
      map (field "result") none @?= [Just JNull]
  , testCase "completion: the physical position, and items without edits" $ do
      (driver, generation, opened) <- ready (hlsOn []) modules aText
      let haskell = haskellOf "/work/gen/A.hs" aText
      assertBool "the fixture" (Just (JString haskell) `elem` map (path ["params", "textDocument", "text"]) opened)
      -- behind the first `helper` of line 5
      (_, effects) <- client driver (request 6 "textDocument/completion" (JObject
        [("textDocument", JObject [("uri", JString aUri)]), ("position", position 4 30), ("context", JObject [("triggerKind", JInt 1)])]))
      ident <- case toServer effects of
        [m] -> do
          field "method" m @?= Just (JString "textDocument/completion")
          path ["params", "textDocument", "uri"] m @?= Just (JString aGen)
          path ["params", "context"] m @?= Just (JObject [("triggerKind", JInt 1)])
          let l = maybe 0 fromInteger (path ["params", "position", "line"] m >>= asInteger)
              c = maybe 0 fromInteger (path ["params", "position", "character"] m >>= asInteger)
              before = T.take c (T.splitOn "\n" haskell !! l)
          assertBool ("the generated line up to the position: " ++ show before)
                     ("helper" `T.isSuffixOf` before && not ("helper(n) + helper" `T.isInfixOf` before))
          pure (fromMaybe JNull (field "id" m))
        other -> assertFailure (show other)
      (reply, _) <- server driver generation (JObject
        [ ("jsonrpc", JString "2.0"), ("id", ident)
        , ("result", JObject
            [ ("isIncomplete", JBool True)
            , ("items", JArray
                [ JObject
                    [ ("label", JString "helper"), ("detail", JString ":: Maybe Int -> Int\nfrom B")
                    , ("textEdit", JObject [("range", range (9, 1) (9, 7)), ("newText", JString "helper")])
                    , ("additionalTextEdits", JArray [JObject [("range", range (2, 0) (2, 0)), ("newText", JString "import B\n")]])
                    , ("command", JObject [("title", JString "extend import"), ("command", JString "x")])
                    , ("data", JObject [("resolveURI", JString aGen)]) ]
                , JObject [("label", JString "helpful"), ("insertText", JString "helpful"), ("textEdit", JObject [("newText", JString "other")])] ]) ]) ])
      map (field "result") reply @?=
        [ Just (JObject
            [ ("isIncomplete", JBool True)
            , ("items", JArray
                -- a name the import of the module lists: in curly's place in the order
                [ JObject [ ("label", JString "helper"), ("detail", JString ": Maybe<Int> -> Int\nfrom B")
                          , ("data", JObject [("resolveURI", JString aGen)]), ("insertText", JString "helper"), ("sortText", JString "!10000") ]
                , JObject [("label", JString "helpful"), ("insertText", JString "helpful")] ]) ]) ]
  , testCase "a request right behind a change: the change is handed on first" $ do
      (driver, _, _) <- ready (hlsOn []) modules aText
      let longer = aText <> "\nfn thrice(n: Int): Int = hel\n"
      (_, effects) <- event driver (Received (framed (didChange aUri 2 longer) <> framed (request 6 "textDocument/completion" (at aUri 8 28))))
      methodsOf (toServer effects) @?= ["textDocument/didChange", "textDocument/completion"]
  , testCase "resolving an item goes there and comes back without edits; one without data stays here" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      let item = JObject [("label", JString "helper"), ("data", JObject [("resolveURI", JString aGen)])]
      (_, effects) <- client driver (request 8 "completionItem/resolve" item)
      ident <- case toServer effects of
        [m] -> do
          (field "method" m, field "params" m) @?= (Just (JString "completionItem/resolve"), Just item)
          pure (fromMaybe JNull (field "id" m))
        other -> assertFailure (show other)
      (reply, _) <- server driver generation (JObject
        [ ("jsonrpc", JString "2.0"), ("id", ident)
        , ("result", JObject [("label", JString "helper"), ("documentation", JString "doc"), ("command", JObject [])]) ])
      reply @?= [answer 8 (JObject [("label", JString "helper"), ("documentation", JString "doc")])]
      let plain = JObject [("label", JString "x")]
      (here, none) <- client driver (request 9 "completionItem/resolve" plain)
      (here, toServer none) @?= ([answer 9 plain], [])
  , testCase "an error of the other server is passed on; a cancellation too" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      (_, effects) <- client driver (request 3 "textDocument/hover" (at aUri 4 26))
      let ident = fromMaybe JNull (field "id" (head (toServer effects)))
      (_, cancelled) <- client driver (notify "$/cancelRequest" (JObject [("id", JInt 3)]))
      [(field "method" m, path ["params", "id"] m) | m <- toServer cancelled] @?= [(Just (JString "$/cancelRequest"), Just ident)]
      let problem = JObject [("code", JInt (-32800)), ("message", JString "cancelled")]
      (reply, _) <- server driver generation (JObject [("jsonrpc", JString "2.0"), ("id", ident), ("error", problem)])
      reply @?= [JObject [("jsonrpc", JString "2.0"), ("id", JInt 3), ("error", problem)]]
      (_, unknown) <- client driver (notify "$/cancelRequest" (JObject [("id", JInt 77)]))
      toServer unknown @?= []
  , testCase "nothing that edits is passed on, and nothing for other documents" $ do
      (driver, _, _) <- ready (hlsOn []) modules aText
      forM_ ["textDocument/rename", "textDocument/codeAction", "textDocument/prepareRename", "workspace/executeCommand", "textDocument/rangeFormatting"] $ \method -> do
        (out, effects) <- client driver (request 5 method (at aUri 4 26))
        (method, map (path ["error", "code"]) out, effects) @?= (method, [Just (JInt (-32601))], [])
      -- the outline and formatting are curly's own
      (outline, none) <- client driver (request 6 "textDocument/documentSymbol" (JObject [("textDocument", JObject [("uri", JString aUri)])]))
      assertBool "the outline" (maybe False (not . null) (field "result" (head outline) >>= asArray))
      none @?= []
      _ <- client driver (didOpen "file:///work/app/Plain.hs" "haskell" 1 "module Plain where\n")
      (hover, silent) <- client driver (request 7 "textDocument/hover" (at "file:///work/app/Plain.hs" 0 8))
      (hover, silent) @?= ([answer 7 JNull], [])
  , testCase "before the other server is ready the answer is null" $ do
      driver <- newDriver
      _ <- client driver (initializeHls (hlsOn []))
      _ <- client driver (didOpen aUri "curly" 1 aText)
      (hover, _) <- client driver (request 2 "textDocument/hover" (at aUri 4 26))
      hover @?= [answer 2 JNull]
      _ <- event driver (Scanned (Scan modules))
      -- completion has the names of the syntax tree until then, and says that more will come
      (still, effects) <- client driver (request 3 "textDocument/completion" (at aUri 4 27))
      toServer effects @?= []
      map (path ["result", "isIncomplete"]) still @?= [Just (JBool True)]
      concatMap labels still @?= ["helper"]
  ]

answer' :: Value -> Value -> Value
answer' asked result = JObject [("jsonrpc", JString "2.0"), ("id", fromMaybe JNull (field "id" asked)), ("result", result)]

-- | The labels of the items of an answer to a completion request.
labels :: Value -> [Text]
labels m = [l | i <- fromMaybe [] (path ["result", "items"] m >>= asArray), Just l <- [field "label" i >>= asText]]

-- | The text and the version of a change handed to the other server.
changeOf :: Value -> Maybe (Integer, Text)
changeOf m = do
  JString "textDocument/didChange" <- field "method" m
  version <- path ["params", "textDocument", "version"] m >>= asInteger
  [change] <- path ["params", "contentChanges"] m >>= asArray
  text <- field "text" change >>= asText
  pure (version, text)

-- | A source that does not translate: the module with something being
-- typed behind it.
typed :: [Text] -> Text
typed more = aText <> T.unlines more

-- | Ask for completion at the end of a line of a source that was just
-- typed: what the editor is told at once, and what the other server gets.
completeAt :: Driver -> Integer -> Integer -> Text -> Int -> IO ([Value], [Value])
completeAt driver ident version text line = do
  let character = T.length (T.splitOn "\n" text !! line)
  (out, effects) <- event driver (Received (framed (didChange aUri version text)
                                           <> framed (request ident "textDocument/completion" (at aUri line character))))
  pure ([m | m <- out, field "id" m == Just (JInt ident)], toServer effects)

-- | The probe among messages for the other server: its version, the line
-- of the cursor up to the cursor, that line in the translation from one
-- column in front of the cursor, and the request.
probeOf :: Text -> [Value] -> IO (Integer, Text, Text, Value)
probeOf haskell handed = case handed of
  [change, asked] | Just (version, text) <- changeOf change -> do
    field "method" asked @?= Just (JString "textDocument/completion")
    path ["params", "textDocument", "uri"] asked @?= Just (JString aGen)
    assertBool "the marker" (probeMarker `T.isPrefixOf` text)
    let l = maybe 0 fromInteger (path ["params", "position", "line"] asked >>= asInteger)
        c = maybe 0 fromInteger (path ["params", "position", "character"] asked >>= asInteger)
        before = T.splitOn "\n" haskell
        changed = T.splitOn "\n" text
    -- one line is another, and the first one has the marker
    [n | (n, x, y) <- zip3 [0 :: Int ..] before changed, x /= y] @?= [0, l]
    pure (version, T.take c (changed !! l), T.drop (c - 1) (before !! l), asked)
  other -> assertFailure ("a change and a request, not " ++ show (methodsOf other))

typing :: [TestTree]
typing =
  [ testCase "a text that does not translate: a probe, the request, the translation again" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      let haskell = haskellOf "/work/gen/A.hs" aText
      (told, handed) <- completeAt driver 6 2 (typed ["fn thrice(count: Int): Int = twice(co"]) 7
      told @?= []
      (version, upTo, _, asked) <- probeOf haskell handed
      (version, T.strip upTo) @?= (2, "co")
      (reply, effects) <- server driver generation (answer' asked (JObject
        [ ("isIncomplete", JBool False)
        , ("items", JArray
            [ JObject [("label", JString "const"), ("kind", JInt 3), ("sortText", JString "00"), ("textEdit", JObject [("newText", JString "const")])]
            , JObject [("label", JString "count"), ("kind", JInt 3), ("detail", JString "from Data.Text")]
            , JObject [("label", JString "Const"), ("kind", JInt 22)]
            , JObject [("label", JString "COMPLETE"), ("kind", JInt 14)] ]) ]))
      -- the translation is there again, under the next version
      map changeOf (toServer effects) @?= [Just (3, haskell)]
      -- the parameter first; the function of that name from elsewhere is not it, and is not offered next to it
      map (field "id") reply @?= [Just (JInt 6)]
      concatMap labels reply @?= ["count", "const"]
      [field "detail" i | m <- reply, i <- fromMaybe [] (path ["result", "items"] m >>= asArray)] @?= [Just (JString "local"), Nothing]
      map (path ["result", "isIncomplete"]) reply @?= [Just (JBool True)]
      -- what translates next is the next version
      (_, later) <- client driver (didChange aUri 3 (typed ["fn thrice(count: Int): Int = twice(count)"]))
      map (fmap fst . changeOf) (toServer later) @?= [Just 4]
  , testCase "the word and the kind of place, for what is typed most" $ do
      let haskell = haskellOf "/work/gen/A.hs" aText
          value t = any (`T.isPrefixOf` t) ["twice n", "greet name"]
          signature t = any (`T.isPrefixOf` t) ["twice ::", "greet ::"]
          -- in front of the list of the import
          imported t = "B ( helper);" `T.isSuffixOf` t
          nowhere = T.null
          states :: [(String, Text, Int, Text, Text -> Bool, Bool)]
          states =
            [ ("an open call bracket", typed ["fn thrice(n: Int): Int = twice(hel"], 7, "hel", value, True)
            , ("an open block", typed ["fn thrice(n: Int): IO<Unit> {", "  forM_(items) { x =>", "    putS"], 9, "putS", value, True)
            , ("an incomplete let", typed ["fn thrice(n: Int): Int {", "  let m = "], 8, "", value, True)
            , ("behind a qualifier", typed ["fn thrice(n: Int): Int {", "  let m = M."], 8, "M.", value, True)
            , ("behind the dot of a record", typed ["fn thrice(n: Int): Int = twice(n.fie"], 7, "fie", value, False)
            , ("a type annotation", typed ["fn thrice(n: In"], 7, "In", signature, True)
            , ("a qualified type", typed ["fn thrice(n: M.Ma"], 7, "M.Ma", signature, True)
            , ("an import list", T.replace "import B { helper }" "import B { helper, hel" aText, 2, "hel", nowhere, True)
            , ("the module of an import", T.replace "import B { helper }" "import B { helper }\nimport Data." aText, 3, "Data.", imported, True)
            , ("a string interpolation", typed ["fn thrice(n: Int): String = \"${n}: ${sho"], 7, "sho", value, True)
            , ("the end of the file", aText <> "fn thrice(n: Int): Int = twice(helper(", 7, "", value, True)
            ]
      forM_ states $ \(name, text, line, word, place, context) -> do
        (driver, _, _) <- ready (hlsOn []) modules aText
        let character = T.length (T.splitOn "\n" text !! line)
            params = case at aUri line character of
              JObject members -> JObject (members ++ [("context", JObject [("triggerKind", JInt 2), ("triggerCharacter", JString ".")])])
              other -> other
        (out, effects) <- event driver (Received (framed (didChange aUri 2 text) <> framed (request 6 "textDocument/completion" params)))
        assertBool (name ++ ": no answer yet") (null [() | m <- out, field "id" m == Just (JInt 6)])
        (_, upTo, there, asked) <- probeOf haskell (toServer effects)
        assertEqual name word (T.strip upTo)
        assertBool (name ++ ": the cursor in the translation is at " ++ show there) (place there)
        -- behind the dot of a record the other server is not told of the dot: it would say nothing
        assertEqual name context (path ["params", "context"] asked /= Nothing)
  , testCase "no probe where there is no name to complete" $ do
      (driver, _, _) <- ready (hlsOn []) modules aText
      forM_ [(3, "fn thrice(n: Int): String = twice(\"hel"), (4, "fn thrice(n: Int): Int = twice( // hel"), (5, "fn thrice(cou")] $ \(ident, line) -> do
        (told, handed) <- completeAt driver ident ident (typed [line]) 7
        handed @?= []
        map (field "result") told @?= [Just (JObject [("isIncomplete", JBool False), ("items", JArray [])])]
  , testCase "cancelled: the other server is told, and gets the translation back with its answer" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      let haskell = haskellOf "/work/gen/A.hs" aText
      (_, handed) <- completeAt driver 6 2 (typed ["fn thrice(n: Int): Int = twice(hel"]) 7
      (_, _, _, asked) <- probeOf haskell handed
      (_, cancelled) <- client driver (notify "$/cancelRequest" (JObject [("id", JInt 6)]))
      [(field "method" m, path ["params", "id"] m) | m <- toServer cancelled] @?= [(Just (JString "$/cancelRequest"), field "id" asked)]
      let problem = JObject [("code", JInt (-32800)), ("message", JString "cancelled")]
      (reply, effects) <- server driver generation (JObject [("jsonrpc", JString "2.0"), ("id", fromMaybe JNull (field "id" asked)), ("error", problem)])
      reply @?= [JObject [("jsonrpc", JString "2.0"), ("id", JInt 6), ("error", problem)]]
      map changeOf (toServer effects) @?= [Just (3, haskell)]
  , testCase "a second request before the answer: the first gets curly's names, the other server one probe at a time" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      let haskell = haskellOf "/work/gen/A.hs" aText
          text = typed ["fn thrice(count: Int): Int = twice(co"]
      (_, handed) <- completeAt driver 6 2 text 7
      (_, _, _, first) <- probeOf haskell handed
      (out, effects) <- client driver (request 7 "textDocument/completion" (at aUri 7 37))
      -- the first is answered and given up
      [(field "id" m, labels m) | m <- out] @?= [(Just (JInt 6), ["count"])]
      (cancelled, again) <- case toServer effects of
        [c, back, change, asked] -> do
          changeOf back @?= Just (3, haskell)
          pure (c, [change, asked])
        other -> assertFailure (show (methodsOf other))
      (field "method" cancelled, path ["params", "id"] cancelled) @?= (Just (JString "$/cancelRequest"), field "id" first)
      (version, _, _, second) <- probeOf haskell again
      version @?= 4
      -- an answer to the first that was under way changes nothing
      (late, none) <- server driver generation (answer' first (JArray []))
      (late, toServer none) @?= ([], [])
      (reply, done) <- server driver generation (answer' second (JArray [JObject [("label", JString "const")]]))
      [(field "id" m, labels m) | m <- reply] @?= [(Just (JInt 7), ["count", "const"])]
      map changeOf (toServer done) @?= [Just (5, haskell)]
  , testCase "the document changes before the answer" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      let haskell = haskellOf "/work/gen/A.hs" aText
      (_, handed) <- completeAt driver 6 2 (typed ["fn thrice(count: Int): Int = twice(co"]) 7
      (_, _, _, first) <- probeOf haskell handed
      -- still not a text that translates: the translation is put back
      (out, effects) <- client driver (didChange aUri 3 (typed ["fn thrice(count: Int): Int = twice(cou"]))
      [(field "id" m, labels m) | m <- out, field "id" m /= Nothing] @?= [(Just (JInt 6), ["count"])]
      [(field "method" m, changeOf m) | m <- toServer effects]
        @?= [(Just (JString "$/cancelRequest"), Nothing), (Just (JString "textDocument/didChange"), Just (3, haskell))]
      (late, none) <- server driver generation (answer' first (JArray []))
      (late, toServer none) @?= ([], [])
      -- one that translates: the probe goes, then the new translation comes
      (_, again) <- completeAt driver 7 4 (typed ["fn thrice(count: Int): Int = twice(c"]) 7
      (version, _, _, _) <- probeOf haskell again
      version @?= 4
      let good = typed ["fn thrice(count: Int): Int = twice(count)"]
      (answered, fixed) <- client driver (didChange aUri 5 good)
      [field "id" m | m <- answered, field "id" m /= Nothing] @?= [Just (JInt 7)]
      [changeOf m | m <- toServer fixed, field "method" m == Just (JString "textDocument/didChange")]
        @?= [Just (5, haskell), Just (6, haskellOf "/work/gen/A.hs" good)]
  , testCase "what the other server says about a probe is not shown" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      let haskell = haskellOf "/work/gen/A.hs" aText
          real = diagnostic (inA (4, 3)) (inA (4, 8)) "Defined but not used"
          probed = JObject
            [ ("range", range (0, 13) (0, 31)), ("severity", JInt 1), ("source", JString "pragmas")
            , ("message", JString "Unsupported extension: CurlyLspCompletion") ]
      (before, _) <- server driver generation (publishFor aGen [real])
      map fifth <$> shown aUri before @?= Just ["typecheck"]
      (_, handed) <- completeAt driver 6 2 (typed ["fn thrice(n: Int): Int = twice(hel"]) 7
      (_, _, _, asked) <- probeOf haskell handed
      -- while the probe is there, and late, behind the answer
      (during, _) <- server driver generation (publishFor aGen [probed])
      published aUri during @?= []
      _ <- server driver generation (answer' asked (JArray []))
      (late, _) <- server driver generation (publishFor aGen [probed])
      published aUri late @?= []
      -- the same again for the translation: nothing new to show
      (same, _) <- server driver generation (publishFor aGen [real])
      published aUri same @?= []
      (gone, _) <- server driver generation (publishFor aGen [])
      fmap (map fifth) (shown aUri gone) @?= Just ["curly"]
  , testCase "a document that never translated has curly's names only" $ do
      let text = typed ["fn thrice(count: Int): Int = twice(co"]
      (driver, _, opened) <- ready (hlsOn []) modules text
      [u | m <- opened, Just u <- [path ["params", "textDocument", "uri"] m]] @?= [JString bGen]
      (out, effects) <- client driver (request 6 "textDocument/completion" (at aUri 7 37))
      toServer effects @?= []
      [(path ["result", "isIncomplete"] m, labels m) | m <- out] @?= [(Just (JBool True), ["count"])]
  , testCase "the versions of a document only go up, and the last text is the translation" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      let haskell = haskellOf "/work/gen/A.hs" aText
          keys = [T.take n "fn thrice(count: Int): Int = twice(count" | n <- [35 .. 40]]
      changes <- fmap concat $ forM (zip [2 ..] keys) $ \(version, line) -> do
        (_, handed) <- completeAt driver (version + 10) version (typed [line]) 7
        let asked = [m | m <- handed, field "method" m == Just (JString "textDocument/completion")]
        answered <- forM asked $ \m -> snd <$> server driver generation (answer' m (JArray []))
        pure (mapMaybe changeOf (handed ++ concatMap toServer answered))
      assertBool "probes were handed" (length changes >= 2 * length keys - 2)
      map fst changes @?= take (length changes) [2 ..]
      snd (last changes) @?= haskell
      assertBool "every second text is the translation" (and [t == haskell | (n, t) <- changes, odd n])
  ]
  where fifth (_, _, _, _, x) = x

serverRequests :: [TestTree]
serverRequests =
  [ testCase "its requests are answered here, under its identifiers, which may be the editor's too" $ do
      (driver, generation, _) <- ready (JObject
        [ ("curly", JObject [("hls", JObject [("enable", JBool True)])])
        , ("haskell", JObject [("formattingProvider", JString "none"), ("plugin", JObject [("hlint", JObject [("globalOn", JBool True)])])]) ]) modules aText
      -- the editor waits for its request 7
      (_, asked) <- client driver (request 7 "textDocument/hover" (at aUri 4 26))
      let proxyId = fromMaybe JNull (field "id" (head (toServer asked)))
      -- and the other server sends a request 7 of its own
      (out, effects) <- server driver generation (request 7 "workspace/configuration"
        (JObject [("items", JArray [JObject [("section", JString "haskell")], JObject [("section", JString "other")]])]))
      out @?= []
      toServer effects @?=
        [ answer 7 (JArray
            [ JObject [ ("plugin", JObject [("hlint", JObject [("globalOn", JBool True)]), ("stan", JObject [("globalOn", JBool False)])])
                      , ("formattingProvider", JString "none") ]
            , JNull ]) ]
      -- the answer to the hover still finds its way
      (reply, _) <- server driver generation (JObject [("jsonrpc", JString "2.0"), ("id", proxyId), ("result", JNull)])
      reply @?= [answer 7 JNull]
  , testCase "edits are refused, registrations accepted and ignored, the unknown is an error" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      (o1, e1) <- server driver generation (request 3 "workspace/applyEdit" (JObject [("edit", JObject [])]))
      (o1, map (path ["result", "applied"]) (toServer e1)) @?= ([], [Just (JBool False)])
      forM_ ["client/registerCapability", "client/unregisterCapability", "workspace/semanticTokens/refresh", "window/showMessageRequest"] $ \method -> do
        (o, e) <- server driver generation (request 4 method (JObject []))
        (method, o, toServer e) @?= (method, [], [answer 4 JNull])
      (o3, e3) <- server driver generation (request 5 "experimental/thing" JNull)
      (o3, map (path ["error", "code"]) (toServer e3)) @?= ([], [Just (JInt (-32601))])
  , testCase "progress reaches the editor under a token and a request of this server" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      (out, effects) <- server driver generation (request 2 "window/workDoneProgress/create" (JObject [("token", JInt 5)]))
      toServer effects @?= [answer 2 JNull]
      token <- case out of
        [m] -> do
          field "method" m @?= Just (JString "window/workDoneProgress/create")
          assertBool "an identifier that is not a number of the other server" (maybe False isJust (asText <$> field "id" m))
          pure (fromMaybe JNull (path ["params", "token"] m))
        other -> assertFailure (show other)
      assertBool "another token" (token /= JInt 5)
      let begin = JObject [("kind", JString "begin"), ("title", JString "Processing")]
      (shownProgress, _) <- server driver generation (notify "$/progress" (JObject [("token", JInt 5), ("value", begin)]))
      shownProgress @?= [notify "$/progress" (JObject [("token", token), ("value", begin)])]
      -- the editor's answer to the request goes nowhere
      (o, e) <- client driver (JObject [("jsonrpc", JString "2.0"), ("id", fromMaybe JNull (field "id" (head out))), ("result", JNull)])
      (o, e) @?= ([], [])
      -- cancelling goes back under the token of the other server
      (_, cancelled) <- client driver (notify "window/workDoneProgress/cancel" (JObject [("token", token)]))
      [path ["params", "token"] m | m <- toServer cancelled] @?= [Just (JInt 5)]
      -- progress nobody asked to create is not shown
      (stray, _) <- server driver generation (notify "$/progress" (JObject [("token", JString "x"), ("value", begin)]))
      stray @?= []
      -- when the process dies, what began is ended
      (ended, _) <- event driver (HlsExited generation (Right 1))
      withMethod "$/progress" ended @?= [notify "$/progress" (JObject [("token", token), ("value", JObject [("kind", JString "end")])])]
  , testCase "a client without progress gets none" $ do
      driver <- newDriver
      _ <- client driver (initializeWith (Just rootUri) (hlsOn []))
      _ <- client driver (didOpen aUri "curly" 1 aText)
      (_, started) <- event driver (Scanned (Scan modules))
      map (path ["params", "capabilities", "window", "workDoneProgress"]) (toServer started) @?= [Just (JBool False)]
      _ <- server driver 1 (answer 1 (JObject []))
      (out, effects) <- server driver 1 (request 2 "window/workDoneProgress/create" (JObject [("token", JInt 5)]))
      (out, toServer effects) @?= ([], [answer 2 JNull])
  , testCase "its messages are passed on with its name, generated paths replaced" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      (out, _) <- server driver generation (notify "window/logMessage" (JObject [("type", JInt 3), ("message", JString "loaded /work/gen/A.hs")]))
      messages "window/logMessage" out @?= [(3, "haskell-language-server: loaded /work/src/A.curly")]
  ]

failures :: [TestTree]
failures =
  [ testCase "a program that cannot be started: said once, nothing else changes" $ do
      driver <- newDriver
      _ <- client driver (initializeHls (hlsOn [("path", JString "no-such-hls")]))
      _ <- client driver (didOpen aUri "curly" 1 aText)
      (_, started) <- event driver (Scanned (Scan modules))
      let generation = head [startGeneration s | StartHls s <- started]
      (out, effects) <- event driver (HlsExited generation (Left "no-such-hls: does not exist"))
      case messages "window/showMessage" out of
        [(2, text)] -> assertBool (T.unpack text) ("no-such-hls could not be started" `T.isInfixOf` text)
        other -> assertFailure (show other)
      effects @?= []
      -- curly's own diagnostics as ever, and no new attempt
      (diag, later) <- client driver (didChange aUri 2 "module A\nexport { a }\nlet a: Int = f x\n")
      (fmap (map (\(l, c, _, _, source) -> (l, c, source))) (shown aUri diag), later) @?= (Just [(2, 15, "curly")], [])
      (saved', quiet) <- client driver (didSave aUri)
      (messages "window/showMessage" saved', quiet) @?= ([], [])
      (hover, _) <- client driver (request 2 "textDocument/hover" (at aUri 2 3))
      hover @?= [answer 2 JNull]
  , testCase "a process that ends is started again, later each time, and given up after the fourth" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      _ <- server driver generation (publishFor aGen [diagnostic (inA (4, 24)) (inA (4, 30)) "no"])
      (_, pending) <- client driver (request 3 "textDocument/hover" (at aUri 4 26))
      length (toServer pending) @?= 1
      let crash g = do
            (out, effects) <- event driver (HlsExited g (Right 1))
            assertBool "a scan first" ([() | ScanProject _ <- effects] == [()])
            (_, started) <- event driver (Scanned (Scan modules))
            pure (out, [s | StartHls s <- started])
      (out1, start1) <- crash generation
      -- the editor is not left waiting, the diagnostics are taken back, and the user is told
      [m | m <- out1, field "id" m == Just (JInt 3)] @?= [answer 3 JNull]
      shown aUri out1 @?= Just []
      map fst (messages "window/showMessage" out1) @?= [2]
      map startDelay start1 @?= [1000]
      let g1 = startGeneration (head start1)
      assertBool "a new generation" (g1 > generation)
      -- news of the old process is not listened to
      (old, oldEffects) <- server driver generation (publishFor aGen [diagnostic (inA (4, 24)) (inA (4, 30)) "no"])
      (old, oldEffects) @?= ([], [])
      (again, nothing) <- event driver (HlsExited generation (Right 1))
      (again, nothing) @?= ([], [])
      -- the new one gets the documents again
      (_, reopened) <- server driver g1 (answer 1 (JObject []))
      length (withMethod "textDocument/didOpen" (toServer reopened)) @?= 2
      (out2, start2) <- crash g1
      (messages "window/showMessage" out2, map fst (messages "window/logMessage" out2), map startDelay start2) @?= ([], [2], [4000])
      (_, start3) <- crash (startGeneration (head start2))
      map startDelay start3 @?= [16000]
      (out4, effects4) <- event driver (HlsExited (startGeneration (head start3)) (Right 1))
      case messages "window/showMessage" out4 of
        [(2, text)] -> assertBool (T.unpack text) ("not started any more" `T.isInfixOf` text)
        other -> assertFailure (show other)
      effects4 @?= []
      (_, never) <- client driver (didSave aUri)
      never @?= []
  , testCase "a process that was of use starts the count again" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      let crash g = do
            _ <- event driver (HlsExited g (Right 1))
            (_, started) <- event driver (Scanned (Scan modules))
            pure (head [s | StartHls s <- started])
      first <- crash generation
      _ <- server driver (startGeneration first) (answer 1 (JObject []))
      _ <- server driver (startGeneration first) (publishFor aGen [])
      second <- crash (startGeneration first)
      (startDelay first, startDelay second) @?= (1000, 1000)
  , testCase "an answer to initialize that is an error counts as a failure" $ do
      driver <- newDriver
      _ <- client driver (initializeHls (hlsOn []))
      _ <- client driver (didOpen aUri "curly" 1 aText)
      _ <- event driver (Scanned (Scan modules))
      (out, effects) <- server driver 1 (JObject [("jsonrpc", JString "2.0"), ("id", JInt 1), ("error", JObject [("code", JInt 1), ("message", JString "no")])])
      assertBool "stopped" (StopHls `elem` effects)
      length (messages "window/showMessage" out) @?= 1
  , testCase "output that is not the protocol ends the process" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      (out, effects) <- event driver (HlsOutput generation "Content-Length: x\r\n\r\n")
      assertBool "stopped" (StopHls `elem` effects)
      length (messages "window/showMessage" out) @?= 1
  , testCase "shutdown: the other server is told and its process ended" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      (out, effects) <- client driver (request 9 "shutdown" JNull)
      out @?= [answer 9 JNull]
      methodsOf (toServer effects) @?= ["shutdown", "exit"]
      assertBool "stopped" (StopHls `elem` effects)
      -- its end is expected
      (ended, none) <- event driver (HlsExited generation (Right 0))
      (ended, none) @?= ([], [])
  , testCase "exit without shutdown ends the process too" $ do
      (driver, _, _) <- ready (hlsOn []) modules aText
      (_, effects) <- client driver (notify "exit" JNull)
      assertBool "stopped" (StopHls `elem` effects)
  ]

settings :: [TestTree]
settings =
  [ testCase "the settings object" $ do
      updateHlsSettings (hlsOn [("path", JString "hls"), ("arguments", JArray [JString "a"]), ("outDir", JString "out"), ("sourceDirs", JArray [JString "x", JString "y"])]) defaultHlsSettings
        @?= HlsSettings True "hls" ["a"] "out" ["x", "y"] JNull
      updateHlsSettings (JObject [("hls", JObject [("enable", JString "yes"), ("path", JString " "), ("arguments", JArray [JInt 1]), ("sourceDirs", JArray [])])]) defaultHlsSettings
        @?= defaultHlsSettings
      updateHlsSettings (JObject [("haskell", JObject [("checkProject", JBool False)])]) defaultHlsSettings
        @?= defaultHlsSettings { hlsHaskell = JObject [("checkProject", JBool False)] }
      defaultHlsSettings @?= HlsSettings False "haskell-language-server-wrapper" [] "gen" ["src"] JNull
  , testCase "switched on while running: the project is looked at" $ do
      driver <- newDriver
      _ <- client driver (initializeHls (JObject []))
      _ <- client driver (didOpen aUri "curly" 1 aText)
      (_, effects) <- client driver (notify "workspace/didChangeConfiguration" (JObject [("settings", hlsOn [])]))
      effects @?= [ScanProject (ScanRequest "/work" defaultLayout)]
  , testCase "switched off: the process is ended and its diagnostics are taken back" $ do
      (driver, generation, _) <- ready (hlsOn []) modules aText
      _ <- server driver generation (publishFor aGen [diagnostic (inA (4, 24)) (inA (4, 30)) "no"])
      (out, effects) <- client driver (notify "workspace/didChangeConfiguration" (JObject [("settings", JObject [("curly", JObject [("hls", JObject [("enable", JBool False)])])])]))
      shown aUri out @?= Just []
      methodsOf (toServer effects) @?= ["shutdown", "exit"]
      assertBool "stopped" (StopHls `elem` effects)
      (hover, none) <- client driver (request 4 "textDocument/hover" (at aUri 4 26))
      (map (path ["error", "code"]) hover, none) @?= ([Just (JInt (-32601))], [])
  , testCase "another program: the old one is ended and the new one started" $ do
      (driver, _, _) <- ready (hlsOn []) modules aText
      (_, effects) <- client driver (notify "workspace/didChangeConfiguration" (JObject [("settings", hlsOn [("path", JString "other-hls")])]))
      assertBool "stopped" (StopHls `elem` effects)
      assertBool "a scan" (not (null [() | ScanProject _ <- effects]))
      (_, started) <- event driver (Scanned (Scan modules))
      map startProgram [s | StartHls s <- started] @?= ["other-hls"]
  , testCase "settings for the other server alone are passed on" $ do
      (driver, _, _) <- ready (hlsOn []) modules aText
      let haskell = JObject [("checkProject", JBool False)]
      (_, effects) <- client driver (notify "workspace/didChangeConfiguration" (JObject [("settings", JObject [("haskell", haskell)])]))
      [(field "method" m, path ["params", "settings", "haskell", "checkProject"] m) | m <- toServer effects]
        @?= [(Just (JString "workspace/didChangeConfiguration"), Just (JBool False))]
      assertBool "it keeps running" (StopHls `notElem` effects)
  ]
