-- | The diagnostics of the build: the server driven as a pure function,
-- with the builds it asks for answered by the test.
module BuildTests (tests) where

import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck hiding (output)

import Curly.Lsp.Build
import Curly.Lsp.Json
import Curly.Lsp.Position
import Curly.Lsp.Server
import Curly.Lsp.Uri
import TestUtil

tests :: TestTree
tests = testGroup "build"
  [ testGroup "when a build is asked for" asking
  , testGroup "settings" settings
  , testGroup "what is published" publishing
  , testGroup "positions" positions
  , testGroup "edits after the build" edits
  , testGroup "the end of a build" endings
  , testGroup "URIs" uris
  ]

-- ---------------------------------------------------------------------------

root, a, b :: Text
root = "file:///work"
a = "file:///work/src/A.curly"
b = "file:///work/src/B.curly"

enabled :: Value
enabled = JObject [("curly", JObject [("build", JObject [("enable", JBool True)])])]

input :: [Value] -> [Event]
input = map (Received . framed)

-- | A server with builds switched on.
session :: [Event] -> [([Value], [Effect])]
session events = drive defaultConfig (input [initializeWith (Just root) enabled] ++ events)

-- | A build that ended with exit code 1, its output and the files it names.
result :: Int -> Text -> [(FilePath, Text)] -> Event
result generation output files =
  Finished (BuildResult generation "/work" (Right 1) output [] (M.fromList files))

-- | A diagnostic as GHC prints it, with an excerpt whose caret line has the
-- given number of carets.
ghc :: Text -> Int -> Int -> Text -> Text -> Int -> Text
ghc file line col heading message carets = T.unlines
  [ file <> ":" <> tshow line <> ":" <> tshow col <> ": " <> heading
  , "    " <> message
  , pad <> " |"
  , tshow line <> " | (source)"
  , pad <> " | " <> T.replicate (col - 1) " " <> T.replicate carets "^"
  ]
  where pad = T.replicate (T.length (tshow line)) " "

tshow :: Int -> Text
tshow = T.pack . show

clean, warned, plus :: Text
clean = "module A\nexport { f }\nfn f(x: Int): Int = x + 1\n"
-- a lint warning of curly on line 3, a type error for GHC on line 4
warned = "module A\nexport { s, f }\nlet s = g(() => 9)\nfn f(x: Int): Int = x + \"1\"\n"
plus = "• Couldn't match type ‘[Char]’ with ‘Int’\n      Expected: Int\n        Actual: String"

codes :: Value -> [Text]
codes = map (\(_, _, _, _, _, c) -> c) . summaries

items :: Value -> [Value]
items = fromMaybe [] . (\p -> field "diagnostics" p >>= asArray)

-- ---------------------------------------------------------------------------

asking :: [TestTree]
asking =
  [ testCase "never, unless it is switched on" $ do
      let steps = drive defaultConfig (input [initializeWith (Just root) JNull, didOpen a "curly" 1 clean, didSave a, didChange a 2 warned, didSave a])
      concatMap snd steps @?= []
      messages "window/logMessage" (sent steps) @?= []
  , testCase "when the first curly source is opened, and when a document is saved" $ do
      let steps = session (input [didOpen a "curly" 1 clean, didOpen b "curly" 1 clean, didChange a 2 warned, didSave a, didSave b])
      map snd steps @?=
        [ [], [StartBuild (BuildRequest 1 "curly build && cabal build" "/work")], [], []
        , [StartBuild (BuildRequest 2 "curly build && cabal build" "/work")]
        , [StartBuild (BuildRequest 3 "curly build && cabal build" "/work")] ]
      messages "window/logMessage" (sent steps) @?= replicate 3 (3, "curly-lsp: running `curly build && cabal build` in /work")
  , testCase "a Haskell file: saving it asks for a build, opening it does not" $ do
      let hs = "file:///work/src/Plain.hs"
          steps = session (input [didOpen hs "haskell" 1 "module Plain where\n", didSave hs, didOpen a "curly" 1 clean])
      map reqGeneration (builds steps) @?= [1]
      map (length . snd) steps @?= [0, 0, 1, 0]
  , testCase "several saves in one read are one build" $ do
      let steps = session ([Received (framed (didOpen a "curly" 1 clean) <> framed (didSave a) <> framed (didOpen b "curly" 1 clean) <> framed (didSave b))])
      map reqGeneration (builds steps) @?= [1]
  , testCase "a save without a document the server knows still counts" $
      map reqGeneration (builds (session (input [didSave "file:///work/pkg.cabal"]))) @?= [1]
  , testCase "shutdown and exit cancel a build that is running, and only then" $ do
      let shutdown = request 9 "shutdown" JNull
          running = session (input [didOpen a "curly" 1 clean, shutdown, didSave a, notify "exit" JNull])
          idle = session (input [didOpen a "curly" 1 clean] ++ [result 1 "" []] ++ input [shutdown])
      concatMap snd (drop 2 running) @?= [CancelBuild]
      concatMap snd (drop 2 idle) @?= []
      concatMap snd (drop 2 (session (input [didOpen a "curly" 1 clean, notify "exit" JNull]))) @?= [CancelBuild]
  ]

settings :: [TestTree]
settings =
  [ testCase "initializationOptions: the command and the directory" $ do
      let options = JObject [("build", JObject [("enable", JBool True), ("command", JString "make gen all"), ("directory", JString "pkg/../app")])]
          steps = drive defaultConfig (input [initializeWith (Just root) options, didOpen a "curly" 1 clean])
      builds steps @?= [BuildRequest 1 "make gen all" "/work/app"]
  , testCase "a command without `enable` runs nothing" $ do
      let options = JObject [("curly", JObject [("build", JObject [("command", JString "make")])])]
      builds (drive defaultConfig (input [initializeWith (Just root) options, didOpen a "curly" 1 clean, didSave a])) @?= []
  , testCase "workspace/didChangeConfiguration switches it on: a build if a curly source is open" $ do
      let configure v = notify "workspace/didChangeConfiguration" (JObject [("settings", v)])
          start = [initializeWith (Just root) JNull, didOpen a "curly" 1 clean]
          steps more = drive defaultConfig (input (start ++ more))
      builds (steps [configure enabled]) @?= [BuildRequest 1 "curly build && cabal build" "/work"]
      builds (steps [configure enabled, configure enabled]) @?= [BuildRequest 1 "curly build && cabal build" "/work"]
      builds (steps [configure (JObject [("build", JObject [("enable", JBool True), ("command", JString "x")])])]) @?= [BuildRequest 1 "x" "/work"]
      builds (steps [configure JNull, notify "workspace/didChangeConfiguration" (JObject [])]) @?= []
      builds (drive defaultConfig (input [initializeWith (Just root) JNull, configure enabled])) @?= []
  , testCase "switching it off cancels the build and takes its diagnostics back" $ do
      let configure on = notify "workspace/didChangeConfiguration" (JObject [("settings", JObject [("curly", JObject [("build", JObject [("enable", JBool on)])])])])
          steps = session (input [didOpen a "curly" 1 warned]
                           ++ [result 1 (ghc "src/A.curly" 4 25 "error: [GHC-83865]" plus 3 <> ghc "src/B.curly" 1 1 "error:" "m" 1) [("/work/src/A.curly", warned), ("/work/src/B.curly", clean)]]
                           ++ input [didSave a, configure False, didSave a, configure True])
      map (map codes . published a . fst) steps @?=
        [[], [["lint/nullary-lambda"]], [["lint/nullary-lambda", "GHC-83865"]], [], [["lint/nullary-lambda"]], [], []]
      map (map codes . published b . fst) steps @?= [[], [], [[""]], [], [[]], [], []]
      map snd (drop 3 steps) @?= [[StartBuild (BuildRequest 2 "curly build && cabal build" "/work")], [CancelBuild], [], [StartBuild (BuildRequest 4 "curly build && cabal build" "/work")]]
  , testCase "the command line of the server can switch it on" $ do
      let cfg = defaultConfig { cfgSettings = defaultSettings { setBuild = True, setCommand = "make" } }
      builds (drive cfg (input [initializeWith (Just root) JNull, didOpen a "curly" 1 clean])) @?= [BuildRequest 1 "make" "/work"]
      -- and the client can switch it off again
      builds (drive cfg (input [initializeWith (Just root) (JObject [("build", JObject [("enable", JBool False)])]), didOpen a "curly" 1 clean])) @?= []
  , testCase "without a workspace folder nothing runs, and the log says why" $ do
      let steps = drive defaultConfig (input [initializeWith Nothing enabled, didOpen a "curly" 1 clean])
      builds steps @?= []
      map fst (messages "window/logMessage" (sent steps)) @?= [2]
  , testCase "the workspace folder: workspaceFolders, rootUri, rootPath" $ do
      let initialize' fields = request 1 "initialize" (JObject (("capabilities", JObject []) : ("initializationOptions", enabled) : fields))
          dir fields = map reqDirectory (builds (drive defaultConfig (input [initialize' fields, didOpen a "curly" 1 clean])))
      dir [("workspaceFolders", JArray [JObject [("uri", JString "file:///one%20dir"), ("name", JString "one")], JObject [("uri", JString "file:///two")]]), ("rootUri", JString "file:///three")] @?= ["/one dir"]
      dir [("rootUri", JString "file:///three/./x/.."), ("rootPath", JString "/four")] @?= ["/three"]
      dir [("rootUri", JNull), ("rootPath", JString "/four")] @?= ["/four"]
      dir [("rootUri", JString "untitled:x"), ("rootPath", JString "relative")] @?= []
  , testCase "updateSettings" $ do
      let build fields = JObject [("build", JObject fields)]
      updateSettings (build [("enable", JBool True)]) defaultSettings @?= defaultSettings { setBuild = True }
      updateSettings (build [("enable", JString "yes"), ("command", JString "  "), ("directory", JInt 3)]) defaultSettings @?= defaultSettings
      updateSettings (build [("directory", JString "")]) defaultSettings { setDirectory = Just "x" } @?= defaultSettings
      updateSettings (JObject [("curly", JNull), ("build", JObject [("enable", JBool True)])]) defaultSettings @?= defaultSettings
      updateSettings (JArray []) defaultSettings @?= defaultSettings
      updateSettings (build [("rawMessages", JBool True)]) defaultSettings @?= defaultSettings { setRawMessages = True }
      updateSettings (build [("rawMessages", JString "yes")]) defaultSettings @?= defaultSettings
      defaultSettings @?= Settings False "curly build && cabal build" Nothing False
  ]

-- ---------------------------------------------------------------------------

publishing :: [TestTree]
publishing =
  [ testCase "curly's own diagnostics and GHC's, for the open document" $ do
      let steps = session (input [didOpen a "curly" 1 warned] ++ [result 1 (ghc "src/A.curly" 4 25 "error: [GHC-83865]" plus 3) [("/work/src/A.curly", warned)]])
          out = published a (sent steps)
      map summaries out @?=
        [ [(2, 10, 2, 12, 2, "lint/nullary-lambda")]
        , [(2, 10, 2, 12, 2, "lint/nullary-lambda"), (3, 24, 3, 27, 1, "GHC-83865")] ]
      map (field "version") out @?= [Just (JInt 1), Just (JInt 1)]
      let fromGhc = items (last out) !! 1
      field "source" fromGhc @?= Just (JString "ghc")
      path ["codeDescription", "href"] fromGhc @?= Just (JString "https://errors.haskell.org/messages/GHC-83865/")
      -- GHC's message, which has no type to rewrite, then the hint
      (field "message" fromGhc >>= asText) @?= Just
        ("• Couldn't match type ‘[Char]’ with ‘Int’\n  Expected: Int\n    Actual: String\n\n\
         \curly: `+` adds numbers only. Strings and lists are joined with `++`, or with `<>`; a number becomes a string with `show(n)`.")
  , testCase "the types in GHC's message are in curly notation, unless the setting asks for the message as it is" $ do
      let mismatch = "• Couldn't match expected type ‘Map k [v]’ with actual type ‘Maybe (a -> b)’"
          events = input [didOpen a "curly" 1 warned] ++ [result 1 (ghc "src/A.curly" 4 25 "error: [GHC-83865]" mismatch 3) [("/work/src/A.curly", warned)]]
          -- the first line: a hint follows
          message steps = T.takeWhile (/= '\n') <$> (field "message" (items (last (published a (sent steps))) !! 1) >>= asText)
          raw = JObject [("curly", JObject [("build", JObject [("enable", JBool True), ("rawMessages", JBool True)])])]
      message (session events) @?= Just "• Couldn't match expected type ‘Map<k, [v]>’ with actual type ‘Maybe<a -> b>’"
      message (drive defaultConfig (input [initializeWith (Just root) raw] ++ events)) @?= Just mismatch
      -- the command line of the server says the same
      let cfg = defaultConfig { cfgSettings = defaultSettings { setBuild = True, setRawMessages = True } }
      message (drive cfg (input [initializeWith (Just root) JNull] ++ events)) @?= Just mismatch
  , testCase "files that are not open; only curly sources" $ do
      let pgmf = "{-# OPTIONS_GHC -F -pgmF curly #-}\nmodule D\nexport { d }\nlet d = 1\n"
          output = T.concat
            [ ghc "src/B.curly" 3 1 "warning: [-Wunused-imports]" "The import of ‘Data.List’ is redundant" 16
            , ghc "src/C.hs" 1 1 "error: [GHC-88464]" "Variable not in scope: x" 1
            , ghc "app/D.hs" 4 5 "error: [GHC-88464]" "Variable not in scope: y" 1
            , ghc "src/Gone.curly" 1 1 "error:" "m" 1 ]
          files = [("/work/src/B.curly", "module B\nexport { f }\nimport Data.List\n"), ("/work/src/C.hs", "module C where\nx = y\n"), ("/work/app/D.hs", pgmf)]
          steps = session (input [didOpen a "curly" 1 clean] ++ [result 1 output files])
          out = sent steps
      map summaries (published b out) @?= [[(2, 0, 2, 16, 2, "-Wunused-imports")]]
      map (field "version") (published b out) @?= [Nothing]
      map (map (field "tags") . items) (published b out) @?= [[Just (JArray [JInt 1])]]
      map summaries (published "file:///work/app/D.hs" out) @?= [[(3, 4, 3, 5, 1, "GHC-88464")]]
      published "file:///work/src/C.hs" out @?= []
      published "file:///work/src/Gone.curly" out @?= []
      -- the open document had nothing and is not published again
      length (published a out) @?= 1
      messages "window/logMessage" (drop 1 (sent (drop 2 steps))) @?= []
      messages "window/logMessage" (sent (drop 2 steps)) @?=
        [(3, "curly-lsp: the build ended with exit code 1: 1 error(s) and 1 warning(s) in curly sources")]
  , testCase "the next build replaces everything the last one said" $ do
      let first = ghc "src/A.curly" 4 25 "error: [GHC-83865]" plus 3 <> ghc "src/B.curly" 3 1 "warning: [-Wunused-imports]" "m" 6
          second = ghc "src/A.curly" 3 5 "warning: [GHC-40910] [-Wunused-top-binds]" "Defined but not used: ‘s’" 1
          files = [("/work/src/A.curly", warned), ("/work/src/B.curly", clean)]
          steps = session (input [didOpen a "curly" 1 warned] ++ [result 1 first files] ++ input [didSave a] ++ [result 2 second files] ++ input [didSave a] ++ [result 3 "" []])
      map codes (published a (sent steps)) @?=
        [ ["lint/nullary-lambda"], ["lint/nullary-lambda", "GHC-83865"], ["lint/nullary-lambda", "GHC-40910"], ["lint/nullary-lambda"] ]
      -- once taken back, a file is not published again
      map codes (published b (sent steps)) @?= [["-Wunused-imports"], []]
  , testCase "a result that was overtaken is ignored" $ do
      let build n = result n (ghc "src/A.curly" 4 25 "error: [GHC-83865]" plus 3) [("/work/src/A.curly", warned)]
          -- two builds were asked for; the first one ends late, then the second, then the first once more
          steps = session (input [didOpen a "curly" 1 warned, didSave a] ++ [build 1, build 2, build 1])
      map reqGeneration (builds steps) @?= [1, 2]
      map (map codes . published a . fst) (drop 3 steps) @?= [[], [["lint/nullary-lambda", "GHC-83865"]], []]
      map (length . fst) (drop 3 steps) @?= [0, 2, 0]
  , testCase "curly's own diagnostics in the output: not twice for an open document, shown for another file" $ do
      let output = ghc "src/A.curly" 3 11 "warning: [lint/nullary-lambda]" "a lambda without parameters" 2
                <> ghc "src/B.curly" 3 11 "error: [syntax/juxtaposition]" "juxtaposition is not function application" 1
          steps = session (input [didOpen a "curly" 1 warned] ++ [result 1 output [("/work/src/A.curly", warned), ("/work/src/B.curly", "module B\nexport { v }\nlet v = f x\n")]])
      map codes (published a (sent steps)) @?= [["lint/nullary-lambda"], ["lint/nullary-lambda"]]
      map summaries (published b (sent steps)) @?= [[(2, 10, 2, 11, 1, "syntax/juxtaposition")]]
      map (map (field "source") . items) (published b (sent steps)) @?= [[Just (JString "curly")]]
  , testCase "closing a document leaves what the build said; opening it again merges" $ do
      let steps = session (input [didOpen a "curly" 1 warned] ++ [result 1 (ghc "src/A.curly" 4 25 "error: [GHC-83865]" plus 3) [("/work/src/A.curly", warned)]]
                           ++ input [didClose a, didOpen a "curly" 7 warned])
          out = published a (sent steps)
      map codes out @?= [["lint/nullary-lambda"], ["lint/nullary-lambda", "GHC-83865"], ["GHC-83865"], ["lint/nullary-lambda", "GHC-83865"]]
      map (field "version") out @?= [Just (JInt 1), Just (JInt 1), Nothing, Just (JInt 7)]
  , testCase "a file opened under another spelling of its URI" $ do
      let spelled = "file:///work/src/%42.curly"   -- B.curly
          steps = session (input [didOpen a "curly" 1 clean] ++ [result 1 (ghc "src/B.curly" 3 21 "error:" "m" 1) [("/work/src/B.curly", clean)]]
                           ++ input [didOpen spelled "curly" 1 clean])
      map codes (published b (sent steps)) @?= [[""], []]
      map summaries (published spelled (sent steps)) @?= [[(2, 20, 2, 21, 1, "")]]
  , testCase "paths: relative to the package the build tool named, or absolute" $ do
      let output = "Building library for pkg-b-0.1.0.0...\n" <> ghc "src/M.curly" 1 8 "error:" "m" 1 <> ghc "/abs/N.curly" 1 8 "error:" "m" 1
          files = M.fromList [("/work/pkg-b/src/M.curly", clean), ("/work/pkg-a/src/M.curly", clean), ("/abs/N.curly", clean)]
          build = BuildResult 1 "/work" (Right 1) output [("pkg-a", "/work/pkg-a"), ("pkg-b", "/work/pkg-b")] files
          out = sent (session (input [didOpen a "curly" 1 clean] ++ [Finished build]))
      map (length . summaries) (published "file:///work/pkg-b/src/M.curly" out) @?= [1]
      published "file:///work/pkg-a/src/M.curly" out @?= []
      map (length . summaries) (published "file:///abs/N.curly" out) @?= [1]
      outputFiles "/work" [("pkg-a", "/work/pkg-a"), ("pkg-b", "/work/pkg-b")] output @?=
        ["/work/pkg-b/src/M.curly", "/work/src/M.curly", "/work/pkg-a/src/M.curly", "/abs/N.curly"]
  , testCase "a warning flag without a code, a deprecation, a diagnostic without code" $ do
      let output = ghc "src/B.curly" 3 1 "warning: [GHC-68441] [-Wdeprecations]" "In the use of ‘f’: Deprecated" 1 <> ghc "src/B.curly" 3 2 "error:" "m" 1
          out = published b (sent (session (input [didOpen a "curly" 1 clean] ++ [result 1 output [("/work/src/B.curly", clean)]])))
      map codes out @?= [["GHC-68441", ""]]
      map (map (field "tags") . items) out @?= [[Just (JArray [JInt 2]), Nothing]]
      map (map (field "code") . items) out @?= [[Just (JString "GHC-68441"), Nothing]]
  ]

-- ---------------------------------------------------------------------------

-- Line 4 has a tab, then two characters outside the Basic Multilingual Plane.
tabbed :: Text
tabbed = "module Tabs\nexport { f }\nfn f(x: Int): Int {\n\tlet s = \"😀😀\"; x + s\n}\n"

positions :: [TestTree]
positions =
  [ testCase "a column after a tab and after non-BMP characters: UTF-16 and code points" $ do
      -- GHC: the tab ends at column 9, each of the two characters is one column
      ranges [] (ghc "src/T.curly" 4 27 "error:" "m" 1) @?= [(3, 21, 3, 22)]
      ranges ["utf-32"] (ghc "src/T.curly" 4 27 "error:" "m" 1) @?= [(3, 19, 3, 20)]
  , testCase "the end: from the caret line, from -ferror-spans (inclusive), from JSON (exclusive)" $ do
      -- the string literal, columns 17 to 20
      ranges [] (ghc "src/T.curly" 4 17 "error:" "m" 4) @?= [(3, 9, 3, 15)]
      ranges [] "src/T.curly:4:17-20: error:\n    m\n" @?= [(3, 9, 3, 15)]
      ranges [] "{\"span\":{\"file\":\"src/T.curly\",\"start\":{\"line\":4,\"column\":17},\"end\":{\"line\":4,\"column\":21}},\"severity\":\"Error\",\"message\":[\"m\"]}\n" @?= [(3, 9, 3, 15)]
      ranges ["utf-32"] "src/T.curly:4:17-20: error:\n    m\n" @?= [(3, 9, 3, 13)]
  , testCase "several lines" $ do
      ranges [] "src/T.curly:(3,1)-(5,1): error:\n    m\n" @?= [(2, 0, 4, 1)]
      -- without -ferror-spans only the first line is known
      ranges [] "src/T.curly:4:23: error:\n    m\n  |\n4 | (source)\n  |                       ^^^...\n" @?= [(3, 17, 3, 22)]
  , testCase "no end at all: the curly token at the position" $ do
      ranges [] "src/T.curly:4:9: error:\n    m\n" @?= [(3, 1, 3, 4)]       -- let
      ranges [] "src/T.curly:4:17: error:\n    m\n" @?= [(3, 9, 3, 15)]    -- the string literal
      ranges [] "src/T.curly:4:10: error:\n    m\n" @?= [(3, 2, 3, 3)]     -- inside a token: one character
  , testCase "a column inside the tab, past the end of the line, past the end of the file" $ do
      ranges [] (ghc "src/T.curly" 4 3 "error:" "m" 1) @?= [(3, 0, 3, 1)]
      ranges [] (ghc "src/T.curly" 4 90 "error:" "m" 3) @?= [(3, 22, 3, 22)]
      ranges [] (ghc "src/T.curly" 40 5 "error:" "m" 3) @?= [(39, 0, 39, 0)]
  , testProperty "columnToCharacter agrees with counting the columns of a line" $
      forAll (listOf (elements "a\t😀é ")) $ \line ->
        let text = T.pack line
            columns = scanl (\col c -> if c == '\t' then ((col - 1) `div` 8 + 1) * 8 + 1 else col + 1) (1 :: Int) line
        in [columnToCharacter Utf32 text col | col <- init columns] === take (length line) [0 ..]
  ]
  where
    ranges encodings output =
      let t = "file:///work/src/T.curly"
          initialize' = request 1 "initialize" (JObject
            [ ("rootUri", JString root), ("initializationOptions", enabled)
            , ("capabilities", JObject [("general", JObject [("positionEncodings", JArray (map JString encodings))])]) ])
          steps = drive defaultConfig (input [initialize', didOpen t "curly" 1 tabbed] ++ [result 1 output [("/work/src/T.curly", tabbed)]])
      in [ (l1, c1, l2, c2)
         | (l1, c1, l2, c2, _, code) <- concatMap summaries (drop 1 (published t (sent steps))), code /= "lex/tab" ]

-- ---------------------------------------------------------------------------

three :: Text
three = "module A\nexport { f, g, h }\nfn f(x: Int): Int = x + \"1\"\n\nfn g(x: Int): Int = x + \"2\"\n\nfn h(x: Int): Int = x + \"3\"\n"

edits :: [TestTree]
edits =
  [ testCase "diagnostics above the edit stay, below it move, on it go" $ do
      let output = T.concat [ghc "src/A.curly" l 25 "error: [GHC-83865]" plus 3 | l <- [3, 5, 7]]
          edited = "module A\nexport { f, g, h }\nfn f(x: Int): Int = x + \"1\"\n\n// fixed\nfn g(x: Int): Int = x + 2\n\nfn h(x: Int): Int = x + \"3\"\n"
          steps = session (input [didOpen a "curly" 1 three] ++ [result 1 output [("/work/src/A.curly", three)]]
                           ++ input [didChange a 2 edited, didChange a 3 three, didChange a 4 (T.replace "\"1\"" "1" three)])
      map summaries (published a (sent steps)) @?=
        [ []
        , [(2, 24, 2, 27, 1, "GHC-83865"), (4, 24, 4, 27, 1, "GHC-83865"), (6, 24, 6, 27, 1, "GHC-83865")]
        , [(2, 24, 2, 27, 1, "GHC-83865"), (7, 24, 7, 27, 1, "GHC-83865")]
          -- undone: the text is the one the build saw again
        , [(2, 24, 2, 27, 1, "GHC-83865"), (4, 24, 4, 27, 1, "GHC-83865"), (6, 24, 6, 27, 1, "GHC-83865")]
        , [(4, 24, 4, 27, 1, "GHC-83865"), (6, 24, 6, 27, 1, "GHC-83865")] ]
  , testCase "the build saw the file on disk, not the unsaved text of the editor" $ do
      -- the document has a line more at the top than the file had when it was built
      let unsaved = "// note\n" <> three
          steps = session (input [didOpen a "curly" 1 unsaved] ++ [result 1 (ghc "src/A.curly" 7 25 "error: [GHC-83865]" plus 3) [("/work/src/A.curly", three)]])
      map summaries (drop 1 (published a (sent steps))) @?= [[(7, 24, 7, 27, 1, "GHC-83865")]]
  , testCase "remap" $ do
      let item l = Item (l, 1) (l, 4) False []
          at = map (fst . itemStart)
          old = "a\nb\nc\nd\ne\n"
      at (remap old old (map item [0 .. 4])) @?= [0 .. 4]
      at (remap old "a\nb\nX\nd\ne\n" (map item [0 .. 4])) @?= [0, 1, 3, 4]
      at (remap old "a\nb\nd\ne\n" (map item [0 .. 4])) @?= [0, 1, 2, 3]
      at (remap old "new\na\nb\nc\nd\ne\n" (map item [0 .. 4])) @?= [1 .. 5]
      at (remap old "a\nb\nc\nd\ne\nnew\n" (map item [0 .. 4])) @?= [0 .. 4]
      at (remap old "" (map item [0 .. 4])) @?= []
      -- a repeated line is not counted twice: the new one is taken to be the last
      at (remap "a\na\n" "a\na\na\n" (map item [0, 1])) @?= [0, 1]
      -- a diagnostic over several lines needs all of them unchanged
      map itemStart (remap old "a\nb\nc\nd\nX\n" [Item (1, 0) (3, 2) False [], Item (3, 0) (4, 1) False []]) @?= [(1, 0)]
      -- line terminators do not matter
      at (remap old "a\r\nb\r\nc\r\nd\r\ne\r\n" (map item [0 .. 4])) @?= [0 .. 4]
  ]

-- ---------------------------------------------------------------------------

endings :: [TestTree]
endings =
  [ testCase "a failed build without any diagnostic is shown, with the end of its output" $ do
      let steps = session (input [didOpen a "curly" 1 clean] ++ [result 1 "Resolving dependencies...\n\nError: [Cabal-7107]\nCould not resolve dependencies\n" []])
      messages "window/showMessage" (sent steps) @?=
        [(2, "curly-lsp: the build failed (exit code 1) and its output has no diagnostic with a position. It ends:\nResolving dependencies...\nError: [Cabal-7107]\nCould not resolve dependencies")]
  , testCase "a failed build with diagnostics, also in other files, and a successful one are not" $ do
      let failed = result 1 (ghc "src/C.hs" 1 1 "error:" "m" 1) [("/work/src/C.hs", "x = y\n")]
          succeeded = Finished (BuildResult 1 "/work" (Right 0) "Up to date\n" [] M.empty)
      messages "window/showMessage" (sent (session (input [didOpen a "curly" 1 clean] ++ [failed]))) @?= []
      messages "window/showMessage" (sent (session (input [didOpen a "curly" 1 clean] ++ [succeeded]))) @?= []
  , testCase "a command that could not be run" $ do
      let steps = session (input [didOpen a "curly" 1 clean] ++ [Finished (BuildResult 1 "/work" (Left "no such directory") "" [] M.empty)])
      messages "window/showMessage" (sent steps) @?= [(1, "curly-lsp: the build command could not be run: no such directory")]
  , testCase "a result nobody asked for" $
      map (length . fst) (drive defaultConfig (input [initializeWith (Just root) JNull] ++ [result 0 (ghc "src/A.curly" 1 1 "error:" "m" 1) [("/work/src/A.curly", clean)]])) @?= [1, 0]
  ]

-- ---------------------------------------------------------------------------

uris :: [TestTree]
uris =
  [ testCase "uriToPath" $ do
      uriToPath "file:///work/src/A.curly" @?= Just "/work/src/A.curly"
      uriToPath "file:///my%20dir/%C3%A9t%c3%a9.curly" @?= Just "/my dir/été.curly"
      uriToPath "file://localhost/work/A.curly" @?= Just "/work/A.curly"
      uriToPath "file:///work/A.curly?x#y" @?= Just "/work/A.curly"
      uriToPath "untitled:Untitled-1" @?= Nothing
      uriToPath "file:///bad%FF" @?= Nothing
  , testCase "pathToUri" $ do
      pathToUri "/work/src/A.curly" @?= "file:///work/src/A.curly"
      pathToUri "/my dir/été#1.curly" @?= "file:///my%20dir/%C3%A9t%C3%A9%231.curly"
  , testProperty "uriToPath . pathToUri" $
      forAll (listOf (elements "ab/ .%#?é😀-_~:+")) $ \name ->
        let file = '/' : name in uriToPath (pathToUri file) === Just file
  , testCase "the bytes of a URI do not have to be ASCII" $
      uriToPath (T.pack "file:///é.curly") @?= Just "/é.curly"
  ]
