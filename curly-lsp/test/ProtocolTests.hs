-- | The server driven as a pure function: bytes in, bytes out.
module ProtocolTests (tests) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Curly.Diagnostic
import Curly.Lint
import Curly.Lsp.Framing
import Curly.Lsp.Json
import Curly.Lsp.Server
import Curly.Parser
import TestUtil

tests :: TestTree
tests = testGroup "protocol"
  [ testGroup "framing" framing
  , testGroup "lifecycle" lifecycle
  , testGroup "diagnostics" diagnostics
  , testGroup "which documents" whichDocuments
  , testGroup "positions" positionTests
  , testGroup "input in pieces" pieces
  ]

-- ---------------------------------------------------------------------------

framing :: [TestTree]
framing =
  [ testCase "one message" $
      bodies ["Content-Length: 2\r\n\r\n{}"] @?= (["{}"], Nothing)
  , testCase "other header fields, any case, any spacing" $
      bodies ["content-type: application/vscode-jsonrpc; charset=utf-8\r\nCONTENT-LENGTH:3 \r\n\r\n[1]"] @?= (["[1]"], Nothing)
  , testCase "the length counts bytes" $
      bodies ["Content-Length: 6\r\n\r\n\"\xF0\x9F\x98\x80\"Content-Length: 1\r\n\r\n1"] @?= (["\"\xF0\x9F\x98\x80\"", "1"], Nothing)
  , testCase "an empty body" $
      bodies ["Content-Length: 0\r\n\r\nContent-Length: 1\r\n\r\n7"] @?= (["", "7"], Nothing)
  , testCase "a message split anywhere, and what is pending" $ do
      bodies ["Content-Le", "ngth: 4\r", "\n\r", "\nnu", "ll", "Content-Length: 1\r\n\r\n", "1"] @?= (["null", "1"], Nothing)
      let (done, rest) = feed "Content-Length: 4\r\n\r\nnu" newDecoder
      done @?= []
      either (const (-1)) pendingBytes rest @?= 23
  , testCase "no Content-Length" $
      bodies ["Content-Type: x\r\n\r\n{}"] @?= ([], Just "header section without Content-Length")
  , testCase "a Content-Length that is not a number" $
      bodies ["Content-Length: 1\r\n\r\n1Content-Length: -1\r\n\r\n{}"] @?= (["1"], Just "malformed Content-Length")
  , testCase "input that is not the protocol at all" $ do
      let (done, problem) = bodies [BC.replicate (maxHeaderSize + 1) 'x']
      done @?= []
      assertBool "an error" (problem /= Nothing)
  , testCase "frame" $ unframe (framed (JArray [JString "é"])) @?= [JArray [JString "é"]]
  ]
  where
    bodies = go newDecoder
    go _ [] = ([], Nothing)
    go d (p : ps) = case feed p d of
      (done, Left e) -> (done, Just e)
      (done, Right d') -> let (more, e) = go d' ps in (done ++ more, e)

-- ---------------------------------------------------------------------------

shutdown, exit :: Value
shutdown = request 99 "shutdown" JNull
exit = notify "exit" JNull

errorCode :: Value -> Maybe Integer
errorCode m = path ["error", "code"] m >>= asInteger

lifecycle :: [TestTree]
lifecycle =
  [ testCase "initialize: full text synchronisation, UTF-16 by default, what the syntax tree gives" $
      run [initialize []] @?=
        [ JObject
            [ ("jsonrpc", JString "2.0"), ("id", JInt 1)
            , ("result", JObject
                [ ("capabilities", JObject
                    [ ("positionEncoding", JString "utf-16")
                    , ("textDocumentSync", JObject
                        [("openClose", JBool True), ("change", JInt 1), ("save", JObject [("includeText", JBool False)])])
                    , ("documentSymbolProvider", JBool True)
                    , ("foldingRangeProvider", JBool True)
                    , ("selectionRangeProvider", JBool True)
                    , ("documentFormattingProvider", JBool True)
                    ])
                , ("serverInfo", JObject [("name", JString "curly-lsp"), ("version", JString "0")])
                ])
            ] ]
  , testCase "initialize: utf-32 if the client offers it" $ do
      let encoding offered = map (path ["result", "capabilities", "positionEncoding"]) (run [initialize offered])
      encoding ["utf-16", "utf-32"] @?= [Just (JString "utf-32")]
      encoding ["utf-32"] @?= [Just (JString "utf-32")]
      encoding ["utf-8", "utf-16"] @?= [Just (JString "utf-16")]
      encoding ["utf-8"] @?= [Just (JString "utf-16")]
  , testCase "the id of a request comes back as it was sent" $ do
      let ask ident = JObject [("jsonrpc", JString "2.0"), ("id", ident), ("method", JString "textDocument/hover"), ("params", JObject [])]
          replies = run [initialize [], ask (JString "abc"), ask (JInt 7)]
      map (field "id") replies @?= [Just (JInt 1), Just (JString "abc"), Just (JInt 7)]
      map errorCode (drop 1 replies) @?= [Just (-32601), Just (-32601)]
  , testCase "unknown notifications, $/cancelRequest and responses are ignored" $
      run [ initialize [], notify "initialized" (JObject [])
          , notify "$/cancelRequest" (JObject [("id", JInt 5)])
          , notify "workspace/didChangeConfiguration" (JObject [])
          , notify "textDocument/didOpen" (JObject [])   -- no document in it
          , JObject [("jsonrpc", JString "2.0"), ("id", JInt 3), ("result", JNull)]
          ] `lengthIs` 1
  , testCase "before initialize: requests fail, notifications are dropped" $ do
      let out = run [request 5 "textDocument/hover" JNull, didOpen "file:///a.curly" "curly" 1 broken, shutdown]
      map errorCode out @?= [Just (-32002), Just (-32002)]
  , testCase "a second initialize" $
      map errorCode (run [initialize [], initialize []]) @?= [Nothing, Just (-32600)]
  , testCase "shutdown, then exit: code 0" $ do
      let (out, stop) = runWith defaultConfig (map framed [initialize [], shutdown, exit, initialize []])
      map (field "id") out @?= [Just (JInt 1), Just (JInt 99)]
      map (field "result") out !! 1 @?= Just JNull
      stop @?= Just (Stop 0 Nothing)
  , testCase "exit without shutdown: code 1" $ do
      snd (runWith defaultConfig (map framed [initialize [], exit])) @?= Just (Stop 1 Nothing)
      snd (runWith defaultConfig [framed exit]) @?= Just (Stop 1 Nothing)
  , testCase "after shutdown: requests fail, documents are not analysed" $ do
      let out = run [initialize [], shutdown, request 5 "textDocument/hover" JNull, didOpen "file:///a.curly" "curly" 1 broken]
      map errorCode out @?= [Nothing, Nothing, Just (-32600)]
  , testCase "a body that is not JSON, or not a message" $ do
      let (out, stop) = runWith defaultConfig
            [framed (initialize []), "Content-Length: 5\r\n\r\n{\"a\":", framed (JArray []), framed (JObject [("jsonrpc", JString "2.0")]), framed (request 2 "x" JNull)]
      map errorCode out @?= [Nothing, Just (-32700), Just (-32600), Just (-32600), Just (-32601)]
      map (field "id") (take 3 (drop 1 out)) @?= replicate 3 (Just JNull)
      stop @?= Nothing
  , testCase "input that is not framed stops the server" $ do
      let (out, stop) = runWith defaultConfig [framed (initialize []) <> "Content-Type: x\r\n\r\n{}"]
      out `lengthIs` 1
      stop @?= Just (Stop 1 (Just "header section without Content-Length"))
  ]

lengthIs :: [Value] -> Int -> Assertion
lengthIs out n = assertEqual (show out) n (length out)

-- ---------------------------------------------------------------------------

broken, fixed :: Text
broken = "module A (a)\n\nfn a(x: Int): Int = (x + \n"
fixed = "module A (a)\n\nfn a(x: Int): Int = x + 1\n"

a :: Text
a = "file:///work/src/A.curly"

-- | Open documents in an initialized server; what was published for the first.
opened :: [Value] -> [Value]
opened msgs = published a (run (initialize [] : notify "initialized" (JObject []) : msgs))

diagnostics :: [TestTree]
diagnostics =
  [ testCase "a file with syntax errors" $ do
      let out = opened [didOpen a "curly" 1 broken]
      map summaries out @?=
        [[ (2, 20, 2, 21, 1, "lex/unclosed-bracket")          -- the `(`
         , (2, 24, 2, 24, 1, "syntax/expected-expression") ]] -- the end of the line
      map (field "version") out @?= [Just (JInt 1)]
  , testCase "source, and the message of curly-core as it is" $ do
      let items = concat [is | out <- opened [didOpen a "curly" 1 broken], Just is <- [field "diagnostics" out >>= asArray]]
      map (field "source") items @?= replicate 2 (Just (JString "curly"))
      map (field "message") items @?= map (Just . JString . diagMessage) (parseDiagnostics (parseModule broken))
      assertBool "message text" (any (T.isInfixOf "has no matching closing bracket" . diagMessage) (parseDiagnostics (parseModule broken)))
  , testCase "a file without findings publishes an empty list" $
      map summaries (opened [didOpen a "curly" 1 fixed]) @?= [[]]
  , testCase "fixing the file clears its diagnostics; so does closing it" $ do
      let out = opened [didOpen a "curly" 1 broken, didChange a 2 fixed, didChange a 3 broken, didClose a]
      map (length . summaries) out @?= [2, 0, 2, 0]
      map (field "version") out @?= [Just (JInt 1), Just (JInt 2), Just (JInt 3), Nothing]
  , testCase "closing a document twice, or one never opened, publishes nothing more" $
      opened [didOpen a "curly" 1 broken, didClose a, didClose a, didClose "file:///other.curly"] `lengthIs` 2
  , testCase "several documents" $ do
      let b = "file:///work/src/B.curly"
          out = run [initialize [], didOpen a "curly" 1 broken, didOpen b "curly" 1 fixed, didChange b 2 broken, didClose a]
      map (length . summaries) (published a out) @?= [2, 0]
      map (length . summaries) (published b out) @?= [0, 2]
  , testCase "lint: an error and a warning" $ do
      map summaries (opened [didOpen a "curly" 1 "module A (a)\n\nfn a(): IO<()> = pure()\n"])
        @?= [[(2, 17, 2, 23, 1, "lint/unit-call-pure")]]
      map summaries (opened [didOpen a "curly" 1 "module A (s)\n\nlet s = g(() => 9)\n"])
        @?= [[(2, 10, 2, 12, 2, "lint/nullary-lambda")]]
  , testCase "lint: curly-ignore" $
      map summaries (opened [didOpen a "curly" 1 "module A (s)\n\nlet s = g(() => 9) // curly-ignore: nullary-lambda\n"])
        @?= [[]]
  , testCase "lint: the options of the server's command line" $ do
      let lint = case lintOption "--no-lint=nullary-lambda" defaultLintConfig of
            Just (Right l) -> l
            _ -> error "not a lint option"
          cfg = defaultConfig { cfgLint = lint }
          (out, _) = runWith cfg (map framed [initialize [], didOpen a "curly" 1 "module A (s)\n\nlet s = g(() => 9)\n"])
      map summaries (published a out) @?= [[]]
  , testCase "extensions: from the header of the file and from the server's command line" $ do
      let src = "module A (s)\n\nlet s = $(t)\n"
          rules cfg text = map (map (\(_, _, _, _, _, r) -> r) . summaries)
                               (published a (fst (runWith cfg (map framed [initialize [], didOpen a "curly" 1 text]))))
      rules defaultConfig src @?= [["syntax/extension-off"]]
      rules defaultConfig { cfgExtensions = ["TemplateHaskell"] } src @?= [[]]
      rules defaultConfig ("{-# LANGUAGE TemplateHaskell #-}\n" <> src) @?= [[]]
      rules defaultConfig { cfgExtensions = ["TemplateHaskell"] } ("{-# LANGUAGE NoTemplateHaskell #-}\n" <> src)
        @?= [["syntax/extension-off"]]
  , testCase "the last of several content changes counts; a change by range is not applied" $ do
      let change cs = notify "textDocument/didChange" (JObject
            [("textDocument", JObject [("uri", JString a), ("version", JInt 2)]), ("contentChanges", JArray cs)])
          whole t = JObject [("text", JString t)]
          ranged = JObject [("range", JObject []), ("text", JString "x")]
      map (length . summaries) (opened [didOpen a "curly" 1 fixed, change [whole fixed, whole broken]]) @?= [0, 2]
      map (length . summaries) (opened [didOpen a "curly" 1 fixed, change [ranged]]) @?= [0]
  , testCase "didSave: nothing without text, the text if there is one" $ do
      let save extra = notify "textDocument/didSave" (JObject (("textDocument", JObject [("uri", JString a)]) : extra))
      map (length . summaries) (opened [didOpen a "curly" 1 broken, save []]) @?= [2]
      map (length . summaries) (opened [didOpen a "curly" 1 broken, save [("text", JString fixed)]]) @?= [2, 0]
  , testCase "changes that arrive together are analysed once" $ do
      let msgs = [didOpen a "curly" 1 fixed, didChange a 2 broken, didChange a 3 fixed, didChange a 4 broken]
          together = fst (runWith defaultConfig [framed (initialize []), BS.concat (map framed msgs)])
      map (field "version") (published a together) @?= [Just (JInt 4)]
      map (length . summaries) (published a together) @?= [2]
      -- one by one, each is answered
      map (field "version") (opened msgs) @?= map (Just . JInt) [1, 2, 3, 4]
  , testCase "opened and closed in the same input: nothing to take back" $ do
      let out = fst (runWith defaultConfig [framed (initialize []), framed (didOpen a "curly" 1 broken) <> framed (didClose a)])
      published a out `lengthIs` 0
  ]

-- ---------------------------------------------------------------------------

pragma :: Text
pragma = "{-# OPTIONS_GHC -F -pgmF curly #-}\n"

whichDocuments :: [TestTree]
whichDocuments =
  [ testCase ".hs with the preprocessor header" $
      map summaries (for hs [didOpen hs "haskell" 1 (pragma <> broken)])
        @?= [[(3, 20, 3, 21, 1, "lex/unclosed-bracket"), (3, 24, 3, 24, 1, "syntax/expected-expression")]]
  , testCase ".hs without it: nothing is published, not even an empty list" $ do
      for hs [didOpen hs "haskell" 1 "module A where\n\na :: Int\na = (1 +\n"] `lengthIs` 0
      for hs [didOpen hs "haskell" 1 broken, didChange hs 2 fixed, didClose hs] `lengthIs` 0
  , testCase ".hs: the header is looked at again after every change" $ do
      let out = for hs
            [ didOpen hs "haskell" 1 broken                -- not curly yet
            , didChange hs 2 (pragma <> broken)            -- the header is typed
            , didChange hs 3 broken                        -- and deleted: take the diagnostics back
            , didChange hs 4 fixed                         -- nothing to say
            , didClose hs ]
      map (length . summaries) out @?= [2, 0]
      map (field "version") out @?= [Just (JInt 2), Just (JInt 3)]
  , testCase ".hs: closing takes back what was shown" $
      map (length . summaries) (for hs [didOpen hs "haskell" 1 (pragma <> broken), didClose hs]) @?= [2, 0]
  , testCase ".hs: a pragma behind a curly comment does not count (GHC does not see it either)" $
      for hs [didOpen hs "haskell" 1 ("// comment\n" <> pragma <> broken)] `lengthIs` 0
  , testCase ".hs: lint options given with -optF" $ do
      let body = "module A (s)\n\nlet s = g(() => 9)\n"
      map summaries (for hs [didOpen hs "haskell" 1 (pragma <> body)]) @?= [[(3, 10, 3, 12, 2, "lint/nullary-lambda")]]
      map summaries (for hs [didOpen hs "haskell" 1 ("{-# OPTIONS_GHC -F -pgmF curly -optF --no-lint=L7 #-}\n" <> body)]) @?= [[]]
  , testCase "other files are left alone" $ do
      for "file:///work/notes.txt" [didOpen "file:///work/notes.txt" "plaintext" 1 broken] `lengthIs` 0
      for "file:///work/A.curly.bak" [didOpen "file:///work/A.curly.bak" "plaintext" 1 broken] `lengthIs` 0
      for "file:///work/A.lhs" [didOpen "file:///work/A.lhs" "haskell" 1 (pragma <> broken)] `lengthIs` 0
  , testCase "a document the editor calls curly, whatever its name" $
      map (length . summaries) (for "untitled:Untitled-1" [didOpen "untitled:Untitled-1" "curly" 1 broken]) @?= [2]
  , testCase ".curly whatever the editor calls it" $
      map (length . summaries) (for a [didOpen a "plaintext" 1 broken]) @?= [2]
  ]
  where
    hs = "file:///work/src/A.hs"
    for uri msgs = published uri (run (initialize [] : msgs))

-- ---------------------------------------------------------------------------

positionTests :: [TestTree]
positionTests =
  [ testCase "a tab and characters outside the BMP before the error (UTF-16)" $
      -- line 3 is: TAB let s = "😀😀"; f x      curly's column of x is 25
      at [] tabbed @?= [[(3, 0, 3, 1, 2, "lex/tab"), (3, 19, 3, 20, 1, "syntax/juxtaposition")]]
  , testCase "the same in code points (utf-32)" $
      at ["utf-32", "utf-16"] tabbed @?= [[(3, 0, 3, 1, 2, "lex/tab"), (3, 17, 3, 18, 1, "syntax/juxtaposition")]]
  , testCase "CRLF line ends" $
      at [] "module A (s)\r\n\r\nlet s = \"😀\" ++ f x\r\n" @?= [[(2, 18, 2, 19, 1, "syntax/juxtaposition")]]
  , testCase "a diagnostic at the end of a CRLF line stays on the line" $
      at [] "module A (a)\r\n\r\nfn a(x: Int): Int = (x + \r\n"
        @?= [[(2, 20, 2, 21, 1, "lex/unclosed-bracket"), (2, 24, 2, 24, 1, "syntax/expected-expression")]]
  , testCase "wide characters of the BMP are one unit" $
      at [] "module A (s)\n\nlet s = \"中文\" ++ f x\n" @?= [[(2, 18, 2, 19, 1, "syntax/juxtaposition")]]
  ]
  where
    tabbed = "module A (a)\n\nfn a(xs: [Int]): Int = {\n\tlet s = \"😀😀\"; f x\n}\n"
    at encodings text = map summaries (published a (run [initialize encodings, didOpen a "curly" 1 text]))

-- ---------------------------------------------------------------------------

-- A session whose replies do not depend on how its input is cut: one document, so
-- that the last publication is the same whatever was merged.
session :: [Value]
session =
  [ initialize [], notify "initialized" (JObject [])
  , didOpen a "curly" 1 broken
  , request 2 "textDocument/hover" (JObject [])
  , didChange a 2 ("module A (s)\n\nlet s = \"😀\" ++ f x\n")
  , didChange a 3 fixed
  , didChange a 4 broken
  , shutdown, exit ]

-- What a client is left with: the replies in order, the last diagnostics of
-- the document, the way the server stopped.
outcome :: [BS.ByteString] -> ([Value], Maybe Value, Maybe Stop)
outcome input =
  let (out, stop) = runWith defaultConfig input
  in ([m | m <- out, field "id" m /= Nothing], lastOf (published a out), stop)
  where
    lastOf xs = if null xs then Nothing else Just (last xs)

pieces :: [TestTree]
pieces =
  [ testCase "the reference: one message per read" $ do
      let (replies, final, stop) = outcome (map framed session)
      map (field "id") replies @?= [Just (JInt 1), Just (JInt 2), Just (JInt 99)]
      fmap (length . summaries) final @?= Just 2
      fmap (field "version") final @?= Just (Just (JInt 4))
      stop @?= Just (Stop 0 Nothing)
  , testCase "one byte per read" $
      outcome (map BS.singleton (BS.unpack stream)) @?= outcome (map framed session)
  , testCase "everything in one read" $ do
      let (replies, _, stop) = outcome [stream]
      (replies, stop) @?= (\(r, _, s) -> (r, s)) (outcome (map framed session))
  , testProperty "cut anywhere" $
      forAll (cuts (BS.length stream)) $ \sizes ->
        let (replies, final, stop) = outcome (cutAt sizes stream)
            (replies', final', stop') = outcome (map framed session)
        -- the last change may share a read with `exit`, which ends the server before it is analysed
        in replies === replies' .&&. stop === stop' .&&. (final === final' .||. property (final /= final' && lastChangeWithExit sizes))
  , testProperty "cut anywhere, without the end: the last diagnostics are those of the last version" $
      forAll (cuts (BS.length open)) $ \sizes ->
        outcome (cutAt sizes open) === outcome (map framed (take 7 session))
  ]
  where
    stream = BS.concat (map framed session)
    open = BS.concat (map framed (take 7 session))
    -- does the read that completes the last didChange also complete `exit`?
    lastChangeWithExit sizes =
      let ends = scanl1 (+) sizes
          endOfChange = BS.length open
      in case dropWhile (< endOfChange) ends of
           (e : _) -> e >= BS.length stream
           [] -> True

cuts :: Int -> Gen [Int]
cuts = go
  where
    go n | n <= 0 = pure []
         | otherwise = do
             k <- frequency [(3, choose (1, 8)), (2, choose (1, 200)), (1, choose (1, n))]
             (min k n :) <$> go (n - k)

cutAt :: [Int] -> BS.ByteString -> [BS.ByteString]
cutAt [] rest = [rest | not (BS.null rest)]
cutAt (n : ns) bytes = let (x, rest) = BS.splitAt n bytes in x : cutAt ns rest
