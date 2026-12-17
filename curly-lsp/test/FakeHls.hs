-- | A stand-in for haskell-language-server: a scripted LSP peer on standard
-- input and output.  The test executable turns into it when the variable
-- 'variable' names a directory, which is how the tests put it behind
-- @curly-lsp --hls=...@.  It writes its process id to @pid@ in that
-- directory and every message it receives, one per line, to
-- @received.jsonl@, and answers with canned results:
--
-- * after @initialized@ it asks its client for the configuration and for a
--   progress report, under the identifiers 1 and 2, which a test also uses
--   for its own requests;
-- * for every document it gets it publishes one diagnostic at the first
--   word @mistake@ of the text and none without it, and, the first time, one for a
--   URI that is not an absolute path;
-- * a hover, a definition and a completion say which position they were
--   asked about; a completion also offers the word in front of that
--   position in the text the peer has, as @word|kind@ for a few kinds;
-- * a text that asks for a language extension with @Completion@ in its
--   name gets a diagnostic about that, as the real one would give it;
-- * a document with the word @CRASH@ in a change ends the process with
--   exit code 3.
module FakeHls
  ( variable
  , run
  , received
  ) where

import Control.Monad (forM_, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAlphaNum)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO
import System.Posix.Process (getProcessID)

import Curly.Lsp.Framing
import Curly.Lsp.Json

variable :: String
variable = "CURLY_LSP_TEST_FAKE_HLS"

-- | The messages a fake that logs to this directory has received so far.
received :: FilePath -> IO [Value]
received dir = do
  content <- BS.readFile (dir </> "received.jsonl")
  pure [v | l <- BC.lines content, Right v <- [decode l]]

run :: FilePath -> IO ()
run dir = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  hSetBuffering stdout NoBuffering
  pid <- getProcessID
  writeFile (dir </> "pid") (show pid)
  first <- newIORef True
  texts <- newIORef Map.empty
  let loop decoder = do
        bytes <- BS.hGetSome stdin 65536
        when (BS.null bytes) (exitWith (ExitFailure 2))
        let (bodies, next) = feed bytes decoder
        forM_ bodies $ \body -> do
          BS.appendFile (dir </> "received.jsonl") (body <> "\n")
          either (const (pure ())) (react first texts) (decode body)
        either (const (exitWith (ExitFailure 4))) loop next
  loop newDecoder

write :: Value -> IO ()
write v = B.hPutBuilder stdout (frame (encode v)) >> hFlush stdout

react :: IORef Bool -> IORef (Map.Map Text Text) -> Value -> IO ()
react first texts message = case (field "method" message >>= asText, field "id" message) of
  (Just "initialize", Just ident) -> write $ answer ident $ JObject
    [ ("capabilities", JObject [("completionProvider", JObject [("resolveProvider", JBool True)])])
    , ("serverInfo", JObject [("name", JString "fake-hls"), ("version", JString "0")]) ]
  (Just "initialized", _) -> do
    write (request 1 "workspace/configuration" (JObject [("items", JArray [JObject [("section", JString "haskell")]])]))
    write (request 2 "window/workDoneProgress/create" (JObject [("token", JString "t1")]))
    write (notify "$/progress" (JObject [("token", JString "t1"), ("value", JObject [("kind", JString "begin"), ("title", JString "Faking")])]))
    write (notify "$/progress" (JObject [("token", JString "t1"), ("value", JObject [("kind", JString "end")])]))
  (Just "textDocument/didOpen", _) -> document (text ["textDocument", "text"])
  (Just "textDocument/didChange", _) -> do
    let content = T.concat [t | c <- fromMaybe [] (field "contentChanges" params >>= asArray), Just t <- [field "text" c >>= asText]]
    when ("CRASH" `T.isInfixOf` content) (exitWith (ExitFailure 3))
    document content
  (Just "textDocument/hover", Just ident) -> write $ answer ident $ JObject
    [ ("contents", JObject [("kind", JString "plaintext"), ("value", JString ("hover " <> place))])
    , ("range", JObject [("start", position), ("end", position)]) ]
  (Just "textDocument/definition", Just ident) -> write $ answer ident $ JArray
    [JObject [("uri", JString uri), ("range", JObject [("start", position), ("end", position)])]]
  (Just "textDocument/completion", Just ident) -> do
    content <- Map.findWithDefault "" uri <$> readIORef texts
    let upTo = T.take (integer "character") (fromMaybe "" (lookup (integer "line") (zip [0 ..] (T.splitOn "\n" content))))
        word = T.takeWhileEnd (\c -> isAlphaNum c || c `elem` ("_'." :: String)) upTo
    write $ answer ident $ JObject
      [ ("isIncomplete", JBool False)
      , ("items", JArray (
          JObject
            [ ("label", JString ("completion " <> place))
            , ("textEdit", JObject [("range", JObject [("start", position), ("end", position)]), ("newText", JString "fromFake")])
            , ("command", JObject [("title", JString "import"), ("command", JString "fake.import")]) ]
          : [ JObject [("label", JString (word <> "|" <> T.pack (show kind))), ("kind", JInt kind)] | kind <- [3, 6, 9, 22] ])) ]
  (Just "shutdown", Just ident) -> write (answer ident JNull)
  (Just "exit", _) -> exitWith ExitSuccess
  (Just method, Just ident) -> write $ JObject
    [ ("jsonrpc", JString "2.0"), ("id", ident)
    , ("error", JObject [("code", JInt (-32601)), ("message", JString ("fake: " <> method))]) ]
  _ -> pure ()
  where
    params = fromMaybe JNull (field "params" message)
    text ks = fromMaybe "" (path ks params >>= asText)
    uri = text ["textDocument", "uri"]
    position = fromMaybe JNull (field "position" params)
    number k = maybe "?" (T.pack . show) (field k position >>= asInteger)
    integer k = maybe 0 fromInteger (field k position >>= asInteger) :: Int
    place = T.concat [number "line", ":", number "character", " ", uri]
    document content = do
      modifyIORef' texts (Map.insert uri content)
      let extension = T.takeWhile isAlphaNum (T.drop (T.length "{-# LANGUAGE ") content)
      write $ notify "textDocument/publishDiagnostics" $ JObject
        [ ("uri", JString uri)
        , ("diagnostics", JArray (
            [ JObject
                [ ("range", JObject [("start", at 0 13), ("end", at 0 (13 + toInteger (T.length extension)))])
                , ("severity", JInt 1), ("source", JString "pragmas"), ("message", JString ("Unsupported extension: " <> extension)) ]
            | "Completion" `T.isInfixOf` extension ] ++
            [ JObject
                [ ("range", JObject [("start", at line column), ("end", at line (column + 7))])
                , ("severity", JInt 1), ("source", JString "fake"), ("message", JString "a mistake") ]
            | (before, found) <- [T.breakOn "mistake" content], not (T.null found)
            , let line = toInteger (T.count "\n" before)
                  column = toInteger (T.length (T.takeWhileEnd (/= '\n') before)) ])) ]
      isFirst <- atomicModifyIORef' first (\b -> (False, b))
      when isFirst $ write $ notify "textDocument/publishDiagnostics" $ JObject
        [ ("uri", JString "file://src/A.curly")
        , ("diagnostics", JArray
            [JObject [("range", JObject [("start", at 0 0), ("end", at 1 0)]), ("source", JString "cradle"), ("message", JString "Loading the module failed")]]) ]
    at :: Integer -> Integer -> Value
    at l c = JObject [("line", JInt l), ("character", JInt c)]

request :: Integer -> Text -> Value -> Value
request n method params =
  JObject [("jsonrpc", JString "2.0"), ("id", JInt n), ("method", JString method), ("params", params)]

notify :: Text -> Value -> Value
notify method params = JObject [("jsonrpc", JString "2.0"), ("method", JString method), ("params", params)]

answer :: Value -> Value -> Value
answer ident result = JObject [("jsonrpc", JString "2.0"), ("id", ident), ("result", result)]
