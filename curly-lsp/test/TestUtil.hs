-- | Building LSP messages and running the server as a pure function.
module TestUtil
  ( request
  , notify
  , initialize
  , didOpen
  , didChange
  , didClose
  , framed
  , unframe
  , run
  , runWith
  , published
  , Summary
  , summaries
    -- * Builds
  , initializeWith
  , didSave
  , drive
  , builds
  , sent
  , messages
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Curly.Lsp.Build
import Curly.Lsp.Framing
import Curly.Lsp.Json
import Curly.Lsp.Server

request :: Integer -> Text -> Value -> Value
request n method params =
  JObject [("jsonrpc", JString "2.0"), ("id", JInt n), ("method", JString method), ("params", params)]

notify :: Text -> Value -> Value
notify method params = JObject [("jsonrpc", JString "2.0"), ("method", JString method), ("params", params)]

-- | @initialize@ with the given position encodings offered (none: the
-- capability is absent, as with clients older than LSP 3.17).
initialize :: [Text] -> Value
initialize encodings = request 1 "initialize" $ JObject
  [ ("processId", JNull)
  , ("rootUri", JNull)
  , ("capabilities", JObject
      [("general", JObject [("positionEncodings", JArray (map JString encodings))]) | not (null encodings)])
  ]

didOpen :: Text -> Text -> Integer -> Text -> Value
didOpen uri language version text = notify "textDocument/didOpen" $ JObject
  [("textDocument", JObject
      [("uri", JString uri), ("languageId", JString language), ("version", JInt version), ("text", JString text)])]

didChange :: Text -> Integer -> Text -> Value
didChange uri version text = notify "textDocument/didChange" $ JObject
  [ ("textDocument", JObject [("uri", JString uri), ("version", JInt version)])
  , ("contentChanges", JArray [JObject [("text", JString text)]])
  ]

didClose :: Text -> Value
didClose uri = notify "textDocument/didClose" (JObject [("textDocument", JObject [("uri", JString uri)])])

framed :: Value -> BS.ByteString
framed = BL.toStrict . B.toLazyByteString . frame . encode

-- | The messages in a stream of framed output.
unframe :: BS.ByteString -> [Value]
unframe bytes = case feed bytes newDecoder of
  (bodies, Right d) | pendingBytes d == 0 -> map (either (error . ("output is not JSON: " ++)) id . decode) bodies
  (_, Right _) -> error "output ends inside a message"
  (_, Left e) -> error ("output is not framed: " ++ e)

-- | Feed the server pieces of input, each as one read; what it sent, and
-- how it stopped.  Input after a stop is not looked at.
runWith :: Config -> [BS.ByteString] -> ([Value], Maybe Stop)
runWith cfg = go newSession mempty
  where
    go _ out [] = (unframe (build out), Nothing)
    go session out (piece : rest) = case feedInput cfg session piece of
      (_, more, Just stop) -> (unframe (build (out <> more)), Just stop)
      (session', more, Nothing) -> go session' (out <> more) rest
    build = BL.toStrict . B.toLazyByteString

-- | Every message is a read of its own.
run :: [Value] -> [Value]
run = fst . runWith defaultConfig . map framed

-- | The parameters of the @publishDiagnostics@ notifications for a document, in order.
published :: Text -> [Value] -> [Value]
published uri msgs =
  [ params
  | m <- msgs, field "method" m == Just (JString "textDocument/publishDiagnostics")
  , Just params <- [field "params" m], field "uri" params == Just (JString uri) ]

-- | (start line, start character, end line, end character, severity, code);
-- the code is empty for a diagnostic without one
type Summary = (Integer, Integer, Integer, Integer, Integer, Text)

-- | The diagnostics of one @publishDiagnostics@.
summaries :: Value -> [Summary]
summaries params =
  [ (int ["range", "start", "line"], int ["range", "start", "character"]
    , int ["range", "end", "line"], int ["range", "end", "character"]
    , int ["severity"], fromMaybe "" (field "code" d >>= asText))
  | d <- fromMaybe (error "no diagnostics") (field "diagnostics" params >>= asArray)
  , let int ks = fromMaybe (error ("no " ++ show ks)) (path ks d >>= asInteger) ]

-- | @initialize@ with a workspace root and initialization options.
initializeWith :: Maybe Text -> Value -> Value
initializeWith root options = request 1 "initialize" $ JObject
  [ ("processId", JNull)
  , ("rootUri", maybe JNull JString root)
  , ("capabilities", JObject [])
  , ("initializationOptions", options)
  ]

didSave :: Text -> Value
didSave uri = notify "textDocument/didSave" (JObject [("textDocument", JObject [("uri", JString uri)])])

-- | Give the server events one by one; for each, what it sent and what it
-- wanted done about builds.  Nothing is run: a test that wants a build to
-- end puts the 'Finished' event into the list itself.
drive :: Config -> [Event] -> [([Value], [Effect])]
drive cfg = go newSession
  where
    go _ [] = []
    go session (event : rest) =
      let (session', out, effects, stop) = step cfg session event
          here = (unframe (BL.toStrict (B.toLazyByteString out)), effects)
      in here : maybe (go session' rest) (const []) stop

-- | The builds that were asked for, in order.
builds :: [([Value], [Effect])] -> [BuildRequest]
builds steps = [r | (_, effects) <- steps, StartBuild r <- effects]

sent :: [([Value], [Effect])] -> [Value]
sent = concatMap fst

-- | The (type, text) of the @window/showMessage@ or @window/logMessage@ notifications.
messages :: Text -> [Value] -> [(Integer, Text)]
messages method msgs =
  [ (level, text)
  | m <- msgs, field "method" m == Just (JString method)
  , Just level <- [path ["params", "type"] m >>= asInteger]
  , Just text <- [path ["params", "message"] m >>= asText] ]
