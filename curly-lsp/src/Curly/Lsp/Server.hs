-- |
-- Module      : Curly.Lsp.Server
-- Description : The language server: curly's own diagnostics over LSP
--
-- The diagnostics
-- of the parser, the lint and the emitter for the open documents, published
-- again after every change.  Nothing here is about GHC.
--
-- The server is a pure function of its input.  'feedInput' takes the bytes
-- of one read and returns the bytes to write; 'serve' is the loop around it.
-- A document is not analysed when it changes but at the end of the input
-- that was available together ('flush'), so of several changes that queued
-- up while the server was busy only the last one costs anything.
module Curly.Lsp.Server
  ( Config (..)
  , defaultConfig
    -- * Driving the server
  , Session
  , newSession
  , Stop (..)
  , feedInput
  , serve
    -- * Its parts
  , State
  , initialState
  , handleMessage
  , flush
  , isCurlyDocument
  , analyse
  , diagnosticToJson
  ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import System.Exit (ExitCode (..))
import System.IO

import Curly.Analyse
import Curly.Diagnostic
import Curly.Emit
import Curly.Lint
import Curly.Pragma (extensionOption)
import Curly.Lsp.Framing
import Curly.Lsp.Header
import Curly.Lsp.Json
import Curly.Lsp.Position
import Curly.Position

data Config = Config
  { cfgLint    :: !LintConfig
    -- ^ from the command line of the server; a @.hs@ document adds the
    -- @-optF@ options of its own header
  , cfgVersion :: !Text
  , cfgExtensions :: [Text]
    -- ^ @-X@ on the command line of the server: extensions that are on
    -- without being named in the file headers
  }

defaultConfig :: Config
defaultConfig = Config defaultLintConfig "0" []

-- ---------------------------------------------------------------------------
-- State

data Phase = Starting | Running | Stopping
  deriving (Eq, Show)

data Document = Document
  { docText     :: !Text
  , docVersion  :: !(Maybe Integer)
  , docLanguage :: !Text
  , docShown    :: !Bool   -- ^ diagnostics were published and not taken back
  }

data State = State
  { stPhase    :: !Phase
  , stEncoding :: !Encoding
  , stDocs     :: !(M.Map Text Document)
  , stDirty    :: !(S.Set Text)   -- ^ documents changed since their last analysis
  }

initialState :: State
initialState = State Starting Utf16 M.empty S.empty

-- | Why the server ends: the exit code and, if the input was not the
-- protocol, what was wrong with it.
data Stop = Stop !Int !(Maybe String)
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Messages

-- JSON-RPC and LSP error codes
parseError, invalidRequest, methodNotFound, serverNotInitialized :: Integer
parseError = -32700
invalidRequest = -32600
methodNotFound = -32601
serverNotInitialized = -32002

-- | Process the body of one message: the new state, the messages to send
-- and, after @exit@, the exit code.
handleMessage :: Config -> State -> BS.ByteString -> (State, [Value], Maybe Int)
handleMessage cfg st raw = case decode raw of
  Left e -> (st, [errorResponse JNull parseError ("invalid JSON: " <> T.pack e)], Nothing)
  Right msg -> case (field "method" msg, field "id" msg) of
    (Just (JString method), Just ident) ->
      let (st', reply) = request cfg st method ident (params msg) in (st', [reply], Nothing)
    (Just (JString method), Nothing) -> notification st method (params msg)
    -- a response: the server never sends a request, so there is nothing to match it with
    (Nothing, Just _) -> (st, [], Nothing)
    _ -> (st, [errorResponse JNull invalidRequest "not a request, a notification or a response"], Nothing)
  where
    params = fromMaybe JNull . field "params"

response :: Value -> Value -> Value
response ident result = JObject [("jsonrpc", JString "2.0"), ("id", ident), ("result", result)]

errorResponse :: Value -> Integer -> Text -> Value
errorResponse ident code message = JObject
  [ ("jsonrpc", JString "2.0"), ("id", ident)
  , ("error", JObject [("code", JInt code), ("message", JString message)]) ]

request :: Config -> State -> Text -> Value -> Value -> (State, Value)
request cfg st method ident ps = case method of
  "initialize"
    | stPhase st == Starting ->
        let enc = negotiate ps
        in (st { stPhase = Running, stEncoding = enc }, response ident (initializeResult cfg enc))
    | otherwise -> (st, errorResponse ident invalidRequest "initialize was already sent")
  _ | stPhase st == Starting -> (st, errorResponse ident serverNotInitialized "the server is not initialized")
    | stPhase st == Stopping -> (st, errorResponse ident invalidRequest "the server is shut down")
  "shutdown" -> (st { stPhase = Stopping }, response ident JNull)
  _ -> (st, errorResponse ident methodNotFound ("method not found: " <> method))

-- Code points if the client offers them (no conversion can go wrong then),
-- otherwise UTF-16, which every client has to support.
negotiate :: Value -> Encoding
negotiate ps = case path ["capabilities", "general", "positionEncodings"] ps >>= asArray of
  Just offered | JString "utf-32" `elem` offered -> Utf32
  _ -> Utf16

initializeResult :: Config -> Encoding -> Value
initializeResult cfg enc = JObject
  [ ("capabilities", JObject
      [ ("positionEncoding", JString (encodingName enc))
      , ("textDocumentSync", JObject
          [ ("openClose", JBool True)
          , ("change", JInt 1)   -- TextDocumentSyncKind.Full
          , ("save", JObject [("includeText", JBool False)])
          ])
      ])
  , ("serverInfo", JObject [("name", JString "curly-lsp"), ("version", JString (cfgVersion cfg))])
  ]

notification :: State -> Text -> Value -> (State, [Value], Maybe Int)
notification st method ps = case method of
  "exit" -> (st, [], Just (if stPhase st == Stopping then 0 else 1))
  _ | stPhase st /= Running -> (st, [], Nothing)
  "textDocument/didOpen"
    | Just uri <- textAt ["textDocument", "uri"], Just text <- textAt ["textDocument", "text"] ->
        let old = M.lookup uri (stDocs st)
            doc = Document text (version ["textDocument", "version"])
                           (fromMaybe "" (textAt ["textDocument", "languageId"]))
                           (maybe False docShown old)
        in (changed uri doc, [], Nothing)
  "textDocument/didChange"
    | Just uri <- textAt ["textDocument", "uri"]
    , Just changes <- field "contentChanges" ps >>= asArray
    -- full synchronisation: every change is the whole text, the last one counts
    , (text : _) <- [t | c <- reverse changes, Just (JString t) <- [field "text" c], not (isJust (field "range" c))] ->
        let old = M.lookup uri (stDocs st)
            doc = Document text (version ["textDocument", "version"])
                           (maybe "" docLanguage old) (maybe False docShown old)
        in (changed uri doc, [], Nothing)
  "textDocument/didSave"
    | Just uri <- textAt ["textDocument", "uri"], Just text <- textAt ["text"]
    , Just old <- M.lookup uri (stDocs st), text /= docText old ->
        (changed uri old { docText = text }, [], Nothing)
  "textDocument/didClose"
    | Just uri <- textAt ["textDocument", "uri"] ->
        let shown = maybe False docShown (M.lookup uri (stDocs st))
        in ( st { stDocs = M.delete uri (stDocs st), stDirty = S.delete uri (stDirty st) }
           , [publish uri Nothing [] | shown]
           , Nothing )
  -- initialized, $/cancelRequest, $/setTrace, anything unknown or malformed
  _ -> (st, [], Nothing)
  where
    textAt ks = path ks ps >>= asText
    version ks = path ks ps >>= asInteger
    changed uri doc = st { stDocs = M.insert uri doc (stDocs st), stDirty = S.insert uri (stDirty st) }

-- ---------------------------------------------------------------------------
-- Diagnostics

-- | Analyse the documents that changed and publish their diagnostics.
flush :: Config -> State -> (State, [Value])
flush cfg st = (st { stDocs = docs, stDirty = S.empty }, concat (reverse out))
  where
    (docs, out) = foldl one (stDocs st, []) (S.toAscList (stDirty st))
    one (ds, acc) uri = case M.lookup uri ds of
      Nothing -> (ds, acc)
      Just doc -> case analyse cfg uri (docLanguage doc) (docText doc) of
        Just diags ->
          let index = lineIndex (docText doc)
              items = map (diagnosticToJson (stEncoding st) index) diags
          in (M.insert uri doc { docShown = True } ds, [publish uri (docVersion doc) items] : acc)
        -- no longer a curly source (its header was edited): take back what was shown
        Nothing
          | docShown doc -> (M.insert uri doc { docShown = False } ds, [publish uri (docVersion doc) []] : acc)
          | otherwise -> (ds, acc)

-- | The server reports on @.curly@ files, on documents the editor calls
-- @curly@, and on @.hs@ files whose header makes curly the preprocessor;
-- for the last kind the result is the @-optF@ arguments of the header.
isCurlyDocument :: Text -> Text -> Text -> Maybe [Text]
isCurlyDocument uri language text
  | language == "curly" || ".curly" `T.isSuffixOf` file = Just []
  | ".hs" `T.isSuffixOf` file = preprocessorOptions text
  | otherwise = Nothing
  where
    file = T.takeWhile (\c -> c /= '?' && c /= '#') uri

-- | The diagnostics of a document, in source order; 'Nothing' if it is not
-- a curly source.  They are those of @curly check@ and, for a file without
-- errors, those of the emitter, which @curly build@ and the preprocessor
-- would report.
analyse :: Config -> Text -> Text -> Text -> Maybe [Diagnostic]
analyse cfg uri language text = do
  options <- isCurlyDocument uri language text
  let preprocessor = ".hs" `T.isSuffixOf` T.takeWhile (\c -> c /= '?' && c /= '#') uri
      -- an option the header gets wrong is the preprocessor's to report
      lint = foldl (\l o -> case lintOption (T.unpack o) l of
                              Just (Right l') -> l'
                              _ -> l)
                   (cfgLint cfg) options
      -- the `-X` options among the `-optF` arguments of the header
      headerExtensions args = case extensionOption args of
        Just (Right (e, rest)) -> e : headerExtensions rest
        _ -> case args of
          (_ : rest) -> headerExtensions rest
          [] -> []
      exts = cfgExtensions cfg ++ headerExtensions (map T.unpack options)
      analysis = analyseSource lint checkEmitOptions { eoPreprocessor = preprocessor, eoExtensions = exts } text
  pure (sortDiagnostics (anDiagnostics analysis))

publish :: Text -> Maybe Integer -> [Value] -> Value
publish uri version items = JObject
  [ ("jsonrpc", JString "2.0")
  , ("method", JString "textDocument/publishDiagnostics")
  , ("params", JObject (("uri", JString uri) : [("version", JInt v) | Just v <- [version]] ++ [("diagnostics", JArray items)]))
  ]

diagnosticToJson :: Encoding -> LineIndex -> Diagnostic -> Value
diagnosticToJson enc index d = JObject
  [ ("range", JObject [("start", position start), ("end", position (max start end))])
  , ("severity", JInt (case diagSeverity d of
      SevError -> 1
      SevWarning -> 2))
  , ("code", JString (diagRule d))
  , ("source", JString "curly")
  , ("message", JString (diagMessage d))
  ]
  where
    Span s e = diagSpan d
    start = offsetToLsp enc index (posOffset s)
    end = offsetToLsp enc index (posOffset e)
    position (line, character) =
      JObject [("line", JInt (toInteger line)), ("character", JInt (toInteger character))]

-- ---------------------------------------------------------------------------
-- Driving

-- | The state of the server and the input that is not a whole message yet.
data Session = Session !State !Decoder

newSession :: Session
newSession = Session initialState newDecoder

-- | Give the server the bytes of one read.  It processes the messages they
-- complete, then analyses the documents those messages changed, and returns
-- what to write.  After a 'Stop' the session is over.
feedInput :: Config -> Session -> BS.ByteString -> (Session, B.Builder, Maybe Stop)
feedInput cfg (Session st0 decoder) input = go st0 [] bodies
  where
    (bodies, next) = feed input decoder
    go st out [] = case next of
      Left problem -> (Session st decoder, sent out, Just (Stop 1 (Just problem)))
      Right decoder' ->
        let (st', published) = flush cfg st
        in (Session st' decoder', sent (reverse published ++ out), Nothing)
    go st out (body : rest) = case handleMessage cfg st body of
      (st', replies, Nothing) -> go st' (reverse replies ++ out) rest
      (st', replies, Just code) -> (Session st' decoder, sent (reverse replies ++ out), Just (Stop code Nothing))
    sent = mconcat . map (frame . encode) . reverse

-- | Run the server on two handles until @exit@ or the end of the input.
-- The exit code follows the protocol: 0 after @shutdown@ and @exit@, 1
-- otherwise.
serve :: Config -> Handle -> Handle -> IO ExitCode
serve cfg input output = do
  hSetBinaryMode input True
  hSetBinaryMode output True
  hSetBuffering input NoBuffering
  hSetBuffering output (BlockBuffering Nothing)
  result <- try (loop newSession)
  case result of
    Right code -> pure code
    -- the client went away
    Left e -> hPutStrLn stderr ("curly-lsp: " ++ show (e :: IOException)) >> pure (ExitFailure 1)
  where
    loop session = do
      bytes <- available
      if BS.null bytes
        then pure (ExitFailure 1)   -- end of input without `exit`
        else do
          let (session', out, stop) = feedInput cfg session bytes
          B.hPutBuilder output out
          hFlush output
          case stop of
            Nothing -> loop session'
            Just (Stop code problem) -> do
              mapM_ (\p -> hPutStrLn stderr ("curly-lsp: " ++ p)) problem
              pure (if code == 0 then ExitSuccess else ExitFailure code)

    -- Wait for input, then take everything that has arrived (up to a bound),
    -- so that changes that queued up are seen together.
    available = do
      first <- BS.hGetSome input chunkSize
      if BS.null first then pure first else more [first] (BS.length first)
    more acc n
      | n >= 8 * 1024 * 1024 = pure (BS.concat (reverse acc))
      | otherwise = do
          next <- BS.hGetNonBlocking input chunkSize
          if BS.null next then pure (BS.concat (reverse acc)) else more (next : acc) (n + BS.length next)
    chunkSize = 64 * 1024
