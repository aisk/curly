-- |
-- Module      : Curly.Lsp.Server
-- Description : The language server
--
-- Seven things, for the documents that are curly sources:
--
-- * the diagnostics of the parser, the lint and the emitter, published
--   again after every change;
-- * if the client switched it on, the diagnostics of the project's build:
--   the server asks for the build command to be run when a document is
--   saved, reads GHC's diagnostics from its output ("Curly.Ghc.Output"),
--   adds curly's hints ("Curly.Ghc.Hint") and publishes them together with
--   its own, also for files that are not open;
-- * the outline, folding ranges and selection ranges of a document
--   ("Curly.Lsp.Outline");
-- * formatting of a whole document ("Curly.Format"), as @curly fmt@ does it;
-- * completion of the names the syntax tree has: the local names in scope
--   at the cursor, the declarations of the module, the names its imports
--   list and the keywords ("Curly.Lsp.Complete");
-- * if the client switched it on, what a haskell-language-server process
--   says about the generated Haskell of a project: its diagnostics, hover,
--   definitions, references and the names to complete that curly cannot
--   know ("Curly.Lsp.Hls");
-- * nothing else that needs types.
--
-- The server is a pure function of the events it gets.  'step' takes the
-- bytes of one read, or the result of a build, and returns the bytes to
-- write and what to do about builds and about the other language server;
-- 'serve' is the loop around it that reads, writes, runs the commands
-- ("Curly.Lsp.Runner") and the process ("Curly.Lsp.Child").  A
-- document is not analysed when it changes but at the end of the input that
-- was available together ('flush'), so of several changes that queued up
-- while the server was busy only the last one costs anything, and several
-- saves in one read ask for one build.
--
-- The diagnostics of a build belong to the text the build saw.  They are
-- kept until the next build ends.  When a document is edited in between,
-- those on lines the edit did not touch stay (moved along with their
-- lines), and those on changed lines are dropped ('remap').
module Curly.Lsp.Server
  ( Config (..)
  , defaultConfig
    -- * Driving the server
  , Session
  , newSession
  , Stop (..)
  , Event (..)
  , Effect (..)
  , step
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
  , formattingEdits
  ) where

import Control.Concurrent (forkIO)
import qualified Data.ByteString.Lazy as BL
import Control.Concurrent.Chan
import Control.Exception (IOException, SomeException, finally, try)
import Control.Monad (forM_, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, (</>))
import System.IO
import System.Process (getCurrentPid)

import Curly.Analyse
import Curly.Diagnostic
import Curly.Emit
import Curly.Format
import Curly.Ghc.Locate (collapse)
import Curly.Ghc.Output (parseBuildOutput)
import Curly.Lint
import Curly.Parser (parseModule)
import Curly.Lsp.Build
import Curly.Lsp.Child
import Curly.Lsp.Complete (ownAnswer, siteAt)
import Curly.Lsp.Framing
import Curly.Lsp.Header
import Curly.Lsp.Hls
import Curly.Lsp.Json
import Curly.Lsp.Outline
import Curly.Lsp.Position
import Curly.Lsp.Project (Scan (..), ScanRequest, scanProject)
import Curly.Lsp.Runner
import Curly.Lsp.Uri
import Curly.Position

data Config = Config
  { cfgLint    :: !LintConfig
    -- ^ from the command line of the server; a @.hs@ document adds the
    -- @-optF@ options of its own header
  , cfgVersion :: !Text
  , cfgSettings :: !Settings
    -- ^ the settings before the client sends any; @--build@ on the command
    -- line of the server switches the build on here
  , cfgDelay :: !Int
    -- ^ microseconds between a request for a build and the start of its command
  , cfgHls :: !HlsSettings
    -- ^ the settings of the proxy before the client sends any; @--hls@ on
    -- the command line of the server switches it on here
  , cfgBackoff :: !Int
    -- ^ microseconds before a haskell-language-server that ended is started again
  , cfgProcessId :: !(Maybe Integer)
    -- ^ the process of the server, which a haskell-language-server is told to watch
  }

defaultConfig :: Config
defaultConfig = Config defaultLintConfig "0" defaultSettings 200000 defaultHlsSettings 1000000 Nothing

-- ---------------------------------------------------------------------------
-- State

data Phase = Starting | Running | Stopping
  deriving (Eq, Show)

data Document = Document
  { docText     :: !Text
  , docVersion  :: !(Maybe Integer)
  , docLanguage :: !Text
  , docShown    :: !Bool            -- ^ diagnostics were published and not taken back
  , docOwn      :: !(Maybe [Value])
    -- ^ curly's own diagnostics for the text; 'Nothing' if the document is
    -- not a curly source (or was not analysed yet)
  }

-- | The diagnostics of the last build for one file.
data Built = Built
  { builtItems :: !FileItems
  , builtUri   :: !Text   -- ^ the URI they were last published under
  }

data State = State
  { stPhase      :: !Phase
  , stEncoding   :: !Encoding
  , stDocs       :: !(M.Map Text Document)
  , stDirty      :: !(S.Set Text)   -- ^ documents changed since their last analysis
  , stRoot       :: !(Maybe FilePath)   -- ^ the workspace root
  , stSettings   :: !Settings
  , stWanted     :: !Bool           -- ^ something happened that calls for a build
  , stGeneration :: !Int            -- ^ of the last build asked for
  , stRunning    :: !Bool           -- ^ its result has not arrived
  , stBuilt      :: !(M.Map FilePath Built)
  , stNotes      :: [Value]         -- ^ messages for the client, to send with the next flush (newest first)
  , stEffects    :: [Effect]        -- ^ for the caller of 'step' (newest first)
  , stHlsSettings :: !HlsSettings
  , stClient     :: !Client         -- ^ what the editor can do, for the other language server to know
  , stProxy      :: !Proxy
  , stSaved      :: !(S.Set FilePath)   -- ^ curly files saved since the last flush
  }

initialState :: State
initialState = State Starting Utf16 M.empty S.empty Nothing defaultSettings False 0 False M.empty [] []
                     defaultHlsSettings (Client False Nothing Nothing) newProxy S.empty

-- | What the server gets.
data Event
  = Received !BS.ByteString   -- ^ the bytes of one read
  | Finished !BuildResult     -- ^ a build that 'StartBuild' asked for has ended
  | HlsOutput !Int !BS.ByteString
    -- ^ what the haskell-language-server of a generation wrote
  | HlsExited !Int !(Either Text Int)
    -- ^ it ended with this exit code, or could not be started
  | Scanned !Scan             -- ^ the answer to 'ScanProject'

-- | What the server wants done besides writing its output.
data Effect
  = StartBuild !BuildRequest
    -- ^ run this command, instead of the one that is still running if there
    -- is one, and come back with 'Finished'
  | CancelBuild
  | StartHls !HlsStart
    -- ^ start a haskell-language-server, in the place of the one that runs,
    -- and come back with 'HlsOutput' and 'HlsExited'
  | HlsSend !Int !BS.ByteString
    -- ^ framed messages for the process of a generation
  | StopHls                   -- ^ end the process; no more news of it is wanted
  | ScanProject !ScanRequest  -- ^ find the curly modules of the workspace and come back with 'Scanned'
  deriving (Eq, Show)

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
      let (st', replies) = request cfg st method ident (params msg) in (st', replies, Nothing)
    (Just (JString method), Nothing) -> notification st method (params msg)
    -- a response: the only requests the server sends ask the client to
    -- show progress, and their answers change nothing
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

request :: Config -> State -> Text -> Value -> Value -> (State, [Value])
request cfg st method ident ps = case method of
  "initialize"
    | stPhase st == Starting ->
        let enc = negotiate ps
            options = field "initializationOptions" ps
            settings = maybe id updateSettings options (cfgSettings cfg)
            hls = maybe id updateHlsSettings options (cfgHls cfg)
        in ( st { stPhase = Running, stEncoding = enc, stRoot = workspaceRoot ps, stSettings = settings
                , stHlsSettings = hls, stClient = clientOf ps }
           , [response ident (initializeResult cfg enc hls)] )
    | otherwise -> (st, [errorResponse ident invalidRequest "initialize was already sent"])
  _ | stPhase st == Starting -> (st, [errorResponse ident serverNotInitialized "the server is not initialized"])
    | stPhase st == Stopping -> (st, [errorResponse ident invalidRequest "the server is shut down"])
  "shutdown" ->
    let (st', out) = absorb st (stopProxy (environment cfg st) (stProxy st))
    in ( st' { stPhase = Stopping, stWanted = False, stEffects = [CancelBuild | stRunning st] ++ stEffects st'
             , stRunning = False, stGeneration = stGeneration st + 1 }
       , out ++ [response ident JNull] )
  "textDocument/documentSymbol" -> (st, [response ident (onDocument (\enc text parsed -> documentSymbols enc text parsed))])
  "textDocument/foldingRange" -> (st, [response ident (onDocument (\_ _ parsed -> foldingRanges parsed))])
  "textDocument/selectionRange" -> (st, [response ident (onDocument (\enc text parsed -> selectionRanges enc text parsed positions))])
  "textDocument/formatting" -> (st, [response ident formatting])
  _ | Just what <- forwardable method, hlsEnable (stHlsSettings st) ->
        -- the other server has to have the text the position is in
        let (st1, published) = if S.null (stDirty st) then (st, []) else flush cfg st
        in case forward (environment cfg st1) what ident ps (stProxy st1) of
             Just result -> let (st2, out) = absorb st1 result in (st2, published ++ out)
             -- it is not running or does not have the document: no answer
             -- for a position, an item stays as it is, and completion has
             -- curly's own names until it is there
             Nothing -> (st1, published ++ [response ident (case what of
               Resolve -> ps
               Completion -> completion True
               _ -> JNull)])
  "textDocument/completion" -> (st, [response ident (completion False)])
  _ -> (st, [errorResponse ident methodNotFound ("method not found: " <> method)])
  where
    formatting = fromMaybe JNull $ do
      uri <- path ["textDocument", "uri"] ps >>= asText
      doc <- M.lookup uri (stDocs st)
      _ <- isCurlyDocument uri (docLanguage doc) (docText doc)
      pure (formattingEdits (stEncoding st) (docText doc))
    -- the names the syntax tree has; marked incomplete if the other
    -- language server is going to have more
    completion incomplete = fromMaybe JNull $ do
      uri <- path ["textDocument", "uri"] ps >>= asText
      doc <- M.lookup uri (stDocs st)
      _ <- isCurlyDocument uri (docLanguage doc) (docText doc)
      line <- path ["position", "line"] ps >>= asInteger
      character <- path ["position", "character"] ps >>= asInteger
      let offset = positionToOffset (stEncoding st) (lineIndex (docText doc)) (fromInteger line, fromInteger character)
      pure (ownAnswer incomplete (siteAt (docText doc) offset))
    -- the answer for the document of the request; null for one that is not
    -- open or not a curly source
    onDocument answer = fromMaybe JNull $ do
      uri <- path ["textDocument", "uri"] ps >>= asText
      doc <- M.lookup uri (stDocs st)
      _ <- isCurlyDocument uri (docLanguage doc) (docText doc)
      pure (answer (stEncoding st) (docText doc) (parseModule (docText doc)))
    positions =
      [ (fromInteger l, fromInteger c)
      | p <- fromMaybe [] (field "positions" ps >>= asArray)
      , Just l <- [field "line" p >>= asInteger], Just c <- [field "character" p >>= asInteger] ]

-- | The answer to @textDocument/formatting@: the edits that turn a document
-- into its formatted text.  It is one edit that replaces the lines from the
-- first to the last one that changes, no edit for a document that is
-- formatted already, and @null@ for a document with syntax errors, which
-- the formatter does not touch (its diagnostics are published anyway).  The
-- formatting options of the request are not used: the style is fixed.
formattingEdits :: Encoding -> Text -> Value
formattingEdits enc text = case formatSource defaultFormatOptions text of
  Left _ -> JNull
  Right out
    | out == text -> JArray []
    | otherwise ->
        let -- what both have in common at the start and at the end, in whole lines
            before = T.dropWhileEnd (/= '\n') (maybe "" (\(c, _, _) -> c) (T.commonPrefixes text out))
            oldRest = T.drop (T.length before) text
            newRest = T.drop (T.length before) out
            common = maybe "" (\(c, _, _) -> T.reverse c) (T.commonPrefixes (T.reverse oldRest) (T.reverse newRest))
            after = T.drop 1 (T.dropWhile (/= '\n') common)
            index = lineIndex text
            position offset = let (l, c) = offsetToLsp enc index offset
                              in JObject [("line", JInt (toInteger l)), ("character", JInt (toInteger c))]
        in JArray
             [ JObject
                 [ ("range", JObject [("start", position (T.length before)), ("end", position (T.length text - T.length after))])
                 , ("newText", JString (T.dropEnd (T.length after) newRest)) ] ]

-- Code points if the client offers them (no conversion can go wrong then),
-- otherwise UTF-16, which every client has to support.
negotiate :: Value -> Encoding
negotiate ps = case path ["capabilities", "general", "positionEncodings"] ps >>= asArray of
  Just offered | JString "utf-32" `elem` offered -> Utf32
  _ -> Utf16

-- The first workspace folder, else the root the older fields name.
workspaceRoot :: Value -> Maybe FilePath
workspaceRoot ps = listToMaybe
  [collapse p | Just p <- [folder >>= uriToPath, rootUri >>= uriToPath, T.unpack <$> rootPath], isAbsolute p]
  where
    folder = case field "workspaceFolders" ps >>= asArray of
      Just (f : _) -> field "uri" f >>= asText
      _ -> Nothing
    rootUri = field "rootUri" ps >>= asText
    rootPath = field "rootPath" ps >>= asText

initializeResult :: Config -> Encoding -> HlsSettings -> Value
initializeResult cfg enc hls = JObject
  [ ("capabilities", JObject $
      [ ("positionEncoding", JString (encodingName enc))
      , ("textDocumentSync", JObject
          [ ("openClose", JBool True)
          , ("change", JInt 1)   -- TextDocumentSyncKind.Full
          , ("save", JObject [("includeText", JBool False)])
          ])
      , ("documentSymbolProvider", JBool True)
      , ("foldingRangeProvider", JBool True)
      , ("selectionRangeProvider", JBool True)
      , ("documentFormattingProvider", JBool True)
      -- the names of the syntax tree, and with haskell-language-server the rest
      , ("completionProvider", JObject [("resolveProvider", JBool (hlsEnable hls)), ("triggerCharacters", JArray [JString "."])])
      ] ++
      -- answered through haskell-language-server
      [ member
      | hlsEnable hls
      , member <-
          [ ("hoverProvider", JBool True)
          , ("definitionProvider", JBool True)
          , ("referencesProvider", JBool True) ] ])
  , ("serverInfo", JObject [("name", JString "curly-lsp"), ("version", JString (cfgVersion cfg))])
  ]

notification :: State -> Text -> Value -> (State, [Value], Maybe Int)
notification st method ps = case method of
  "exit" ->
    let (st', _) = absorb st (stopProxy (environment defaultConfig st) (stProxy st))
    in (st' { stEffects = [CancelBuild | stRunning st] ++ stEffects st' }, [], Just (if stPhase st == Stopping then 0 else 1))
  _ | stPhase st /= Running -> (st, [], Nothing)
  "textDocument/didOpen"
    | Just uri <- textAt ["textDocument", "uri"], Just text <- textAt ["textDocument", "text"] ->
        let old = M.lookup uri (stDocs st)
            language = fromMaybe "" (textAt ["textDocument", "languageId"])
            doc = Document text (version ["textDocument", "version"]) language (maybe False docShown old) Nothing
            -- the first curly source of the session: the editor has just
            -- been started and nothing was built yet
            first = stGeneration st == 0 && isJust (isCurlyDocument uri language text)
        in (look uri (changed uri doc) { stWanted = stWanted st || first }, [], Nothing)
  "textDocument/didChange"
    | Just uri <- textAt ["textDocument", "uri"]
    , Just changes <- field "contentChanges" ps >>= asArray
    -- full synchronisation: every change is the whole text, the last one counts
    , (text : _) <- [t | c <- reverse changes, Just (JString t) <- [field "text" c], not (isJust (field "range" c))] ->
        let old = M.lookup uri (stDocs st)
            doc = Document text (version ["textDocument", "version"])
                           (maybe "" docLanguage old) (maybe False docShown old) Nothing
        in (changed uri doc, [], Nothing)
  "textDocument/didSave"
    | Just uri <- textAt ["textDocument", "uri"] ->
        let st' = case (textAt ["text"], M.lookup uri (stDocs st)) of
              (Just text, Just old) | text /= docText old -> changed uri old { docText = text, docOwn = Nothing }
              _ -> st
            file = maybeToList (curlyFile uri)
        in (look uri st' { stWanted = True, stSaved = foldr S.insert (stSaved st') file }, [], Nothing)
  "textDocument/didClose"
    | Just uri <- textAt ["textDocument", "uri"] ->
        let shown = maybe False docShown (M.lookup uri (stDocs st))
            -- the other server goes back to the text of the file
            st' = look uri st { stDocs = M.delete uri (stDocs st), stDirty = S.delete uri (stDirty st) }
            file = collapse <$> uriToPath uri
            -- what the build and the other server said about the file stays,
            -- as for any file that is not open
            items = maybe [] (closedItems st') file
        in case file >>= \f -> (,) f <$> M.lookup f (stBuilt st) of
             Just (f, built) | not (null items) ->
               (st' { stBuilt = M.insert f built { builtUri = uri } (stBuilt st) }, [publish uri Nothing items], Nothing)
             _ -> (st', [publish uri Nothing items | shown || not (null items)], Nothing)
  "workspace/didChangeConfiguration"
    | Just settings <- field "settings" ps, settings /= JNull ->
        let new = updateSettings settings (stSettings st)
            old = stSettings st
            opened = or [isJust (isCurlyDocument uri (docLanguage d) (docText d)) | (uri, d) <- M.toList (stDocs st)]
            -- the settings of the other language server
            hls = updateHlsSettings settings (stHlsSettings st)
            (st0, told) = absorb st { stHlsSettings = hls }
                            (reconfigure (stHlsSettings st) (environment defaultConfig st { stHlsSettings = hls }) (stProxy st))
        in if new == old then (st0, told, Nothing)
           else if not (setBuild new)
             -- switched off: stop, and take back what the builds said
             then let (st', out) = replaceBuilt M.empty st0 { stSettings = new, stWanted = False, stRunning = False
                                                            , stGeneration = stGeneration st + 1
                                                            , stEffects = [CancelBuild | stRunning st] ++ stEffects st0 }
                  in (st', told ++ out, Nothing)
             else (st0 { stSettings = new, stWanted = stWanted st || opened }, told, Nothing)
  "$/cancelRequest"
    | Just ident <- field "id" ps -> let (st', out) = absorb st (stProxy st, cancel ident (stProxy st)) in (st', out, Nothing)
  "window/workDoneProgress/cancel"
    | Just token <- field "token" ps ->
        let (st', out) = absorb st (stProxy st, progressCancel token (stProxy st)) in (st', out, Nothing)
  -- initialized, $/setTrace, anything unknown or malformed
  _ -> (st, [], Nothing)
  where
    textAt ks = path ks ps >>= asText
    version ks = path ks ps >>= asInteger
    changed uri doc = st { stDocs = M.insert uri doc (stDocs st), stDirty = S.insert uri (stDirty st) }
    -- something happened to a curly file that the other language server may have to hear of
    look uri s = if isJust (curlyFile uri) then s { stProxy = trigger (stProxy s) } else s

-- ---------------------------------------------------------------------------
-- The other language server

-- | The path of a @.curly@ file: the documents haskell-language-server is
-- asked about.  (A curly source named @.hs@ is its own to load.)
curlyFile :: Text -> Maybe FilePath
curlyFile uri
  | ".curly" `T.isSuffixOf` T.takeWhile (\c -> c /= '?' && c /= '#') uri = collapse <$> uriToPath uri
  | otherwise = Nothing

environment :: Config -> State -> Env
environment cfg st = Env
  { envEncoding = stEncoding st
  , envRaw = setRawMessages (stSettings st)
  , envRoot = stRoot st
  , envSettings = stHlsSettings st
  , envClient = stClient st
  , envOpen = (`M.lookup` open)
  , envBackoff = cfgBackoff cfg
  , envProcessId = cfgProcessId cfg
  }
  where open = M.fromList [(file, docText d) | (uri, d) <- M.toList (stDocs st), Just file <- [curlyFile uri]]

-- | Take what the proxy wants done: its messages for the editor are
-- returned, its messages for the other server and its wishes about the
-- process become effects, and the files whose diagnostics changed are
-- published again.
absorb :: State -> (Proxy, [Action]) -> (State, [Value])
absorb st0 (proxy, actions) = foldl one (st0 { stProxy = proxy }, []) actions
  where
    one (st, out) = \case
      ToClient message -> (st, out ++ [message])
      ToHls generation message -> (effect (HlsSend generation (BL.toStrict (B.toLazyByteString (frame (encode message))))) st, out)
      Start process -> (effect (StartHls process) st, out)
      Halt -> (effect StopHls st, out)
      ScanFor scan -> (effect (ScanProject scan) st, out)
      Refresh file -> let (st', more) = publishFile file st in (st', out ++ more)
    effect e st = st { stEffects = e : stEffects st }

-- | Let the proxy catch up: the documents that changed, and a look at the
-- project if one is due.
pumpProxy :: Config -> [FilePath] -> State -> (State, [Value])
pumpProxy cfg changed st = absorb st (pump (environment cfg st) changed (stProxy st))

-- | Publish the diagnostics of a curly file again, open or not.
publishFile :: FilePath -> State -> (State, [Value])
publishFile file st = case [uri | uri <- M.keys (stDocs st), fmap collapse (uriToPath uri) == Just file] of
  (uri : _) -> publishDocument uri st
  [] -> (st, [publish (maybe (pathToUri file) builtUri (M.lookup file (stBuilt st))) Nothing (closedItems st file)])

-- | The diagnostics of a file that is not open: those of the last build and
-- those of the other language server.  Where that one has spoken, GHC's
-- diagnostics from the build are left out: they would be there twice.
closedItems :: State -> FilePath -> [Value]
closedItems st file = map itemToJson (fromBuild ++ maybe [] fiItems fromHls)
  where
    fromHls = proxyItems (stProxy st) file
    fromBuild = [i | b <- maybeToList (M.lookup file (stBuilt st)), i <- visible False (builtItems b), itemOwn i || isNothing fromHls]

-- ---------------------------------------------------------------------------
-- Diagnostics

-- | Analyse the documents that changed, publish their diagnostics, and ask
-- for a build if one is due.
flush :: Config -> State -> (State, [Value])
flush cfg st0 = (st4 { stNotes = [], stSaved = S.empty }, reverse (stNotes st2) ++ published ++ proxied ++ afterSave)
  where
    -- the other language server gets the new texts, then hears of the saves
    (st3, proxied) = pumpProxy cfg (mapMaybe curlyFile (S.toAscList (stDirty st0))) st2
    (st4, afterSave) = absorb st3 (stProxy st3, concatMap (\file -> saved file (stProxy st3)) (S.toAscList (stSaved st3)))
    (st1, published) = foldl one (st0 { stDirty = S.empty }, []) (S.toAscList (stDirty st0))
    one (st, out) uri = case M.lookup uri (stDocs st) of
      Nothing -> (st, out)
      Just doc ->
        let own = fmap (\diags -> map (diagnosticToJson (stEncoding st) (lineIndex (docText doc))) diags)
                       (analyse cfg uri (docLanguage doc) (docText doc))
            (st', more) = publishDocument uri st { stDocs = M.insert uri doc { docOwn = own } (stDocs st) }
        in (st', out ++ more)
    st2 = requestBuild st1

-- A build is due when something asked for one, the client switched builds
-- on, and there is a directory to run it in.
requestBuild :: State -> State
requestBuild st
  | not (stWanted st) || stPhase st /= Running = st { stWanted = False }
  | not (setBuild (stSettings st)) = st { stWanted = False }
  | otherwise = case stRoot st of
      Nothing -> st { stWanted = False
                    , stNotes = logMessage 2 "curly-lsp: the build is switched on, but the client named no workspace folder to run it in" : stNotes st }
      Just root ->
        let generation = stGeneration st + 1
            dir = maybe root (\d -> collapse (root </> T.unpack d)) (setDirectory (stSettings st))
            command = setCommand (stSettings st)
        in st { stWanted = False, stGeneration = generation, stRunning = True
              , stEffects = StartBuild (BuildRequest generation command dir) : stEffects st
              , stNotes = logMessage 3 ("curly-lsp: running `" <> command <> "` in " <> T.pack dir) : stNotes st }

-- | The diagnostics of an open document: curly's own for its text as it is,
-- and those of the last build as far as they still apply.  A document that
-- is not a curly source gets none, and what it was shown is taken back.
publishDocument :: Text -> State -> (State, [Value])
publishDocument uri st = case M.lookup uri (stDocs st) of
  Nothing -> (st, [])
  Just doc -> case docOwn doc of
    Just own ->
      let file = collapse <$> uriToPath uri
          built = file >>= (`M.lookup` stBuilt st)
          -- of the other language server, for the text it has
          fromHls = file >>= proxyItems (stProxy st)
          moved items = remap (fiBase items) (docText doc) (fiItems items)
          fromBuild
            | isJust fromHls = []   -- GHC's diagnostics would be there twice
            | otherwise = maybe [] (\b -> remap (fiBase (builtItems b)) (docText doc) (visible True (builtItems b))) built
          -- under another spelling of the URI while the file was not open
          stale = [publish (builtUri b) Nothing [] | Just b <- [built], builtUri b /= uri]
          stBuilt' = case (file, built) of
            (Just f, Just b) -> M.insert f b { builtUri = uri } (stBuilt st)
            _ -> stBuilt st
      in ( st { stDocs = M.insert uri doc { docShown = True } (stDocs st), stBuilt = stBuilt' }
         , stale ++ [publish uri (docVersion doc) (own ++ map itemToJson (fromBuild ++ maybe [] moved fromHls))] )
    Nothing
      | docShown doc -> (st { stDocs = M.insert uri doc { docShown = False } (stDocs st) }, [publish uri (docVersion doc) []])
      | otherwise -> (st, [])

-- | The diagnostics of a build to show for a file.  For an open document
-- the server's own analysis is newer than what @curly build@ printed.
visible :: Bool -> FileItems -> [Item]
visible open items
  | open = filter (not . itemOwn) (fiItems items)
  | otherwise = fiItems items

-- | A build has ended.
finished :: BuildResult -> State -> (State, [Value])
finished result st
  | resGeneration result /= stGeneration st || not (stRunning st) = (st, [])   -- overtaken or cancelled
  | otherwise =
      let files = M.filterWithKey curlySource (fileItems (stEncoding st) (setRawMessages (stSettings st)) result)
          curlySource file items = isJust (isCurlyDocument (pathToUri file) "" (fiBase items))
          (st', out) = replaceBuilt files st { stRunning = False }
      in (st', notes files ++ out)
  where
    total = length (parseBuildOutput (resOutput result))
    count files severity = length
      [ () | items <- M.elems files, i <- fiItems items, lookup "severity" (itemFields i) == Just (JInt severity) ]
    notes files = case resExit result of
      Left problem -> [showMessage 1 ("curly-lsp: the build command could not be run: " <> problem)]
      Right code ->
        logMessage 3 (T.concat
          [ "curly-lsp: the build ended with exit code ", T.pack (show code), ": "
          , T.pack (show (count files 1)), " error(s) and ", T.pack (show (count files 2)), " warning(s) in curly sources" ])
        : [ showMessage 2 (T.intercalate "\n"
              ("curly-lsp: the build failed (exit code " <> T.pack (show code) <> ") and its output has no diagnostic with a position. It ends:"
               : lastLines 8 (resOutput result)))
          | code /= 0, total == 0 ]
    lastLines n = reverse . take n . reverse . filter (not . T.null . T.strip) . T.lines

-- | Put the diagnostics of a new build in the place of the old ones and
-- publish for every file that had or has some.
replaceBuilt :: M.Map FilePath FileItems -> State -> (State, [Value])
replaceBuilt files st = foldl one (st { stBuilt = new }, []) (S.toAscList (M.keysSet old `S.union` M.keysSet new))
  where
    old = stBuilt st
    openByFile = M.fromList [(collapse file, uri) | uri <- M.keys (stDocs st), Just file <- [uriToPath uri]]
    new = M.mapWithKey (\file items -> Built items (uriOf file)) files
    uriOf file = fromMaybe (maybe (pathToUri file) builtUri (M.lookup file old)) (M.lookup file openByFile)
    one (s, out) file = case M.lookup file openByFile of
      Just uri -> let (s', more) = publishDocument uri s in (s', out ++ more)
      Nothing ->
        let uri = uriOf file
            stale = [publish (builtUri b) Nothing [] | Just b <- [M.lookup file old], builtUri b /= uri]
        in (s, out ++ stale ++ [publish uri Nothing (closedItems s file)])

logMessage, showMessage :: Integer -> Text -> Value
logMessage = windowMessage "window/logMessage"
showMessage = windowMessage "window/showMessage"

-- MessageType: 1 error, 2 warning, 3 info
windowMessage :: Text -> Integer -> Text -> Value
windowMessage method level message = JObject
  [ ("jsonrpc", JString "2.0"), ("method", JString method)
  , ("params", JObject [("type", JInt level), ("message", JString message)]) ]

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
      analysis = analyseSource lint checkEmitOptions { eoPreprocessor = preprocessor } text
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
      SevWarning -> 2
      SevInfo -> 3))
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

-- | Give the server an event.  For input it processes the messages the
-- bytes complete, then analyses the documents those messages changed; for
-- the result of a build it publishes the diagnostics.  The result is what
-- to write, what to do about builds and, when the session is over, how.
step :: Config -> Session -> Event -> (Session, B.Builder, [Effect], Maybe Stop)
step cfg (Session st0 decoder) = \case
  Finished result ->
    -- the build may have written generated files the other language server waits for
    let (st, out) = finished result st0
        (st', more) = pumpProxy cfg [] st { stProxy = trigger (stProxy st) }
    in done st' decoder (out ++ more) Nothing
  HlsOutput generation bytes -> proxied (received (environment cfg st0) generation bytes (stProxy st0))
  HlsExited generation result -> proxied (exited (environment cfg st0) generation result (stProxy st0))
  Scanned scan -> proxied (scanned (environment cfg st0) scan (stProxy st0))
  Received input ->
    let (bodies, next) = feed input decoder
        go st out [] = case next of
          Left problem -> done st decoder (reverse out) (Just (Stop 1 (Just problem)))
          Right decoder' ->
            let (st', published) = flush cfg st
            in done st' decoder' (reverse out ++ published) Nothing
        go st out (body : rest) = case handleMessage cfg st body of
          (st', replies, Nothing) -> go st' (reverse replies ++ out) rest
          (st', replies, Just code) -> done st' decoder (reverse (reverse replies ++ out)) (Just (Stop code Nothing))
    in go st0 [] bodies
  where
    proxied result =
      let (st, out) = absorb st0 result
          (st', more) = pumpProxy cfg [] st
      in done st' decoder (out ++ more) Nothing
    done st decoder' out stop =
      ( Session st { stEffects = [] } decoder'
      , mconcat (map (frame . encode) out)
      , reverse (stEffects st)
      , stop )

-- | 'step' for input, for a caller that runs no builds.
feedInput :: Config -> Session -> BS.ByteString -> (Session, B.Builder, Maybe Stop)
feedInput cfg session input =
  let (session', out, _, stop) = step cfg session (Received input) in (session', out, stop)

-- | Run the server on two handles until @exit@ or the end of the input.
-- The exit code follows the protocol: 0 after @shutdown@ and @exit@, 1
-- otherwise.
serve :: Config -> Handle -> Handle -> IO ExitCode
serve cfg input output = do
  hSetBinaryMode input True
  hSetBinaryMode output True
  hSetBuffering input NoBuffering
  hSetBuffering output (BlockBuffering Nothing)
  events <- newChan
  runner <- newRunner (cfgDelay cfg) (writeChan events . Just . Finished)
  children <- newChildren (\generation bytes -> writeChan events (Just (HlsOutput generation bytes)))
                          (\generation result -> writeChan events (Just (HlsExited generation result)))
  pid <- either (\e -> const Nothing (e :: SomeException)) (Just . toInteger) <$> try getCurrentPid
  let cfg' = cfg { cfgProcessId = pid }
  -- the end of the input, or an error reading it, is an empty read
  void (forkIO (reader events))
  result <- try (loop cfg' events runner children newSession) `finally` (runnerCancel runner >> childKill children)
  case result of
    Right code -> pure code
    -- the client went away
    Left e -> hPutStrLn stderr ("curly-lsp: " ++ show (e :: IOException)) >> pure (ExitFailure 1)
  where
    loop cfg' events runner children session = do
      event <- readChan events
      case event of
        Nothing -> pure (ExitFailure 1)   -- end of input without `exit`
        Just e -> do
          let (session', out, effects, stop) = step cfg' session e
          B.hPutBuilder output out
          hFlush output
          forM_ effects $ \case
            StartBuild build -> runnerStart runner build
            CancelBuild -> runnerCancel runner
            StartHls process -> childStart children process
            HlsSend generation bytes -> childSend children generation bytes
            StopHls -> childStop children
            ScanProject scan -> void $ forkIO $ do
              found <- try (scanProject scan)
              writeChan events (Just (Scanned (either (\x -> const (Scan []) (x :: SomeException)) id found)))
          case stop of
            Nothing -> loop cfg' events runner children session'
            Just (Stop code problem) -> do
              mapM_ (\p -> hPutStrLn stderr ("curly-lsp: " ++ p)) problem
              pure (if code == 0 then ExitSuccess else ExitFailure code)

    reader events = do
      bytes <- either (\e -> const BS.empty (e :: SomeException)) id <$> try available
      if BS.null bytes
        then writeChan events Nothing
        else writeChan events (Just (Received bytes)) >> reader events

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
