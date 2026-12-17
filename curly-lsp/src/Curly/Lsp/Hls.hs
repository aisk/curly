-- |
-- Module      : Curly.Lsp.Hls
-- Description : haskell-language-server behind the curly documents of a project
--
-- curly knows nothing about types.  In a project with the generated-directory
-- layout the Haskell that GHC compiles is at hand, though, and so is a
-- language server for it.  This module is the pure part of a proxy: the
-- editor sees @.curly@ documents only, and behind each of them the server
-- keeps the generated Haskell as a document of a haskell-language-server
-- (HLS) child process.  "Curly.Lsp.Child" runs the process and
-- "Curly.Lsp.Server" connects the two sides.
--
-- What the proxy relies on:
--
-- * The Haskell given to HLS has no @LINE@ and @COLUMN@ pragmas: HLS looks
--   into the text of a document at the positions GHC gave it, and several of
--   its features do nothing where the two disagree.  "Curly.Lsp.SourceMap"
--   converts every position, in both directions, also those in messages.
-- * All curly modules of the project are opened in HLS, not only those open
--   in the editor, so that a result in another module is in terms of text
--   the proxy has translated.
-- * A document is given to HLS again after every change that still
--   translates.  While the text has syntax errors HLS keeps the last
--   translation.
--
-- Nothing that would edit a document is passed on in either direction: an
-- edit of HLS is an edit of the generated file.  Completion items are reduced to the text they insert.
--
-- Completion is the one request that is also answered for a text that does
-- not translate, which is what a text is most of the time while it is being
-- typed.  HLS then gets a /probe/ ("Curly.Lsp.Probe"): the last translation
-- with the word at the cursor in it, at a place of the kind the cursor is
-- at.  The translation is put back when the answer is there, or earlier if
-- the document changes or another completion is asked for.  What the probe
-- makes HLS say about the text is not shown.  The local names around the
-- cursor, which HLS cannot know then, come from the syntax tree
-- ("Curly.Lsp.Complete") and are put in front of its items.
--
-- The proxy has identifiers of its own for the requests it sends to HLS, and
-- the requests of HLS to its client are answered here (configuration,
-- capability registration, edits) or sent on under a new identifier
-- (progress), so the three sets of identifiers never meet.
module Curly.Lsp.Hls
  ( -- * Settings
    HlsSettings (..)
  , defaultHlsSettings
  , updateHlsSettings
  , hlsLayout
    -- * The proxy
  , Client (..)
  , clientOf
  , Env (..)
  , Proxy
  , newProxy
  , Status (..)
  , proxyStatus
  , proxyGeneration
  , Action (..)
  , HlsStart (..)
  , trigger
  , pump
  , scanned
  , received
  , exited
  , Method (..)
  , forwardable
  , forward
  , cancel
  , progressCancel
  , saved
  , reconfigure
  , stopProxy
  , proxyItems
  , proxyFiles
  ) where

import qualified Data.ByteString as BS
import Data.Char (isDigit)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Diagnostic (isError)
import Curly.Emit
import Curly.Ghc.Hint
import Curly.Ghc.Output
import Curly.Ghc.Rewrite
import Curly.Json
import Curly.Lsp.Build (FileItems (..), Item (..))
import Curly.Lsp.Complete
import Curly.Lsp.Framing
import Curly.Lsp.Position
import Curly.Lsp.Probe
import Curly.Lsp.Project
import Curly.Lsp.SourceMap
import Curly.Lsp.Uri
import Curly.Ghc.Locate (collapse)
import Curly.Parser

-- ---------------------------------------------------------------------------
-- Settings

-- | What the client configures under @curly.hls@, and the settings it has
-- for HLS itself.
data HlsSettings = HlsSettings
  { hlsEnable     :: !Bool     -- ^ off unless the client or the command line switches it on
  , hlsPath       :: !Text     -- ^ the program: a name on the PATH or a path
  , hlsArguments  :: [Text]    -- ^ arguments after @--lsp@
  , hlsOutDir     :: !Text     -- ^ the output directory of @curly build@, relative to the package
  , hlsSourceDirs :: [Text]    -- ^ its source directories
  , hlsHaskell    :: !Value
    -- ^ the member @haskell@ of the client's settings, which is what HLS
    -- asks its client for; 'JNull' if the client sent none
  } deriving (Eq, Show)

defaultHlsSettings :: HlsSettings
defaultHlsSettings = HlsSettings False "haskell-language-server-wrapper" [] "gen" ["src"] JNull

-- | Apply a settings object: @{ "hls": { "enable": true, "path": "...",
-- "arguments": [...], "outDir": "gen", "sourceDirs": ["src"] } }@, alone or
-- as the member @curly@ of a larger object, and next to it the member
-- @haskell@.  Members that are absent or of the wrong type change nothing.
updateHlsSettings :: Value -> HlsSettings -> HlsSettings
updateHlsSettings v s0 = case field "hls" section of
  Just section' -> s
    { hlsEnable = case field "enable" section' of
        Just (JBool b) -> b
        _ -> hlsEnable s
    , hlsPath = fromMaybe (hlsPath s) (nonEmpty (field "path" section'))
    , hlsArguments = fromMaybe (hlsArguments s) (field "arguments" section' >>= texts)
    , hlsOutDir = fromMaybe (hlsOutDir s) (nonEmpty (field "outDir" section'))
    , hlsSourceDirs = case field "sourceDirs" section' >>= texts of
        Just dirs | not (null dirs) -> dirs
        _ -> hlsSourceDirs s
    }
  Nothing -> s
  where
    section = fromMaybe v (field "curly" v)
    s = case field "haskell" v of
      Just h@(JObject _) -> s0 { hlsHaskell = h }
      _ -> s0
    nonEmpty x = case x of
      Just (JString t) | not (T.null (T.strip t)) -> Just t
      _ -> Nothing
    texts x = case x of
      JArray items | all (isJust . asText) items -> Just (mapMaybe asText items)
      _ -> Nothing

hlsLayout :: HlsSettings -> Layout
hlsLayout s = Layout (T.unpack (hlsOutDir s)) (map T.unpack (hlsSourceDirs s))

-- ---------------------------------------------------------------------------
-- State

-- | What the editor said it can do, as far as HLS is told about it.
data Client = Client
  { clProgress    :: !Bool            -- ^ @window.workDoneProgress@
  , clHoverFormat :: !(Maybe Value)   -- ^ @textDocument.hover.contentFormat@
  , clDocFormat   :: !(Maybe Value)   -- ^ @textDocument.completion.completionItem.documentationFormat@
  } deriving (Eq, Show)

-- | From the parameters of the editor's @initialize@.
clientOf :: Value -> Client
clientOf ps = Client
  { clProgress = path ["capabilities", "window", "workDoneProgress"] ps == Just (JBool True)
  , clHoverFormat = path ["capabilities", "textDocument", "hover", "contentFormat"] ps
  , clDocFormat = path ["capabilities", "textDocument", "completion", "completionItem", "documentationFormat"] ps
  }

-- | What the server knows when it calls the proxy.
data Env = Env
  { envEncoding   :: !Encoding            -- ^ of the positions exchanged with the editor
  , envRaw        :: !Bool                -- ^ leave GHC's messages as they are
  , envRoot       :: !(Maybe FilePath)    -- ^ the workspace root
  , envSettings   :: !HlsSettings
  , envClient     :: !Client
  , envOpen       :: FilePath -> Maybe Text
    -- ^ the text of a curly document that is open in the editor, by path
  , envBackoff    :: !Int
    -- ^ microseconds before the first restart; every further one waits four times as long
  , envProcessId  :: !(Maybe Integer)     -- ^ of this server, for HLS to watch
  }

data Status
  = Idle       -- ^ no process; one is started when there is a reason and something to start it for
  | Launching   -- ^ the process was asked for and has not answered @initialize@
  | Ready
  | Off        -- ^ the program cannot be started or keeps failing; until the settings change
  deriving (Eq, Show)

-- | The Haskell document HLS has for a module.
data Sent = Sent
  { sVersion :: !Integer
  , sSource  :: !Text          -- ^ the curly text it was translated from
  , sOverloaded :: !Bool
  , sHaskell :: !Text
  , sLines   :: M.Map Int Text -- ^ the lines of the source, from 0
  , sParsed  :: ParseResult
  , sMap     :: SourceMap
  , sAnchors :: Anchors        -- ^ where a probe can put its word
  , sProbe   :: !(Maybe Integer)
    -- ^ the completion request for which HLS has a probe in the place of the text
  }

data Unit = Unit
  { uOutput :: !FilePath
  , uExists :: !Bool
  , uDisk   :: !(Maybe Text)       -- ^ the source as it was on disk at the last scan
  , uOverloaded :: !Bool           -- ^ the setting of its curly.toml
  , uSent   :: !(Maybe Sent)
  , uItems  :: !(Maybe FileItems)  -- ^ the diagnostics HLS published for the generated file
  }

data Kind = KInitialize | KShutdown | KHover | KLocations | KCompletion | KResolve
  deriving (Eq, Show)

data Pending = Pending
  { pdKind   :: !Kind
  , pdClient :: !Value   -- ^ the identifier the editor gave the request
  , pdFile   :: !(Maybe FilePath)   -- ^ the curly file it asks about
  , pdSite   :: !(Maybe (Site, Bool))
    -- ^ of a completion: where the cursor is, and whether a probe was asked
  }

data Proxy = Proxy
  { pxStatus     :: !Status
  , pxGeneration :: !Int                       -- ^ of the process asked for last
  , pxDecoder    :: !Decoder
  , pxNextId     :: !Integer
  , pxPending    :: !(M.Map Integer Pending)
  , pxUnits      :: !(M.Map FilePath Unit)     -- ^ by source
  , pxByOutput   :: !(M.Map FilePath FilePath) -- ^ from generated file to source
  , pxTrigger    :: !Bool                      -- ^ something happened that calls for a look at the project
  , pxScanning   :: !Bool
  , pxFailures   :: !Int                       -- ^ processes that ended without having been of use
  , pxTold       :: !Bool                      -- ^ the user was shown that HLS failed
  , pxNoted      :: !(S.Set FilePath)          -- ^ sources whose missing generated file was mentioned
  , pxTokens     :: !(M.Map Text (Value, Bool)) -- ^ progress tokens: ours to that of HLS, and whether it began
  , pxResolve    :: !Bool                      -- ^ HLS resolves completion items
  }

newProxy :: Proxy
newProxy = Proxy Idle 0 newDecoder 1 M.empty M.empty M.empty False False 0 False S.empty M.empty False

proxyStatus :: Proxy -> Status
proxyStatus = pxStatus

proxyGeneration :: Proxy -> Int
proxyGeneration = pxGeneration

-- | What the proxy wants done.
data Action
  = ToClient Value      -- ^ a message for the editor
  | ToHls Int Value     -- ^ a message for the process of a generation
  | Start HlsStart      -- ^ start a process, in the place of any other
  | Halt                -- ^ end the process: it was told to shut down, or it is of no use
  | ScanFor ScanRequest -- ^ look at the project and come back with 'scanned'
  | Refresh FilePath    -- ^ the diagnostics of this curly file changed
  deriving (Eq, Show)

data HlsStart = HlsStart
  { startGeneration :: !Int
  , startProgram    :: !FilePath
  , startArguments  :: [String]
  , startDirectory  :: !FilePath
  , startDelay      :: !Int        -- ^ microseconds to wait first
  } deriving (Eq, Show)

-- | The diagnostics of HLS for a curly file, with the text they belong to.
proxyItems :: Proxy -> FilePath -> Maybe FileItems
proxyItems px file = M.lookup file (pxUnits px) >>= uItems

-- | The curly files HLS has diagnostics for.
proxyFiles :: Proxy -> [FilePath]
proxyFiles px = [f | (f, u) <- M.toList (pxUnits px), isJust (uItems u)]

-- ---------------------------------------------------------------------------
-- Launching and keeping the documents up to date

-- | Note that the project should be looked at: a curly document was opened
-- or saved, a build ended, the settings changed.
trigger :: Proxy -> Proxy
trigger px = px { pxTrigger = True }

-- | To be called after every event.  It gives HLS the new text of the
-- documents that changed and asks for a scan of the project if one is due.
pump :: Env -> [FilePath] -> Proxy -> (Proxy, [Action])
pump env changed px0
  | not (hlsEnable (envSettings env)) = (px0 { pxTrigger = False }, [])
  | otherwise =
      let (px1, synced) = if pxStatus px0 == Ready then foldl syncOne (px0, []) changed else (px0, [])
          -- a completion that waits for an answer was asked about another text
          syncOne (pxA, out0) file = let (px, settled) = settle file pxA; out = out0 ++ settled in case M.lookup file (pxUnits px) of
            Just unit -> let (unit', more) = sync env (pxGeneration px) file unit
                         in (px { pxUnits = M.insert file unit' (pxUnits px) }, out ++ more)
            -- a document the last scan did not see
            Nothing -> (px { pxTrigger = True }, out)
      in case envRoot env of
           Just root | pxTrigger px1, not (pxScanning px1), pxStatus px1 `elem` [Idle, Ready] ->
             ( px1 { pxTrigger = False, pxScanning = True }
             , synced ++ [ScanFor (ScanRequest root (hlsLayout (envSettings env)))] )
           -- during a scan or a start the trigger waits
           _ -> (px1 { pxTrigger = pxTrigger px1 && isJust (envRoot env) && pxStatus px1 /= Off }, synced)

-- | The project was looked at.
scanned :: Env -> Scan -> Proxy -> (Proxy, [Action])
scanned env (Scan modules) px0
  | not (hlsEnable (envSettings env)) = (px0 { pxScanning = False }, [])
  | otherwise = case pxStatus px of
      Idle
        | any wanted (M.toList found) -> start env px { pxNoted = noted }
        | otherwise -> (px { pxNoted = noted }, notes)
      Ready -> let (px', out) = syncAll env px { pxNoted = noted } in (px', closed ++ out ++ notes)
      _ -> (px, [])
  where
    old = pxUnits px0
    found = M.fromList
      [ (modSource m, Unit (modOutput m) (modExists m) (modText m) (modOverloadedStrings m) (kept >>= uSent) (kept >>= uItems))
      | m <- modules
      , let kept = case M.lookup (modSource m) old of
              Just u | uOutput u == modOutput m, modExists m -> Just u
              _ -> Nothing ]
    -- documents of HLS whose module is gone, moved or lost its generated file
    dropped = [(file, u) | (file, u) <- M.toList old, maybe True (\n -> isNothing (uSent n) && isJust (uSent u)) (M.lookup file found)]
    closed = concat
      [ [hls px0 (didClose (uOutput u)) | isJust (uSent u), pxStatus px0 == Ready] ++ [Refresh file | isJust (uItems u)]
      | (file, u) <- dropped ]
    px = px0 { pxUnits = found, pxByOutput = M.fromList [(uOutput u, file) | (file, u) <- M.toList found], pxScanning = False }
    -- a reason to run HLS: a document of the editor that HLS can load
    wanted (file, u) = uExists u && isJust (envOpen env file)
    missing = [(file, u) | (file, u) <- M.toList found, not (uExists u), isJust (envOpen env file), not (S.member file (pxNoted px0))]
    noted = pxNoted px0 `S.union` S.fromList (map fst missing)
    notes =
      [ ToClient (showMessage 2 (T.concat
          [ "curly-lsp: ", T.pack file, " has no generated file ", T.pack (uOutput u)
          , ", so haskell-language-server cannot load it. Run `curly build`, and list the module in the cabal file." ]))
      | (file, u) <- missing ]

-- Ask for a process and send it @initialize@.
start :: Env -> Proxy -> (Proxy, [Action])
start env px = case envRoot env of
  Nothing -> (px, [])
  Just root ->
    let generation = pxGeneration px + 1
        settings = envSettings env
        delay = if pxFailures px == 0 then 0 else envBackoff env * 4 ^ (pxFailures px - 1)
        px' = px { pxStatus = Launching, pxGeneration = generation, pxDecoder = newDecoder
                 , pxNextId = 2, pxPending = M.singleton 1 (Pending KInitialize JNull Nothing Nothing), pxTokens = M.empty }
    in ( px'
       , [ Start (HlsStart generation (T.unpack (hlsPath settings)) ("--lsp" : map T.unpack (hlsArguments settings)) root delay)
         , ToHls generation (request 1 "initialize" (initializeParams env root)) ] )

initializeParams :: Env -> FilePath -> Value
initializeParams env root = JObject
  [ ("processId", maybe JNull JInt (envProcessId env))
  , ("clientInfo", JObject [("name", JString "curly-lsp")])
  , ("rootUri", JString (pathToUri root))
  , ("rootPath", JString (T.pack root))
  , ("workspaceFolders", JArray [JObject [("uri", JString (pathToUri root)), ("name", JString (T.pack root))]])
  , ("initializationOptions", JObject [("haskell", haskellSettings env)])
  , ("capabilities", JObject
      [ ("general", JObject [("positionEncodings", JArray [JString "utf-16"])])
      , ("window", JObject [("workDoneProgress", JBool (clProgress client))])
      , ("workspace", JObject [("configuration", JBool True), ("applyEdit", JBool False)])
      , ("textDocument", JObject
          [ ("synchronization", JObject [("didSave", JBool True)])
          , ("publishDiagnostics", JObject
              [ ("relatedInformation", JBool False)
              , ("tagSupport", JObject [("valueSet", JArray [JInt 1, JInt 2])])
              , ("codeDescriptionSupport", JBool True) ])
          , ("hover", JObject [("contentFormat", f) | Just f <- [clHoverFormat client]])
          , ("definition", JObject [("linkSupport", JBool False)])
          , ("references", JObject [])
          , ("completion", JObject
              [ ("completionItem", JObject
                  (("snippetSupport", JBool False) : [("documentationFormat", f) | Just f <- [clDocFormat client]])) ])
          ])
      ])
  ]
  where client = envClient env

-- | The settings HLS gets: those of the client, and below them the two
-- plugins switched off that judge the style of the generated text.
haskellSettings :: Env -> Value
haskellSettings env = overlay defaults (hlsHaskell (envSettings env))
  where
    off = JObject [("globalOn", JBool False)]
    defaults = JObject [("plugin", JObject [("hlint", off), ("stan", off)])]
    overlay (JObject base) (JObject over) =
      JObject ([(k, maybe v (overlay v) (lookup k over)) | (k, v) <- base] ++ [kv | kv@(k, _) <- over, isNothing (lookup k base)])
    overlay base JNull = base
    overlay _ over = over

-- Bring one module of HLS up to date with its source.
sync :: Env -> Int -> FilePath -> Unit -> (Unit, [Action])
sync env generation file unit
  | not (uExists unit) = (unit, [])
  | otherwise = case maybe (uDisk unit) Just (envOpen env file) of
      Nothing -> (unit, [])
      Just text
        | Just sent <- uSent unit, sSource sent == text, sOverloaded sent == uOverloaded unit -> (unit, [])
        | otherwise -> case translate (uOverloaded unit) (uOutput unit) text of
            -- syntax errors: HLS keeps the last text that was translated
            Nothing -> (unit, [])
            Just (marked, parsed) ->
              let positions = sourceMap text marked
                  haskell = plainText positions
                  new version = Sent version text (uOverloaded unit) haskell (M.fromDistinctAscList (zip [0 ..] (documentLines text))) parsed
                                     positions (anchors (generatedLexOptions haskell) haskell) Nothing
              in case uSent unit of
                   Nothing -> (unit { uSent = Just (new 1) }, [ToHls generation (didOpen (uOutput unit) haskell)])
                   Just sent
                     | sHaskell sent == haskell -> (unit { uSent = Just (new (sVersion sent)) }, [])
                     | otherwise ->
                         ( unit { uSent = Just (new (sVersion sent + 1)) }
                         , [ToHls generation (didChange (uOutput unit) (sVersion sent + 1) haskell)] )

syncAll :: Env -> Proxy -> (Proxy, [Action])
syncAll env px0 = (px { pxUnits = M.fromList [(f, u) | (f, (u, _)) <- results] }, settled ++ concatMap (snd . snd) results)
  where
    (px, settled) = foldl (\(p, out) f -> let (p', more) = settle f p in (p', out ++ more)) (px0, []) (M.keys (pxUnits px0))
    results = [(f, sync env (pxGeneration px) f u) | (f, u) <- M.toList (pxUnits px)]

-- Put the translation back where HLS has a probe, without waiting for the
-- answer: the editor gets curly's own names for the completion it asked
-- for, and HLS is told that its answer is not wanted.
settle :: FilePath -> Proxy -> (Proxy, [Action])
settle file px = case M.lookup file (pxUnits px) >>= uSent >>= sProbe of
  Nothing -> (px, [])
  Just n ->
    let (px', restored) = restore n file px
    in ( px' { pxPending = M.delete n (pxPending px') }
       , [ a | Just p <- [M.lookup n (pxPending px)]
             , a <- [ ToClient (response (pdClient p) (maybe JNull (ownAnswer True . fst) (pdSite p)))
                    , hls px (notify "$/cancelRequest" (JObject [("id", JInt n)])) ] ]
         ++ restored )

-- Put the translation back if HLS has the probe of this request.
restore :: Integer -> FilePath -> Proxy -> (Proxy, [Action])
restore n file px = case M.lookup file (pxUnits px) of
  Just unit | Just sent <- uSent unit, sProbe sent == Just n ->
    let version = sVersion sent + 1
    in ( px { pxUnits = M.insert file unit { uSent = Just sent { sVersion = version, sProbe = Nothing } } (pxUnits px) }
       , [hls px (didChange (uOutput unit) version (sHaskell sent))] )
  _ -> (px, [])

-- The Haskell of a source, with position pragmas; 'Nothing' if the source
-- does not translate.
translate :: Bool -> FilePath -> Text -> Maybe (Text, ParseResult)
translate overloaded output text
  | any isError (parseDiagnostics parsed) = Nothing
  | otherwise = case emitModule options parsed of
      Right result -> Just (erText result, parsed)
      Left _ -> Nothing
  where
    parsed = parseModule text
    options = (defaultEmitOptions (T.pack output)) { eoOverloadedStrings = overloaded }

-- | A curly document was saved: HLS brings its index of references up to
-- date when a document is saved.
saved :: FilePath -> Proxy -> [Action]
saved file px = case M.lookup file (pxUnits px) of
  Just unit | pxStatus px == Ready, isJust (uSent unit) ->
    [hls px (notify "textDocument/didSave" (JObject [("textDocument", JObject [("uri", JString (pathToUri (uOutput unit)))])]))]
  _ -> []

-- | The settings changed from the first to the second: the process is
-- replaced if they name another program or project, ended if the proxy was
-- switched off, and told if only its own settings changed.
reconfigure :: HlsSettings -> Env -> Proxy -> (Proxy, [Action])
reconfigure old env px
  | new == old = (px, [])
  | new { hlsHaskell = JNull } == old { hlsHaskell = JNull } =
      ( px
      , [ hls px (notify "workspace/didChangeConfiguration" (JObject [("settings", JObject [("haskell", haskellSettings env)])]))
        | pxStatus px == Ready ] )
  | otherwise =
      let (px', out) = reset env px
      in ( px' { pxStatus = Idle, pxFailures = 0, pxTold = False, pxNoted = S.empty, pxTrigger = hlsEnable new }
         , [a | pxStatus px `elem` [Launching, Ready], a <- goodbye px ++ [Halt]] ++ out )
  where new = envSettings env

-- | The session with the editor ends.
stopProxy :: Env -> Proxy -> (Proxy, [Action])
stopProxy env px =
  let (px', out) = reset env px
  in (px' { pxStatus = Off, pxTrigger = False }, [a | pxStatus px `elem` [Launching, Ready], a <- goodbye px ++ [Halt]] ++ out)

-- The polite end of a session with HLS.
goodbye :: Proxy -> [Action]
goodbye px = [hls px (request (pxNextId px) "shutdown" JNull), hls px (notify "exit" JNull)]

-- A message for the process of the current generation.
hls :: Proxy -> Value -> Action
hls px = ToHls (pxGeneration px)

-- Forget the process: answer what the editor still waits for, end the
-- progress reports that began, and take back the diagnostics.  The process
-- of this generation is not listened to any more.
reset :: Env -> Proxy -> (Proxy, [Action])
reset _ px =
  ( px { pxGeneration = pxGeneration px + 1, pxDecoder = newDecoder, pxPending = M.empty, pxTokens = M.empty
       , pxUnits = M.map (\u -> u { uSent = Nothing, uItems = Nothing }) (pxUnits px), pxResolve = False }
  , [ ToClient (response (pdClient p) (maybe JNull (ownAnswer True . fst) (pdSite p)))
    | p <- M.elems (pxPending px), pdKind p `notElem` [KInitialize, KShutdown] ]
    ++ [ ToClient (notify "$/progress" (JObject [("token", JString token), ("value", JObject [("kind", JString "end")])]))
       | (token, (_, True)) <- M.toList (pxTokens px) ]
    ++ [Refresh file | (file, u) <- M.toList (pxUnits px), isJust (uItems u)] )

-- | The process of a generation ended: with an exit code, or without ever
-- having run.  It is started again after a while, a few times.
exited :: Env -> Int -> Either Text Int -> Proxy -> (Proxy, [Action])
exited env generation result px
  | generation /= pxGeneration px || pxStatus px `notElem` [Launching, Ready] = (px, [])
  | otherwise =
      let (px', out) = reset env px
          failures = pxFailures px + 1
          program = hlsPath (envSettings env)
          (status, text) = case result of
            Left problem ->
              (Off, T.concat [ "curly-lsp: ", program, " could not be started (", problem
                             , "). Hover, completion and go to definition are off; curly's own diagnostics are not affected." ])
            Right code
              | failures > maxFailures ->
                  (Off, T.concat [ "curly-lsp: ", program, " ended again (exit code ", T.pack (show code)
                                 , ") and is not started any more. Hover, completion and go to definition are off." ])
              | otherwise ->
                  (Idle, T.concat [ "curly-lsp: ", program, " ended unexpectedly (exit code ", T.pack (show code)
                                  , "); it is started again." ])
          -- a window for the first failure and for the last word, the log for the rest
          tell = if not (pxTold px) || (status == Off && isRight result) then showMessage 2 text else logMessage 2 text
      in ( px' { pxStatus = status, pxFailures = failures, pxTold = True, pxTrigger = status == Idle }
         , out ++ [ToClient tell] )
  where
    isRight = either (const False) (const True)

-- | How often a process that ended without having been of use is replaced.
maxFailures :: Int
maxFailures = 3

-- ---------------------------------------------------------------------------
-- Requests of the editor

data Method = Hover | Definition | References | Completion | Resolve
  deriving (Eq, Show)

forwardable :: Text -> Maybe Method
forwardable = \case
  "textDocument/hover" -> Just Hover
  "textDocument/definition" -> Just Definition
  "textDocument/references" -> Just References
  "textDocument/completion" -> Just Completion
  "completionItem/resolve" -> Just Resolve
  _ -> Nothing

-- | Pass a request of the editor on.  The result is 'Nothing' if HLS is not
-- running or does not have the document; the request is then the server's
-- to answer.
forward :: Env -> Method -> Value -> Value -> Proxy -> Maybe (Proxy, [Action])
forward env method ident ps px
  | pxStatus px /= Ready = Nothing
  | method == Resolve =
      if pxResolve px && isJust (field "data" ps) then Just (ask px Nothing KResolve "completionItem/resolve" ps) else Nothing
  | otherwise = do
      file <- source
      unit <- M.lookup file (pxUnits px)
      sent <- uSent unit
      line <- fromInteger <$> (path ["position", "line"] ps >>= asInteger)
      character <- fromInteger <$> (path ["position", "character"] ps >>= asInteger)
      let current = envOpen env file
          text = fromMaybe (sSource sent) current
          lineText = fromMaybe "" (listToMaybe (drop line (documentLines text)))
          column = characterToColumn (envEncoding env) lineText character
          document = ("textDocument", JObject [("uri", JString (pathToUri (uOutput unit)))])
          site = siteAt text (positionToOffset (envEncoding env) (lineIndex text) (line, character))
          -- HLS answers nothing behind a dot that is not the dot of a qualified name
          context = [("context", c) | Just c <- [field "context" ps], method /= Completion || siteMode site /= Field]
          -- where a word is completed HLS looks at the text
          (l', c') = toGenerated (if method == Completion then Utf16 else Utf32) (sMap sent) (line + 1, column)
          at l c = ("position", JObject [("line", JInt (toInteger l)), ("character", JInt (toInteger c))])
          mapped = at l' c'
      pure $ case method of
        Hover -> ask px Nothing KHover "textDocument/hover" (JObject [document, mapped])
        Definition -> ask px Nothing KLocations "textDocument/definition" (JObject [document, mapped])
        References -> ask px Nothing KLocations "textDocument/references" (JObject ([document, mapped] ++ context))
        _ -> case askFor site of
          -- nothing that HLS could add
          Nothing -> (px, [ToClient (response ident (ownAnswer False site))])
          Just (wanted, word)
            | text == sSource sent ->
                ask px (Just (site, False)) KCompletion "textDocument/completion" (JObject ([document, mapped] ++ context))
            -- the text has changed and does not translate: HLS has another
            -- one, and is asked about the word alone
            | otherwise ->
                let (px1, settled) = settle file px
                    found = case probe (sAnchors sent) (sHaskell sent) wanted word of
                      Nothing | wanted `elem` [AtValue, AtType] -> probe (sAnchors sent) (sHaskell sent) AtNothing word
                      other -> other
                in case (found, M.lookup file (pxUnits px1), M.lookup file (pxUnits px1) >>= uSent) of
                     (Just (probed, (pl, pc)), Just unit1, Just sent1) ->
                       let version = sVersion sent1 + 1
                           sent2 = sent1 { sVersion = version, sProbe = Just (pxNextId px1) }
                           px2 = px1 { pxUnits = M.insert file unit1 { uSent = Just sent2 } (pxUnits px1) }
                           (px3, asked) = ask px2 (Just (site, True)) KCompletion "textDocument/completion"
                                              (JObject ([document, at pl pc] ++ context))
                       in (px3, settled ++ [hls px1 (didChange (uOutput unit1) version probed)] ++ asked)
                     _ -> (px1, settled ++ [ToClient (response ident (ownAnswer True site))])
  where
    ask p site kind name params =
      ( p { pxNextId = pxNextId p + 1, pxPending = M.insert (pxNextId p) (Pending kind ident source site) (pxPending p) }
      , [hls p (request (pxNextId p) name params)] )
    source = collapse <$> (path ["textDocument", "uri"] ps >>= asText >>= uriToPath)

-- | The editor cancels a request.
cancel :: Value -> Proxy -> [Action]
cancel ident px =
  [ hls px (notify "$/cancelRequest" (JObject [("id", JInt n)]))
  | (n, p) <- M.toList (pxPending px), pdClient p == ident, pdKind p `notElem` [KInitialize, KShutdown] ]

-- | The editor cancels the work behind a progress report.
progressCancel :: Value -> Proxy -> [Action]
progressCancel token px = case token of
  JString t | Just (original, _) <- M.lookup t (pxTokens px) ->
    [hls px (notify "window/workDoneProgress/cancel" (JObject [("token", original)]))]
  _ -> []

-- ---------------------------------------------------------------------------
-- Messages of HLS

-- | Bytes from the process of a generation.
received :: Env -> Int -> BS.ByteString -> Proxy -> (Proxy, [Action])
received env generation bytes px
  | generation /= pxGeneration px || pxStatus px `notElem` [Launching, Ready] = (px, [])
  | otherwise =
      let (bodies, next) = feed bytes (pxDecoder px)
          (px1, out) = foldl one (px, []) bodies
          one (p, acc) body
            -- a message ended the session
            | pxGeneration p /= generation = (p, acc)
            | otherwise = case decode body of
                Right message -> let (p', more) = message1 env message p in (p', acc ++ more)
                Left _ -> (p, acc)
      in case next of
           Right decoder | pxGeneration px1 == generation -> (px1 { pxDecoder = decoder }, out)
                         | otherwise -> (px1, out)
           -- not the protocol: there is no way to find the next message
           Left _ -> let (px2, more) = exited env generation (Right 1) px1 in (px2, out ++ [Halt] ++ more)

message1 :: Env -> Value -> Proxy -> (Proxy, [Action])
message1 env message px = case (field "method" message >>= asText, field "id" message) of
  (Just method, Just ident) -> serverRequest env method ident params px
  (Just method, Nothing) -> serverNotification env method params px
  (Nothing, Just (JInt n)) | Just pending <- M.lookup n (pxPending px) ->
    -- the answer to a probe: HLS gets the translation back
    let (px', restored) = maybe (px, []) (\file -> restore n file px) (pdFile pending)
        (px'', out) = answered env pending message px' { pxPending = M.delete n (pxPending px') }
    in (px'', restored ++ out)
  _ -> (px, [])
  where params = fromMaybe JNull (field "params" message)

-- A request of HLS to its client.  None of them reaches the editor as it
-- is; what the editor is asked has an identifier of this server.
serverRequest :: Env -> Text -> Value -> Value -> Proxy -> (Proxy, [Action])
serverRequest env method ident params px = case method of
  "workspace/configuration" ->
    let items = fromMaybe [] (field "items" params >>= asArray)
        answer asked = if field "section" asked == Just (JString "haskell") then haskellSettings env else JNull
    in (px, [reply (JArray (map answer items))])
  "window/workDoneProgress/create"
    | clProgress (envClient env), Just original <- field "token" params ->
        let token = progressToken px original
        in ( px { pxNextId = pxNextId px + 1, pxTokens = M.insert token (original, False) (pxTokens px) }
           , [ reply JNull
             , ToClient (request' (JString ("curly-lsp:" <> T.pack (show (pxNextId px)))) "window/workDoneProgress/create"
                                  (JObject [("token", JString token)])) ] )
    | otherwise -> (px, [reply JNull])
  -- an edit of the generated file is not an edit of the source
  "workspace/applyEdit" -> (px, [reply (JObject [("applied", JBool False), ("failureReason", JString "curly-lsp passes no edits on")])])
  -- accepted and not acted on: nothing is watched or refreshed for HLS
  _ | method `elem` [ "client/registerCapability", "client/unregisterCapability", "window/showMessageRequest"
                    , "window/showDocument", "workspace/workspaceFolders" ]
      || "/refresh" `T.isSuffixOf` method -> (px, [reply JNull])
  _ -> (px, [hls px (JObject [ ("jsonrpc", JString "2.0"), ("id", ident)
                            , ("error", JObject [("code", JInt (-32601)), ("message", JString ("method not found: " <> method))]) ])])
  where reply = hls px . response ident

-- The token the editor sees for a progress report of HLS.
progressToken :: Proxy -> Value -> Text
progressToken px original = T.concat ["curly-lsp/hls/", T.pack (show (pxGeneration px)), "/", rendered]
  where rendered = case original of
          JString t -> t
          JInt n -> T.pack (show n)
          _ -> T.pack (show (pxNextId px))

serverNotification :: Env -> Text -> Value -> Proxy -> (Proxy, [Action])
serverNotification env method params px = case method of
  "textDocument/publishDiagnostics" -> fromMaybe (px, []) $ do
    -- a URI that is not an absolute path, or not a generated file of the
    -- project, has nothing to do with a document of the editor
    file <- field "uri" params >>= asText >>= localFile
    source <- M.lookup file (pxByOutput px)
    unit <- M.lookup source (pxUnits px)
    sent <- uSent unit
    diagnostics <- field "diagnostics" params >>= asArray
    -- what HLS says about a probe is about no text the user has
    if any (maybe False probeDiagnostic . (\d -> field "message" d >>= asText)) diagnostics then Nothing else Just ()
    let items = FileItems (sSource sent) (mapMaybe (item env px sent source) diagnostics)
    pure ( px { pxUnits = M.insert source unit { uItems = Just items } (pxUnits px), pxFailures = 0 }
         , [Refresh source | Just items /= uItems unit] )
  "$/progress"
    | Just original <- field "token" params, Just value <- field "value" params ->
        case [t | (t, (o, _)) <- M.toList (pxTokens px), o == original] of
          (token : _) ->
            let kind = field "kind" value
                tokens | kind == Just (JString "end") = M.delete token (pxTokens px)
                       | kind == Just (JString "begin") = M.insert token (original, True) (pxTokens px)
                       | otherwise = pxTokens px
            in (px { pxTokens = tokens }, [ToClient (notify "$/progress" (JObject [("token", JString token), ("value", value)]))])
          [] -> (px, [])
  _ | method `elem` ["window/logMessage", "window/showMessage"]
    , Just level <- field "type" params >>= asInteger, Just text <- field "message" params >>= asText ->
        (px, [ToClient (windowMessage method level ("haskell-language-server: " <> paths px text))])
  _ -> (px, [])

-- One diagnostic of HLS for the text a generated file was translated from.
item :: Env -> Proxy -> Sent -> FilePath -> Value -> Maybe Item
item env px sent source d = do
  (first, final) <- rangeToSource (sMap sent) <$> (field "range" d >>= rangeOf)
  message <- field "message" d >>= asText
  let severity = fromMaybe 1 (field "severity" d >>= asInteger)
      code = field "code" d
      number = case code of
        Just (JString c) | Just (n, "") <- T.stripPrefix "GHC-" c >>= digits -> Just n
        _ -> Nothing
      ghc = GhcDiagnostic
        { ghcFile = source, ghcStart = oneBased first, ghcEnd = Just (oneBased final), ghcOpenEnd = False
        , ghcSeverity = if severity == 1 then GhcError else GhcWarning, ghcCode = number, ghcFlags = []
        , ghcRule = Nothing, ghcMessage = message, ghcPackage = Nothing }
      hints = if envRaw env then [] else map renderHint (ghcHints (sParsed sent) ghc)
      text = paths px (if envRaw env then message else rewriteMessageAt (sParsed sent) (ghcStart ghc) message)
      (from, to) = toClient env sent (first, final)
  pure Item
    { itemStart = from
    , itemEnd = max from to
    , itemOwn = False
    , itemFields =
        [("severity", JInt severity)]
        ++ [("code", c) | Just c <- [code], c /= JNull]
        ++ [("codeDescription", c) | Just c@(JObject _) <- [field "codeDescription" d]]
        ++ [ ("source", JString (fromMaybe "haskell-language-server" (field "source" d >>= asText)))
           , ("message", JString (T.intercalate "\n\n" (text : hints))) ]
        ++ [("tags", t) | Just t@(JArray (_ : _)) <- [field "tags" d]]
    }
  where oneBased (l, c) = (l + 1, c)

-- The path of a URI that names a file of this machine.  HLS makes a URI
-- with a host out of a relative path (@file:\/\/src\/Foo.curly@); that is
-- no file.
localFile :: Text -> Maybe FilePath
localFile uri
  | "file:///" `T.isPrefixOf` uri = collapse <$> uriToPath uri
  | otherwise = Nothing

-- A range of HLS: lines from 0 and GHC's columns less one.
rangeOf :: Value -> Maybe ((Int, Int), (Int, Int))
rangeOf r = (,) <$> (field "start" r >>= position) <*> (field "end" r >>= position)
  where position p = (,) <$> (fromInteger <$> (field "line" p >>= asInteger)) <*> (fromInteger <$> (field "character" p >>= asInteger))

-- A range of the source (lines from 0, columns from 1) in the units of the
-- editor.
toClient :: Env -> Sent -> ((Int, Int), (Int, Int)) -> ((Int, Int), (Int, Int))
toClient env sent (s, e) = (one s, one e)
  where one (line, column) = (line, columnToCharacter (envEncoding env) (fromMaybe "" (M.lookup line (sLines sent))) column)

rangeJson :: ((Int, Int), (Int, Int)) -> Value
rangeJson (s, e) = JObject [("start", position s), ("end", position (max s e))]
  where position (l, c) = JObject [("line", JInt (toInteger l)), ("character", JInt (toInteger c))]

-- The generated files of the project in a text, as paths and as URIs,
-- replaced by their sources, and the places in them (@:5:3@, @:5:3-7@,
-- @:(5,3)-(6,2)@, @#L5@) by those in the source.
paths :: Proxy -> Text -> Text
paths px text = foldl one text (M.toList (pxByOutput px))
  where
    one t (output, source)
      | T.pack (takeName output) `T.isInfixOf` t =
          replaced (T.pack output) (T.pack source) message (replaced (pathToUri output) (pathToUri source) link t)
      | otherwise = t
      where
        positions = sMap <$> (M.lookup source (pxUnits px) >>= uSent)
        message rest = fromMaybe ("", rest) $ do
          sm <- positions
          (from, to, extent, more) <- place rest
          let ((l1, c1), (l2, c2)) = spanToSource sm (from, to)
              shownPlace
                | extent == Point = [":", number l1, ":", number c1]
                | l1 == l2 && c2 <= c1 + 1 = [":", number l1, ":", number c1]
                | l1 == l2 = [":", number l1, ":", number c1, "-", number (c2 - 1)]
                | otherwise = [":(", number l1, ",", number c1, ")-(", number l2, ",", number (c2 - 1), ")"]
          pure (T.concat shownPlace, more)
        link rest = fromMaybe ("", rest) $ do
          sm <- positions
          (l, more) <- T.stripPrefix "#L" rest >>= digits
          pure ("#L" <> number (fst (fst (spanToSource sm ((l, 1), (l, maxBound))))), more)
    number = T.pack . show
    takeName = reverse . takeWhile (/= '/') . reverse
    -- every occurrence of a name, with what is made of the text behind it
    replaced old new behind t = case T.breakOn old t of
      (_, found) | T.null found -> t
      (before, found) -> let (written, rest) = behind (T.drop (T.length old) found)
                         in T.concat [before, new, written, replaced old new behind rest]

-- | Whether GHC wrote one position or a range.
data Extent = Point | Extent
  deriving Eq

-- The place at the start of a text, its end behind the last character, and
-- the text after it.
place :: Text -> Maybe ((Int, Int), (Int, Int), Extent, Text)
place t = do
  rest <- T.stripPrefix ":" t
  case T.stripPrefix "(" rest of
    Just inner -> do
      (from, r1) <- pair inner
      (to, r2) <- T.stripPrefix ")-(" r1 >>= pair
      r3 <- T.stripPrefix ")" r2
      pure (from, (+ 1) <$> to, Extent, r3)
    Nothing -> do
      (l, r1) <- digits rest
      (c, r2) <- T.stripPrefix ":" r1 >>= digits
      pure (case T.stripPrefix "-" r2 >>= digits of
        Just (c', r3) -> ((l, c), (l, c' + 1), Extent, r3)
        Nothing -> ((l, c), (l, c), Point, r2))
  where
    pair x = do
      (a, r1) <- digits x
      (b, r2) <- T.stripPrefix "," r1 >>= digits
      pure ((a, b), r2)

digits :: Text -> Maybe (Int, Text)
digits t = case T.span isDigit t of
  (ds, rest) | not (T.null ds) && T.length ds < 10 -> Just (read (T.unpack ds), rest)
  _ -> Nothing

-- The answer of HLS to a request of the proxy.
answered :: Env -> Pending -> Value -> Proxy -> (Proxy, [Action])
answered env pending message px = case pdKind pending of
  KInitialize -> case field "result" message of
    Just result | isNothing (field "error" message) ->
      let ready = px { pxStatus = Ready
                     , pxResolve = path ["capabilities", "completionProvider", "resolveProvider"] result == Just (JBool True) }
          (px', opened) = syncAll env ready
          name = T.unwords (mapMaybe (\k -> path ["serverInfo", k] result >>= asText) ["name", "version"])
      in ( px'
         , [ hls px (notify "initialized" (JObject []))
           , hls px (notify "workspace/didChangeConfiguration" (JObject [("settings", JObject [("haskell", haskellSettings env)])])) ]
           ++ opened
           ++ [ToClient (logMessage 3 (T.concat
                 [ "curly-lsp: ", if T.null name then hlsPath (envSettings env) else name, " is running for "
                 , T.pack (show (length [() | u <- M.elems (pxUnits px'), isJust (uSent u)])), " curly module(s)" ]))] )
    -- it refused: a process that is of no use
    _ -> let (px', out) = exited env (pxGeneration px) (Right 1) px in (px', Halt : out)
  KShutdown -> (px, [])
  kind -> case field "error" message of
    Just problem@(JObject _) ->
      (px, [ToClient (JObject [("jsonrpc", JString "2.0"), ("id", pdClient pending), ("error", problem)])])
    _ -> (px, [ToClient (response (pdClient pending) (translated kind (fromMaybe JNull (field "result" message))))])
  where
    translated kind result = case kind of
      KHover -> hover result
      KLocations -> locations result
      KCompletion -> case pdSite pending of
        Just (site, probed) -> merge probed site (completions result)
        Nothing -> completions result
      _ -> completionItem result

    asked = pdFile pending >>= (`M.lookup` pxUnits px) >>= uSent
    hover result = case result of
      JObject members -> JObject (concatMap hoverMember members)
      other -> other
    hoverMember (k, v) = case k of
      "contents" -> [(k, contents v)]
      "range" -> [(k, rangeJson (toClient env sent (rangeToSource (sMap sent) r))) | Just sent <- [asked], Just r <- [rangeOf v]]
      _ -> [(k, v)]
    contents v = case v of
      JString t -> JString (prose t)
      JArray vs -> JArray (map contents vs)
      JObject members -> JObject [(k, if k == "value" then contents x else x) | (k, x) <- members]
      other -> other
    prose = paths px . (if envRaw env then id else signatures)

    locations result = case result of
      -- one place of the source can be two of the translation: a name and
      -- the signature written for it
      JArray ls -> JArray (unique (mapMaybe location ls))
      l@(JObject _) -> fromMaybe JNull (location l)
      other -> other
    location l = do
      uri <- field "uri" l >>= asText
      file <- localFile uri
      range <- field "range" l >>= rangeOf
      case M.lookup file (pxByOutput px) of
        Just source -> do
          sent <- M.lookup source (pxUnits px) >>= uSent
          let mapped = toClient env sent (rangeToSource (sMap sent) range)
          -- text the source does not have, such as the export list that
          -- the translation writes into the module header
          if fst mapped == snd mapped && fst range /= snd range then Nothing else Just ()
          pure (JObject [("uri", JString (pathToUri source)), ("range", rangeJson mapped)])
        -- a Haskell module of the project: the location as HLS gives it
        Nothing -> Just (JObject [("uri", JString uri), ("range", rangeJson range)])

    unique = foldr (\l seen -> if l `elem` seen then seen else l : seen) []

    completions result = case result of
      JArray items -> JArray (map completionItem items)
      JObject members -> JObject [(k, if k == "items" then completions v else v) | (k, v) <- members, k /= "itemDefaults"]
      other -> other

    -- What an item inserts, without any edit: an edit of HLS is one of the
    -- generated file, and its command would send one.
    completionItem i = case i of
      JObject members ->
        let inserted = case (lookup "insertText" members, lookup "textEdit" members >>= field "newText") of
              (Nothing, Just new) -> [("insertText", new)]
              _ -> []
        in JObject ([detail kv | kv@(k, _) <- members, k `notElem` ["textEdit", "additionalTextEdits", "command"]] ++ inserted)
      other -> other
    -- the type of an item, which HLS writes as `:: type` on the first line
    detail (k, JString t)
      | k == "detail", not (envRaw env), (first, rest) <- T.breakOn "\n" t
      , Just written <- T.stripPrefix ":: " first >>= curlyType = (k, JString (": " <> written <> rest))
    detail kv = kv

-- The signatures in the Haskell blocks of a hover text, in curly notation:
-- a line @name :: type@ becomes @name : type@ if the type can be written in
-- curly notation, and stays as it is otherwise.
signatures :: Text -> Text
signatures = T.intercalate "\n" . go False . T.splitOn "\n"
  where
    go _ [] = []
    go inside (l : ls)
      | "```" `T.isPrefixOf` T.stripStart l = l : go (not inside && "```haskell" `T.isPrefixOf` T.stripStart l) ls
      | inside, (name, rest) <- T.breakOn " :: " l, not (T.null rest), not (T.null name), not (T.any (== ' ') (T.strip name))
      , Just t <- curlyType (T.drop 4 rest) = (name <> " : " <> t) : go inside ls
      | otherwise = l : go inside ls

-- ---------------------------------------------------------------------------
-- Messages

request :: Integer -> Text -> Value -> Value
request n = request' (JInt n)

request' :: Value -> Text -> Value -> Value
request' ident method params =
  JObject [("jsonrpc", JString "2.0"), ("id", ident), ("method", JString method), ("params", params)]

notify :: Text -> Value -> Value
notify method params = JObject [("jsonrpc", JString "2.0"), ("method", JString method), ("params", params)]

response :: Value -> Value -> Value
response ident result = JObject [("jsonrpc", JString "2.0"), ("id", ident), ("result", result)]

logMessage, showMessage :: Integer -> Text -> Value
logMessage = windowMessage "window/logMessage"
showMessage = windowMessage "window/showMessage"

windowMessage :: Text -> Integer -> Text -> Value
windowMessage method level message = notify method (JObject [("type", JInt level), ("message", JString message)])

didOpen :: FilePath -> Text -> Value
didOpen file text = notify "textDocument/didOpen" $ JObject
  [("textDocument", JObject
      [("uri", JString (pathToUri file)), ("languageId", JString "haskell"), ("version", JInt 1), ("text", JString text)])]

didChange :: FilePath -> Integer -> Text -> Value
didChange file version text = notify "textDocument/didChange" $ JObject
  [ ("textDocument", JObject [("uri", JString (pathToUri file)), ("version", JInt version)])
  , ("contentChanges", JArray [JObject [("text", JString text)]]) ]

didClose :: FilePath -> Value
didClose file = notify "textDocument/didClose" (JObject [("textDocument", JObject [("uri", JString (pathToUri file))])])
