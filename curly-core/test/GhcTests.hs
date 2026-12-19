-- |
-- Tests of "Curly.Ghc.Output", "Curly.Ghc.Hint" and "Curly.Ghc.Locate".
--
-- @test/data/ghc/out@ holds output of GHC 9.4.8, 9.6.6 and 9.12.4, and of
-- cabal around them, for the curly sources in @test/data/ghc/src@,
-- @test/data/ghc/text/src@ (with overloaded strings) and
-- @test/data/ghc/multi@ (@capture.sh@ there regenerates it).  Some of the
-- sources make one of the mistakes the hints are about; the others have
-- mistakes in every part of a loop, a @var@, a @return@ and the other
-- statements that are translated to something else, for the rewriting of
-- the messages ("RewriteTests").  Every file has a golden
-- file with what is read from it: the diagnostics, and the hints for them.
-- The other tests take single diagnostics apart, real and constructed, and
-- for every hint rule give inputs that trigger it and similar ones that
-- must not.
module GhcTests (ghcTests, loadSources) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (sort)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (listDirectory)
import System.FilePath (takeExtension, (</>))
import Test.Tasty
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit

import Curly.Ghc.Hint
import Curly.Ghc.Locate
import Curly.Ghc.Output
import Curly.Parser

dataDir :: FilePath
dataDir = "test/data/ghc"

readText :: FilePath -> IO Text
readText f = TE.decodeUtf8 <$> BS.readFile f

-- | The sources the captured output is about, by the path GHC prints.
loadSources :: IO (M.Map FilePath ParseResult)
loadSources = do
  let dirs = [ ("src", dataDir </> "src"), ("src", dataDir </> "text/src")
             , ("src", dataDir </> "multi/pkg-a/src"), ("src", dataDir </> "multi/pkg-b/src") ]
  M.fromList . concat <$> mapM (\(shown, dir) -> do
    files <- filter ((== ".curly") . takeExtension) <$> listDirectory dir
    mapM (\f -> (,) (shown ++ "/" ++ f) . parseModule <$> readText (dir </> f)) files) dirs

hintsIn :: M.Map FilePath ParseResult -> GhcDiagnostic -> [Hint]
hintsIn sources d = maybe [] (`ghcHints` d) (M.lookup (ghcFile d) sources)

-- | One line per diagnostic and per hint.
render :: M.Map FilePath ParseResult -> [GhcDiagnostic] -> Text
render sources = T.unlines . concatMap line
  where
    line d =
      T.unwords (filter (not . T.null)
        [ T.pack (ghcFile d) <> ":" <> point (ghcStart d) <> maybe "" (("-" <>) . point) (ghcEnd d)
            <> (if ghcOpenEnd d then "..." else "")
        , if ghcSeverity d == GhcError then "error" else "warning"
        , maybe "" ghcCodeText (ghcCode d)
        , T.unwords (map ("-W" <>) (ghcFlags d))
        , fromMaybe "" (ghcRule d)
        , maybe "" (\p -> "(" <> p <> ")") (ghcPackage d)
        , "|", T.takeWhile (/= '\n') (ghcMessage d) ])
      : ["    " <> hintRule h <> ": " <> hintText h | h <- hintsIn sources d]
    point (l, c) = T.pack (show l) <> ":" <> T.pack (show c)

ghcTests :: IO TestTree
ghcTests = do
  outputs <- sort <$> listDirectory (dataDir </> "out")
  sources <- loadSources
  captured <- M.fromList <$> mapM (\f -> (,) f <$> readText (dataDir </> "out" </> f)) outputs
  let output name = fromMaybe (error ("no captured output " ++ name)) (M.lookup name captured)
      diagnostics = parseBuildOutput . output
      versions = ["9.4.8", "9.6.6", "9.12.4"] :: [String]
  pure $ testGroup "GHC output"
    [ testGroup "captured output (golden)"
        [ goldenVsString name ("test/golden/ghc/" ++ name)
            (pure (BL.fromStrict (TE.encodeUtf8 (render sources (parseBuildOutput text)))))
        | (name, text) <- M.toList captured ]
    , testCase "the chunks of every captured output give the output back" $
        mapM_ (\(name, text) ->
                 assertEqual name (T.lines text)
                   (concat [ case c of
                               ChunkLine l -> [l]
                               ChunkDiagnostic _ message excerpt -> message ++ excerpt
                           | c <- buildOutputChunks text ]))
              (M.toList captured)
    , testGroup "the text format" (textFormat diagnostics versions)
    , testGroup "JSON" (jsonFormat diagnostics)
    , testGroup "build tools" (buildTools diagnostics)
    , testGroup "locating files" locating
    , testGroup "hints on captured output" (capturedHints sources diagnostics versions)
    , testGroup "hint rules" hintCases
    ]

-- ---------------------------------------------------------------------------

-- | (start, end, the span goes on, severity, code, flags)
type Shape = ((Int, Int), Maybe (Int, Int), Bool, GhcSeverity, Maybe Int, [Text])

shape :: GhcDiagnostic -> Shape
shape d = (ghcStart d, ghcEnd d, ghcOpenEnd d, ghcSeverity d, ghcCode d, ghcFlags d)

one :: Text -> GhcDiagnostic
one t = case parseBuildOutput t of
  [d] -> d
  ds -> error ("expected one diagnostic, got " ++ show (length ds) ++ " in " ++ show t)

textFormat :: (String -> [GhcDiagnostic]) -> [String] -> [TestTree]
textFormat diagnostics versions =
  [ testCase "a start only: the end comes from the caret line" $ do
      map shape (diagnostics "Tabs.9.6.6.txt") @?=
        [ ((4, 27), Just (4, 28), False, GhcError, Just 83865, [])
        , ((8, 3), Just (8, 6), True, GhcError, Just 83865, []) ]
      -- no error codes before 9.6
      map shape (diagnostics "Tabs.9.4.8.txt") @?=
        [ ((4, 27), Just (4, 28), False, GhcError, Nothing, [])
        , ((8, 3), Just (8, 6), True, GhcError, Nothing, []) ]
  , testCase "-ferror-spans: both ends, the end column made exclusive" $
      mapM_ (\v -> take 2 (map shape (diagnostics ("spans." ++ v ++ ".txt"))) @?=
               [ ((4, 27), Just (4, 28), False, GhcError, if v == "9.4.8" then Nothing else Just 83865, [])
               , ((8, 3), Just (10, 8), False, GhcError, if v == "9.4.8" then Nothing else Just 83865, []) ])
            versions
  , testCase "warnings: flags, and codes where the compiler has them" $ do
      let flags v = [(fst (ghcStart d), ghcCode d, ghcFlags d) | d <- diagnostics ("Warn." ++ v ++ ".txt")]
      flags "9.4.8" @?=
        [ (3, Nothing, ["unused-imports"]), (4, Nothing, ["unused-imports"]), (8, Nothing, ["unused-matches"])
        , (8, Nothing, ["incomplete-patterns"]), (13, Nothing, ["missing-signatures"]), (13, Nothing, ["unused-top-binds"]) ]
      flags "9.6.6" @?=
        [ (3, Nothing, ["unused-imports"]), (4, Nothing, ["unused-imports"]), (8, Nothing, ["unused-matches"])
        , (8, Just 62161, ["incomplete-patterns"]), (13, Just 38417, ["missing-signatures"]), (13, Nothing, ["unused-top-binds"]) ]
      flags "9.12.4" @?=
        [ (3, Just 66111, ["unused-imports"]), (4, Just 66111, ["unused-imports"]), (8, Just 40910, ["unused-matches"])
        , (8, Just 62161, ["incomplete-patterns"]), (13, Just 38417, ["missing-signatures"]), (13, Just 40910, ["unused-top-binds"]) ]
      mapM_ (\v -> map ghcSeverity (diagnostics ("Warn." ++ v ++ ".txt")) @?= replicate 6 GhcWarning) versions
  , testCase "-Werror: an error that keeps its flag, in both spellings" $
      mapM_ (\v -> take 1 [(ghcSeverity d, ghcFlags d) | d <- diagnostics ("werror." ++ v ++ ".txt")]
                     @?= [(GhcError, ["unused-imports"])])
            versions
  , testCase "the message: without indentation and excerpt, several lines, the header line included" $ do
      ghcMessage (head (diagnostics "Forall.9.4.8.txt")) @?= "Not in scope: type variable ‘b’"
      ghcMessage (head (diagnostics "Forall.9.6.6.txt")) @?= "Not in scope: type variable ‘b’"
      ghcMessage (head (diagnostics "Plus.9.6.6.txt")) @?=
        "• No instance for ‘Num String’ arising from a use of ‘+’\n\
        \• In the expression: \"hello \" + name\n\
        \  In an equation for ‘greet’: greet name = \"hello \" + name"
  , testCase "positions inside a message are not diagnostics" $ do
      -- `(bound at src/Hole.curly:3:9)`, `at src/Hole.curly:1:15-18`
      map ghcStart (diagnostics "Hole.9.6.6.txt") @?= [(3, 33), (3, 35), (5, 22)]
      assertBool "the message has them" ("bound at src/Hole.curly:3:9" `T.isInfixOf` ghcMessage (head (diagnostics "Hole.9.6.6.txt")))
  , testCase "the same diagnostics from all three compilers" $
      mapM_ (\name ->
               let starts v = [(ghcFile d, ghcStart d, ghcSeverity d) | d <- diagnostics (name ++ "." ++ v ++ ".txt")]
               in do
                 assertBool (name ++ " has diagnostics") (not (null (starts "9.6.6")))
                 mapM_ (\v -> assertEqual (name ++ " " ++ v) (starts "9.6.6") (starts v)) versions)
            ["Arrow", "EmptyCall", "Ext", "Field", "Forall", "Hole", "Interp", "Kind", "LetBind", "Ops", "LetPattern", "Plus", "Quotes", "Return", "Stock", "Synth", "Synth2", "Tabs", "Trailing", "TupleParam", "Warn"
            , "Missing", "TrailingReturn", "PairLambda", "PairShow", "Marks", "MarksInside"
            , "Shows", "ShowsTypes", "ShowsString", "TextShows", "Tries", "TriesValue", "TriesClause"]
  , testCase "forms of the position" $ do
      shape (one "a.curly:3:5: error:\n    m\n") @?= ((3, 5), Nothing, False, GhcError, Nothing, [])
      shape (one "a.curly:3:5-9: error: m\n") @?= ((3, 5), Just (3, 10), False, GhcError, Nothing, [])
      shape (one "a.curly:(3,5)-(4,1): warning: m\n") @?= ((3, 5), Just (4, 2), False, GhcWarning, Nothing, [])
      parseBuildOutput "a.curly:3: error: m\na.curly:0:1: error: m\na.curly:x:1: error: m\n" @?= []
  , testCase "paths with colons, spaces and drive letters" $ do
      ghcFile (one "C:\\work\\src\\A.curly:3:5: error: m\n") @?= "C:\\work\\src\\A.curly"
      ghcFile (one "my dir/a:b.curly:3:5: error: m\n") @?= "my dir/a:b.curly"
      ghcFile (one "/abs/src/A.curly:3:5: error: m\n") @?= "/abs/src/A.curly"
  , testCase "what is not a diagnostic" $
      parseBuildOutput (T.unlines
        [ "[1 of 2] Compiling A ( gen/A.hs, nothing )"
        , "Error: [Cabal-7125]"
        , "Failed to build pkg-a-0.1.0.0."
        , " src/A.curly:1:1: error: indented"
        , "src/A.curly:1:1: note: no severity"
        , "12:30:01: error: no file"
        , "<no location info>: error:"
        , "    module ‘X’ cannot be found"
        ]) @?= []
  , testCase "tags: code, flags, a rule of curly, anything else is message" $ do
      let tagged t = let d = one ("a.curly:1:1: " <> t <> "\n") in (ghcSeverity d, ghcCode d, ghcFlags d, ghcRule d, ghcMessage d)
      tagged "error: [GHC-00123] m" @?= (GhcError, Just 123, [], Nothing, "m")
      tagged "warning: [GHC-53633] [-Woverlapping-patterns, -Winaccessible-code]" @?=
        (GhcWarning, Just 53633, ["overlapping-patterns", "inaccessible-code"], Nothing, "")
      tagged "error: [syntax/juxtaposition]" @?= (GhcError, Nothing, [], Just "syntax/juxtaposition", "")
      tagged "warning: [lint/let-call-unit]" @?= (GhcWarning, Nothing, [], Just "lint/let-call-unit", "")
      tagged "error: [x] m" @?= (GhcError, Nothing, [], Nothing, "[x] m")
      tagged "Warning: m" @?= (GhcWarning, Nothing, [], Nothing, "m")
      ghcCodeText 123 @?= "GHC-00123"
  , testCase "the excerpt is told from message lines with a bar" $ do
      let d = one (T.unlines
            [ "a.curly:12:3: error: [GHC-83865]"
            , "    • In an equation for ‘f’:"
            , "          f x"
            , "            | x = 1"
            , "            | otherwise = 2"
            , "   |"
            , "12 |   f(x)"
            , "   |   ^^^^" ])
      ghcEnd d @?= Just (12, 7)
      ghcMessage d @?= "• In an equation for ‘f’:\n      f x\n        | x = 1\n        | otherwise = 2"
      -- without an excerpt the guards stay, and there is no end
      let d' = one "a.curly:12:3: error:\n    f x\n      | x = 1\n      | otherwise = 2\n"
      (ghcEnd d', ghcMessage d') @?= (Nothing, "f x\n  | x = 1\n  | otherwise = 2")
      -- the line number of the excerpt has to be the one of the header
      ghcEnd (one "a.curly:12:3: error:\n    m\n  |\n7 | x\n  | ^^\n") @?= Nothing
  , testCase "colours and carriage returns" $ do
      let d = one "\ESC[;1msrc/A.curly:3:5: \ESC[;1m\ESC[31merror\ESC[0m\ESC[0m\ESC[;1m:\ESC[0m \ESC[;1m[GHC-88464]\ESC[0m\r\n\ESC[;1m    Variable not in scope: x\ESC[0m\r\n\ESC[;1m\ESC[34m  |\ESC[0m\r\n\ESC[;1m\ESC[34m3 |\ESC[0m let \ESC[;1m\ESC[31mx\ESC[0m\r\n\ESC[;1m\ESC[34m  |\ESC[0m\ESC[;1m\ESC[31m     ^\ESC[0m\r\n"
      (ghcFile d, shape d, ghcMessage d) @?=
        ("src/A.curly", ((3, 5), Just (3, 6), False, GhcError, Just 88464, []), "Variable not in scope: x")
  , testCase "two diagnostics without a blank line between them" $
      map ghcStart (parseBuildOutput "a.curly:1:1: error: m\na.curly:2:2: error:\n    n\nb.curly:3:3: warning: o\n") @?= [(1, 1), (2, 2), (3, 3)]
  ]

jsonFormat :: (String -> [GhcDiagnostic]) -> [TestTree]
jsonFormat diagnostics =
  [ testCase "the same spans as the text format with -ferror-spans" $ do
      let positions name = [(ghcFile d, ghcStart d, ghcEnd d, ghcSeverity d, ghcCode d, ghcFlags d) | d <- diagnostics name]
          text = positions "spans.9.12.4.txt"
      assertBool "there are some" (length text >= 8)
      filter (`elem` text) (positions "json.9.12.4.txt") @?= text
  , testCase "the message, and the suggestions after it" $ do
      let ext = [d | d <- diagnostics "json.9.12.4.txt", ghcFile d == "src/Ext.curly"]
      map ghcStart ext @?= [(3, 14), (5, 10)]
      assertBool (T.unpack (ghcMessage (head ext))) ("\nSuggested fix: Perhaps you intended to use the `ImpredicativeTypes' extension" `T.isSuffixOf` ghcMessage (head ext))
  , testCase "objects that are not diagnostics, and diagnostics without a span" $
      parseBuildOutput (T.unlines
        [ "{\"version\":\"1.1\",\"span\":null,\"severity\":\"Error\",\"message\":[\"no span\"],\"hints\":[]}"
        , "{\"severity\":\"Error\"}"
        , "{ not json"
        , "{\"span\":{\"file\":\"a.curly\",\"start\":{\"line\":1,\"column\":2},\"end\":{\"line\":1,\"column\":3}},\"severity\":\"Note\",\"message\":[]}"
        ]) @?= []
  , testCase "a constructed object" $
      one "{\"span\":{\"file\":\"a.curly\",\"start\":{\"line\":1,\"column\":2},\"end\":{\"line\":3,\"column\":4}},\"severity\":\"Warning\",\"code\":7,\"message\":[\"a\",\"b\"],\"reason\":{\"flags\":[\"x\"]}}"
        @?= GhcDiagnostic "a.curly" (1, 2) (Just (3, 4)) False GhcWarning (Just 7) ["x"] Nothing "a\nb" Nothing
  ]

buildTools :: (String -> [GhcDiagnostic]) -> [TestTree]
buildTools diagnostics =
  [ testCase "cabal, one package after the other: the package of each diagnostic" $
      mapM_ (\v -> [(ghcFile d, ghcStart d, ghcPackage d) | d <- diagnostics ("cabal-j1." ++ v ++ ".txt")] @?=
               [("src/Moda.curly", (5, 25), Just "pkg-a"), ("src/Modb.curly", (3, 35), Just "pkg-b")])
            ["9.6.6", "9.12.4" :: String]
  , testCase "cabal, in parallel: the diagnostics are found, the package is a guess" $
      mapM_ (\v -> sort [(ghcFile d, ghcStart d) | d <- diagnostics ("cabal." ++ v ++ ".txt")] @?=
               [("src/Moda.curly", (5, 25)), ("src/Modb.curly", (3, 35))])
            ["9.6.6", "9.12.4" :: String]
  , testCase "cabal's own lines name the package" $ do
      let pkg t = ghcPackage (one (t <> "\na.curly:1:1: error: m\n"))
      pkg "Building library for my-pkg-0.1.0.0..." @?= Just "my-pkg"
      pkg "Preprocessing executable 'tool' for my-pkg-2..." @?= Just "my-pkg"
      pkg "Building test suite 'spec' for pkg2-1.0.." @?= Just "pkg2"
      pkg "Building library 'internal' for dashed-name-here-0.1..." @?= Just "dashed-name-here"
      pkg "Building something else" @?= Nothing
  , testCase "a `package> ` prefix on every line (constructed after stack's output)" $ do
      let d = one (T.unlines
            [ "pkg-a> build (lib)"
            , "pkg-a> "
            , "pkg-a> /work/pkg-a/src/A.curly:3:5: error: [GHC-88464]"
            , "pkg-a>     Variable not in scope: x"
            , "pkg-a>   |"
            , "pkg-a> 3 | let x"
            , "pkg-a>   |     ^"
            , "pkg-a> " ])
      (ghcFile d, ghcStart d, ghcEnd d, ghcPackage d, ghcMessage d) @?=
        ("/work/pkg-a/src/A.curly", (3, 5), Just (3, 6), Just "pkg-a", "Variable not in scope: x")
  , testCase "the prefix of stack 3.11 for a project of several packages: padded to the longest name" $ do
      let ds = parseBuildOutput (T.unlines
            [ "hello-pgmf   > [1 of 1] Compiling Main"
            , "hello-pgmf   > "
            , "hello-pgmf   > /work/multi/pgmf/app/Main.hs:12:23: error: [GHC-83865]"
            , "hello-pgmf   >     \8226 Couldn't match expected type: Maybe Int"
            , "hello-pgmf   >                   with actual type: [Text]"
            , "hello-pgmf   >     \8226 In the expression: names"
            , "hello-pgmf   >    |"
            , "hello-pgmf   > 12 |   let n: Maybe<Int> = names"
            , "hello-pgmf   >    |                       ^^^^^"
            , "shapes-custom> [1 of 3] Compiling Shapes.Area"
            , "shapes-custom> "
            , "shapes-custom> /work/multi/cabal-custom/src/Shapes/Area.curly:12:24: error: [GHC-83865]"
            , "shapes-custom>     \8226 Couldn't match expected type \8216Double\8217 with actual type \8216Int\8217"
            , "shapes-custom>    |"
            , "shapes-custom> 12 |   Circle(r) -> 3 * r * length(show(r))"
            , "shapes-custom>    |                        ^^^^^^^^^^^^^^"
            , "Completed 3 action(s)." ])
      [(ghcFile d, ghcStart d, ghcEnd d, ghcPackage d) | d <- ds] @?=
        [ ("/work/multi/pgmf/app/Main.hs", (12, 23), Just (12, 28), Just "hello-pgmf")
        , ("/work/multi/cabal-custom/src/Shapes/Area.curly", (12, 24), Just (12, 38), Just "shapes-custom") ]
      map ghcMessage ds @?=
        [ "\8226 Couldn't match expected type: Maybe Int\n              with actual type: [Text]\n\8226 In the expression: names"
        , "\8226 Couldn't match expected type \8216Double\8217 with actual type \8216Int\8217" ]
      splitBuildPrefix "hello-pgmf   >     text" @?= ("hello-pgmf   > ", "    text")
      splitBuildPrefix "src/A.curly:1:1: error: x > y" @?= ("", "src/A.curly:1:1: error: x > y")
  , testCase "curly's own diagnostics in the output of `curly build`" $ do
      let d = one "src/A.curly:7:11: error: [syntax/juxtaposition]\n    juxtaposition is not function application\n  |\n7 | let v = f x\n  |           ^\n"
      (ghcStart d, ghcEnd d, ghcRule d) @?= ((7, 11), Just (7, 12), Just "syntax/juxtaposition")
  ]

locating :: [TestTree]
locating =
  [ testCase "candidates: the named package, where the build ran, the other packages" $ do
      let packages = [("pkg-a", "/w/pkg-a"), ("pkg-b", "/w/pkg-b")]
          d pkg file = (one (T.pack file <> ":1:1: error: m\n")) { ghcPackage = pkg }
      candidates "/w" packages (d (Just "pkg-b") "src/A.curly") @?= ["/w/pkg-b/src/A.curly", "/w/src/A.curly", "/w/pkg-a/src/A.curly"]
      candidates "/w" packages (d Nothing "src/A.curly") @?= ["/w/src/A.curly", "/w/pkg-a/src/A.curly", "/w/pkg-b/src/A.curly"]
      candidates "/w" packages (d (Just "other") "./src/../src/A.curly") @?= ["/w/src/A.curly", "/w/pkg-a/src/A.curly", "/w/pkg-b/src/A.curly"]
      candidates "/w" packages (d (Just "pkg-a") "/abs/x/../A.curly") @?= ["/abs/A.curly"]
      locate (== "/w/pkg-a/src/A.curly") "/w" packages (d (Just "pkg-b") "src/A.curly") @?= Just "/w/pkg-a/src/A.curly"
      locate (const False) "/w" packages (d Nothing "src/A.curly") @?= Nothing
  , testCase "collapse" $ do
      collapse "/a/./b/../c" @?= "/a/c"
      collapse "a/../../b" @?= "../b"
      collapse "/../a" @?= "/../a"
  , testCase "findPackages: the directories with a .cabal file" $ do
      packages <- findPackages (dataDir </> "multi")
      packages @?= [("pkg-a", dataDir </> "multi/pkg-a"), ("pkg-b", dataDir </> "multi/pkg-b")]
      none <- findPackages (dataDir </> "src")
      none @?= []
  ]

-- ---------------------------------------------------------------------------

capturedHints :: M.Map FilePath ParseResult -> (String -> [GhcDiagnostic]) -> [String] -> [TestTree]
capturedHints sources diagnostics versions =
  [ testCase (name ++ ": " ++ show (map snd expected)) $
      mapM_ (\v ->
               assertEqual v expected
                 [ (fst (ghcStart d), T.drop 5 (hintRule h))
                 | d <- diagnostics (name ++ "." ++ v ++ ".txt"), h <- hintsIn sources d ])
            versions
  | (name, expected) <-
      [ ("LetBind", [(5, "let-bind")])
      , ("EmptyCall", [(5, "empty-call"), (7, "empty-call")])
      , ("Field", [(5, "field-access"), (5, "field-access")])
      , ("Ops", [(3, "operator-name"), (5, "operator-name"), (7, "operator-name")])
      , ("Plus", [(3, "string-plus"), (5, "string-plus")])
      , ("Arrow", [(3, "constraint-arrow"), (5, "constraint-arrow")])
      , ("Kind", [(5, "kind-annotation")])
      , ("Forall", [(3, "binder-list"), (3, "binder-list")])
      , ("Trailing", [(7, "trailing-block"), (9, "trailing-block")])
      , ("Hole", [(3, "hole"), (5, "hole")])
      , ("Ext", [(3, "extension"), (5, "extension")])
      , ("Stock", [(3, "not-stock-derivable"), (5, "not-stock-derivable")])
      , ("LetPattern", [(4, "failed-pattern")])
      , ("TupleParam", [(3, "tuple-parameter")])
      , ("Interp", [(3, "interpolation"), (5, "interpolation")])
      , ("Return", [(5, "return-value")])
      , ("Quotes", [(3, "single-quotes")])
      , ("BlockValue", [(5, "block-value"), (10, "block-value"), (16, "block-value")])
      , ("IfStmt", [(9, "pure-block"), (9, "if-without-else"), (19, "if-without-else"), (33, "block-value"), (42, "pure-block")])
      , ("LoopFor", [(6, "for-collection"), (34, "for-collection"), (42, "return-value"), (83, "block-value")])
      , ("LoopWhile", [])
      , ("LoopYield", [(21, "loop-list"), (24, "loop-action")])
      , ("LoopEnd", [(10, "loop-end"), (18, "loop-end"), (24, "loop-end"), (29, "loop-end"), (31, "loop-end"), (35, "pure-block"), (41, "pure-block"), (48, "pure-block"), (57, "pure-block")])
        -- a branch that ends with `throwIO` in front of other statements is not reported
      , ("LoopWarn", [])
      , ("LoopYieldName", [(7, "yield-name"), (13, "yield-name"), (20, "yield-name"), (25, "yield-name")])
      , ("SameField", [(6, "ambiguous-field")])
      , ("SameField2", [(6, "ambiguous-field")])
      , ("Strings", [(3, "interpolation"), (5, "interpolation"), (9, "interpolation")])
      , ("TextDefault", [(7, "interpolation")])
      , ("TupleArg", [(9, "tuple-argument"), (11, "tuple-argument"), (13, "tuple-argument")])
      , ("Vars", [(45, "block-value")])
      , ("Marks", [(12, "bind-mark-value"), (16, "bind-mark-missing"), (17, "bind-mark-missing"), (21, "bind-mark-monad"), (22, "bind-mark-monad"), (23, "bind-mark-monad"), (27, "pure-block")])
      , ("MarksInside", [])
      , ("Shows", [(10, "show-insertion"), (12, "show-insertion"), (14, "show-insertion"), (14, "show-insertion"), (22, "show-insertion"), (26, "show-insertion")])
      , ("ShowsTypes", [(3, "interpolation"), (7, "string-plus")])
        -- the message of the instance says it all
      , ("ShowsString", [])
      , ("TextShows", [])
      , ("Tries", [(7, "try-monad"), (9, "try-monad"), (11, "try-monad"), (17, "try-monad"), (20, "try-monad"), (20, "try-monad"), (20, "try-monad"), (23, "try-monad")])
        -- a clause that uses the exception as something else: the message says it
      , ("TriesValue", [(6, "try-value"), (12, "try-value"), (23, "try-value")])
      , ("TriesClause", [(6, "catch-exception"), (14, "catch-exception")])
      , ("Synth", [])
      , ("Synth2", [])
      , ("Tabs", [])
      , ("Warn", [])
      , ("Missing", [(20, "failed-pattern")])
      , ("TrailingReturn", [(7, "trailing-return"), (14, "trailing-return"), (22, "trailing-return"), (28, "trailing-return"), (33, "trailing-return"), (53, "if-without-else")])
      , ("PairLambda", [(7, "tuple-parameter"), (9, "tuple-parameter"), (12, "tuple-parameter"), (17, "tuple-parameter"), (21, "tuple-parameter"), (26, "tuple-parameter"), (30, "tuple-parameter"), (32, "tuple-parameter")])
      , ("PairShow", [(7, "tuple-parameter"), (12, "tuple-parameter"), (16, "tuple-parameter"), (19, "tuple-parameter"), (22, "tuple-parameter"), (23, "tuple-parameter")])
      ] :: [(String, [(Int, Text)])]
  ] ++
  [ testCase "the same hints for JSON output, whose quotation marks differ" $
      [ (fst (ghcStart d), hintRule h) | d <- diagnostics "json.9.12.4.txt", h <- hintsIn sources d ]
        @?= [(3, "hint/extension"), (5, "hint/extension")]
  , testCase "cabal output of two packages" $
      [ (ghcFile d, hintRule h) | d <- diagnostics "cabal-j1.9.6.6.txt", h <- hintsIn sources d ]
        @?= [("src/Moda.curly", "hint/string-plus")]
  ]

-- | A diagnostic at a line and column of a source, with a code and a message.
diag :: Int -> Int -> Maybe Int -> Text -> GhcDiagnostic
diag line col code msg = GhcDiagnostic "a.curly" (line, col) Nothing False GhcError code [] Nothing msg Nothing

-- | The rules that fire, without the @hint/@.
fired :: Text -> GhcDiagnostic -> [Text]
fired src d = map (T.drop 5 . hintRule) (ghcHints (parseModule src) d)

hintText' :: Text -> GhcDiagnostic -> Text
hintText' src d = T.intercalate "\n" (map hintText (ghcHints (parseModule src) d))

mismatchMsg :: Text -> Text -> Text
mismatchMsg expected actual = "• Couldn't match expected type ‘" <> expected <> "’ with actual type ‘" <> actual <> "’"

hintCases :: [TestTree]
hintCases =
  [ testCase "every rule is covered here" $
      sort hintRules @?= sort (map ("hint/" <>)
        [ "let-bind", "empty-call", "field-access", "operator-name", "string-plus", "constraint-arrow", "kind-annotation"
        , "binder-list", "trailing-block", "hole", "extension", "not-stock-derivable", "failed-pattern", "tuple-parameter"
        , "interpolation", "return-value", "single-quotes", "generated-signature", "for-collection", "tuple-argument"
        , "if-without-else", "ambiguous-field", "block-value", "pure-block", "trailing-return"
        , "tuple-pattern", "where-constraint", "import-constructors", "unused-result"
        , "yield-name", "loop-list", "loop-action", "bind-mark-missing", "bind-mark-value", "bind-mark-monad"
        , "show-insertion", "try-monad", "catch-exception", "try-value", "loop-end" ])
  , testCase "try-monad" $ do
      let src = "fn f(): StateT<Int, IO, ()> {\n  try {\n    modify(n => n + 1)\n    lift(putStrLn(\"x\"))\n  } catch (e: IOException) {\n    lift(print(e))\n  }\n  lift(putStrLn(\"bye\"))\n}\nfn g(x: Int): Maybe<Int> = try { Just(x) } finally { Nothing }\n"
          atTry = "• Couldn't match type ‘IO’ with ‘StateT Int IO’\n  Expected: StateT Int IO (StateT Int IO ())\n    Actual: IO (StateT Int IO ())"
          direct = "• Couldn't match expected type: StateT Int IO Int\n              with actual type: IO s0"
          inside = "• Couldn't match type ‘t0 IO’ with ‘IO’\n  Expected: IO ()\n    Actual: t0 IO ()\n• In a stmt of a 'do' block: lift (putStrLn \"x\")"
      fired src (diag 2 3 (Just 83865) atTry) @?= ["try-monad"]
      fired src (diag 2 3 Nothing direct) @?= ["try-monad"]
      assertBool "the monad" ("a `try` is an `IO` action, and an action of `StateT<Int, IO>` is expected here" `T.isInfixOf` hintText' src (diag 2 3 Nothing atTry))
      assertBool "what to do" ("`lift(try { … } catch (e: T) { … })`" `T.isInfixOf` hintText' src (diag 2 3 Nothing atTry))
      -- a statement of the block and one of a clause
      fired src (diag 4 5 (Just 83865) inside) @?= ["try-monad"]
      fired src (diag 6 5 (Just 83865) inside) @?= ["try-monad"]
      assertBool "the statement" ("the statements of its blocks are `IO` actions" `T.isInfixOf` hintText' src (diag 4 5 Nothing inside))
      -- where a value is expected
      fired src (diag 10 28 (Just 83865) (mismatchMsg "Maybe Int" "IO Int")) @?= ["try-monad"]
      assertBool "no action" ("an action of `Maybe` is expected here" `T.isInfixOf` hintText' src (diag 10 28 Nothing (mismatchMsg "Maybe Int" "IO Int")))
      fired src (diag 10 28 (Just 83865) (mismatchMsg "Int" "IO Int")) @?= ["try-monad"]
      assertBool "a value" ("a value of type `Int` is expected here" `T.isInfixOf` hintText' src (diag 10 28 Nothing (mismatchMsg "Int" "IO Int")))
      -- a statement behind the `try`; a mismatch between two `IO` types at the `try`; one inside an argument
      fired src (diag 8 3 (Just 83865) (mismatchMsg "Int" "Bool")) @?= []
      fired src (diag 2 3 (Just 83865) (mismatchMsg "IO Int" "IO ()")) @?= []
      fired src (diag 4 10 (Just 83865) inside) @?= []
  , testCase "catch-exception" $ do
      let src = "fn f(): IO<Int> {\n  try { pure(1) } catch (_: Oops) { pure(0) } catch (_: (Int, String)) { pure(2) }\n}\n"
          none = "• No instance for ‘Curly.Exception Oops’\n    arising from a use of ‘curly'catch’"
          old = "• No instance for (Curly.Exception Oops)\n    arising from a use of ‘curly'catch’"
          pair = "• No instance for ‘Curly.Exception (Int, String)’\n    arising from a use of ‘curly'catch’"
          oldPair = "• No instance for (Curly.Exception (Int, String))\n    arising from a use of ‘curly'catch’"
      fired src (diag 2 19 (Just 39999) none) @?= ["catch-exception"]
      fired src (diag 2 19 Nothing old) @?= ["catch-exception"]
      hintText' src (diag 2 19 Nothing none) @?= "`Oops` is not a type of exceptions: `instance Exception<Oops>` makes it one (it needs `Show`)."
      hintText' src (diag 2 19 Nothing old) @?= hintText' src (diag 2 19 Nothing none)
      assertBool "a tuple" ("`(Int, String)` is not a type of exceptions" `T.isInfixOf` hintText' src (diag 2 46 Nothing pair))
      hintText' src (diag 2 46 Nothing oldPair) @?= hintText' src (diag 2 46 Nothing pair)
      -- another instance; at the `try`
      fired src (diag 2 19 (Just 39999) "• No instance for ‘Show Oops’ arising from a use of ‘print’") @?= []
      fired src (diag 2 3 (Just 39999) none) @?= []
  , testCase "try-value" $ do
      let src = "fn f(path: FilePath): IO<Int> {\n  let text <- try { readFile(path) } catch (_: IOException) { putStrLn(\"none\") }\n  try {\n    print(text)\n    pure(length(text))\n  } catch (e: IOException) {\n    print(e)\n  } finally {\n    pure(0)\n  }\n}\n"
          msg expected actual = "• Couldn't match type ‘()’ with ‘Int’\n  Expected: " <> expected <> "\n    Actual: " <> actual
      fired src (diag 2 63 (Just 83865) (msg "IO String" "IO ()")) @?= ["try-value"]
      fired src (diag 7 5 (Just 83865) (msg "IO Int" "IO ()")) @?= ["try-value"]
      fired src (diag 5 5 (Just 83865) (msg "IO ()" "IO Int")) @?= ["try-value"]
      assertBool "the text" ("they end with actions of one type" `T.isInfixOf` hintText' src (diag 7 5 Nothing (msg "IO Int" "IO ()")))
      -- a statement that is not the last one; the `finally` block, whose value is dropped; no action
      fired src (diag 4 5 (Just 83865) (msg "IO Int" "IO ()")) @?= []
      fired src (diag 9 5 (Just 83865) (msg "IO ()" "IO Int")) @?= []
      fired src (diag 7 5 (Just 83865) (mismatchMsg "Int" "()")) @?= []
  , testCase "show-insertion" $ do
      let src = "fn f(g: Int -> Int, path: String): IO<()> {\n  putStrLn(\"g is #{g}, ${g}\")\n  putStrLn(\"#{[]}#{readFile(path)}\")\n  putStrLn(\"#{readFile(path)?}\")\n}\n"
          none = "• No instance for ‘Show (Int -> Int)’\n    arising from a use of ‘curly'show’"
          old = "• No instance for (Show (Int -> Int))\n    arising from a use of ‘curly'show’"
          open = "• Ambiguous type variable ‘a0’ arising from a use of ‘curly'show’\n  prevents the constraint ‘(Show a0)’ from being solved."
          action = "• No instance for ‘Show (IO String)’\n    arising from a use of ‘curly'show’"
      fired src (diag 2 18 (Just 39999) none) @?= ["show-insertion"]
      fired src (diag 2 18 Nothing old) @?= ["show-insertion"]
      assertBool "the text" ("`#{g}` shows its value with `show`, and a value of this type has no text form" `T.isInfixOf` hintText' src (diag 2 18 Nothing none))
      fired src (diag 3 13 (Just 39999) open) @?= ["show-insertion"]
      assertBool "the text" ("write the type, `#{(e : T)}`" `T.isInfixOf` hintText' src (diag 3 13 Nothing open))
      -- an action that was to be run
      fired src (diag 3 18 (Just 39999) action) @?= ["show-insertion"]
      assertBool "the text" ("`#{readFile(path)?}` runs it before this statement and shows its result" `T.isInfixOf` hintText' src (diag 3 18 Nothing action))
      assertBool "the result of an action" (not ("runs it before" `T.isInfixOf` hintText' src (diag 4 13 Nothing action)))
      -- at the text in front of the `#{`, at the inserted expression, at a `${`; another message
      fired src (diag 2 12 (Just 39999) none) @?= []
      fired src (diag 2 20 (Just 39999) none) @?= []
      fired src (diag 2 23 (Just 39999) none) @?= []
      fired src (diag 2 18 (Just 83865) (mismatchMsg "String" "Int")) @?= []
  , testCase "bind-mark-missing" $ do
      let src = "fn f(): IO<()> {\n  putStrLn(getLine())\n  putStrLn(\"n = ${getLine()}\")\n  let s = getLine()\n  putStrLn(s)\n}\n"
          msg = "• Couldn't match type: IO String\n                 with: [Char]\n  Expected: String\n    Actual: IO String\n• In the first argument of ‘putStrLn’, namely ‘getLine’"
      fired src (diag 2 12 (Just 83865) msg) @?= ["bind-mark-missing"]
      fired src (diag 2 12 Nothing (mismatchMsg "String" "IO String")) @?= ["bind-mark-missing"]
      assertBool "the text" ("`getLine()?` runs it before this statement" `T.isInfixOf` hintText' src (diag 2 12 Nothing msg))
      assertBool "the other way" ("`let x <- getLine()`" `T.isInfixOf` hintText' src (diag 2 12 Nothing msg))
      -- inside a string: the mark, not `show`
      fired src (diag 3 19 (Just 83865) msg) @?= ["bind-mark-missing"]
      -- the name of a `let`: `<-` is the answer there
      fired src (diag 5 12 (Just 83865) msg) @?= ["let-bind"]
      -- no action; something around another type
      fired src (diag 2 12 (Just 83865) (mismatchMsg "String" "Int")) @?= []
      fired src (diag 2 12 (Just 83865) (mismatchMsg "String" "Maybe Int")) @?= []
  , testCase "bind-mark-value and bind-mark-monad" $ do
      let src = "fn f(xs: [Int], s: String): IO<()> {\n  print(length(xs?) + 1)\n  print(parseInt(s)? + 1)\n  putStrLn(find(s)?.name)\n  let x = find(s)?\n  print(count()? + 1)\n}\n"
          msg t expected actual stmt = "• Couldn't match type ‘" <> t <> "’ with ‘IO’\n  Expected: " <> expected <> "\n    Actual: " <> actual <> "\n• In a stmt of a 'do' block: " <> stmt
          list = msg "[]" "IO Int" "[Int]" "curly'b1 <- xs"
          either' = msg "Either String" "IO Int" "Either String Int" "curly'b2 <- parseInt s"
          maybe' = msg "Maybe" "IO User" "Maybe User" "curly'b3 <- find s"
      fired src (diag 2 16 (Just 83865) list) @?= ["bind-mark-value"]
      assertBool "the text" ("remove the `?`" `T.isInfixOf` hintText' src (diag 2 16 Nothing list))
      fired src (diag 3 9 (Just 83865) either') @?= ["bind-mark-monad"]
      assertBool "the text" ("it does not look into an `Either` and leave the function" `T.isInfixOf` hintText' src (diag 3 9 Nothing either'))
      fired src (diag 4 12 (Just 83865) maybe') @?= ["bind-mark-monad"]
      assertBool "the text" ("`find(s)?.name` is no optional chaining either" `T.isInfixOf` hintText' src (diag 4 12 Nothing maybe'))
      -- `let x = e?` is a statement of its own
      fired src (diag 5 11 (Just 83865) (msg "Maybe" "IO User" "Maybe User" "x <- find s")) @?= ["bind-mark-monad"]
      -- not the operand of a mark; an operand whose statement is not the one of the message
      fired src (diag 2 9 (Just 83865) list) @?= []
      fired src (diag 6 9 (Just 83865) "• Couldn't match type ‘Int’ with ‘[Char]’\n  Expected: String\n    Actual: Int\n• In the first argument of ‘putStrLn’, namely ‘curly'b4’") @?= []
  , testCase "pure-block: a `?` in a function that is no action" $ do
      let src = "fn plain(x: Size): Size = count()? + x\n"
          msg = mismatchMsg "Size" "IO b0" <> "\n• In a stmt of a 'do' block: curly'b1 <- count"
      fired src (diag 1 27 (Just 83865) msg) @?= ["pure-block"]
      assertBool "the text" ("`count()?` takes the result of an action" `T.isInfixOf` hintText' src (diag 1 25 Nothing msg))
  , testCase "pure-block: the `?` of the statement GHC is at, which begins in the blank in front of the statement" $ do
      let src = "fn f(x: Int): Count {\n  let a = one(x)? + 1\n  var n = a\n  while (two(n)? < x) {\n    n = n + three(n)?\n  }\n  if (four(x)? > 0) {\n    return 1\n  }\n  n\n}\n"
          msg = "• Couldn't match type ‘IO b0’ with ‘Int’\n  Expected: Count\n    Actual: IO b0\n• In a stmt of a 'do' block: curly'b1 <- one x"
          at line col = hintText' src (diag line col (Just 83865) msg)
      fired src (diag 2 1 (Just 83865) msg) @?= ["pure-block"]
      assertBool "a `let`" ("`one(x)?` takes the result of an action" `T.isInfixOf` at 2 1)
      assertBool "the type" ("the type `Count` expected here is not one" `T.isInfixOf` at 2 1)
      assertBool "the condition of a `while`" ("`two(n)?` takes the result of an action" `T.isInfixOf` at 4 1)
      assertBool "an assignment" ("`three(n)?` takes the result of an action" `T.isInfixOf` at 5 2)
      assertBool "the condition of an `if`" ("`four(x)?` takes the result of an action" `T.isInfixOf` at 7 1)
  , testCase "loop-end" $ do
      let src = "fn f(xs: [Int]): IO<Int> {\n  for (let x <- xs) {\n    if (x > 1) { return pure(x) }\n    if (x < 0) { break }\n  }\n}\nfn g(x: Int): Int {\n  var n = x\n  while (n > 0) {\n    n = n - 1\n  }\n}\nfn h(xs: [Int]): [Int] {\n  let ys = for (let x <- xs) {\n    if (x > 1) { break }\n    yield x\n  }\n  ys\n}\nfn k(xs: [Int]): Int {\n  for (let x <- xs) {\n    if (x > 1) { return x }\n  }\n  0\n}\n"
          unit = mismatchMsg "Int" "()" <> "\n• In the first argument of ‘pure’, namely ‘()’"
      fired src (diag 5 3 (Just 83865) unit) @?= ["loop-end"]
      fired src (diag 4 18 (Just 83865) unit) @?= ["loop-end"]
      fired src (diag 11 3 (Just 83865) (mismatchMsg "Int" "f0 ()" <> "\n• In the expression: pure ()")) @?= ["loop-end"]
      assertBool "the text" ("the block ends with this `while`, and a loop that is a statement gives no value" `T.isInfixOf` hintText' src (diag 11 3 Nothing (mismatchMsg "Int" "f0 ()")))
      assertBool "what to do" ("Add the result of the block after the loop" `T.isInfixOf` hintText' src (diag 5 3 Nothing unit))
      -- the `}` of the function and of an `if`; a `break` and the `}` of a loop whose list is used
      fired src (diag 6 1 (Just 83865) unit) @?= []
      fired src (diag 3 33 (Just 83865) unit) @?= []
      fired src (diag 15 18 (Just 83865) (mismatchMsg "Int" "[Int]")) @?= []
      fired src (diag 17 3 (Just 83865) (mismatchMsg "Int" "[Int]")) @?= []
      -- another message than a mismatch
      fired src (diag 23 3 (Just 88464) "Variable not in scope: z") @?= []
  , testCase "yield-name" $ do
      let src = "fn f(xs: [Int]): IO<[Int]> {\n  for (let x <- xs) { yield(x) }\n  let ys <- for (let x <- xs) {\n    forM_(xs, y => yield(y))\n    yield\n    yield x\n  }\n  yield(ys)\n}\n"
          scope = "Variable not in scope: yield :: Int -> IO a0"
          says part at = assertBool (T.unpack part) (part `T.isInfixOf` hintText' src at)
      fired src (diag 2 23 (Just 88464) scope) @?= ["yield-name"]
      says "this loop is a statement" (diag 2 23 (Just 88464) scope)
      says "`let ys = for (…) { … }`" (diag 2 23 (Just 88464) scope)
      -- no error codes before 9.6
      fired src (diag 2 23 Nothing scope) @?= ["yield-name"]
      says "this is another function" (diag 4 20 (Just 88464) scope)
      says "with the value behind it on the same line" (diag 5 5 (Just 88464) scope)
      says "`yield` is a statement of the body of a loop whose value is used" (diag 8 3 (Just 88464) scope)
      -- another name; the statement itself
      fired src (diag 4 5 (Just 88464) "Variable not in scope: forM_ :: [Int] -> (Int -> t0) -> IO a1") @?= []
      fired src (diag 6 5 (Just 83865) (mismatchMsg "Int" "Bool")) @?= []
  , testCase "loop-list and loop-action" $ do
      let src = "fn f(xs: [Int]): IO<[Int]> = for (let x <- xs) { if (x > 0) { yield x } }\nfn g(xs: [Int]): [Int] = for (let x <- xs) {\n  print(x)\n  yield x\n}\n"
          long = "• Couldn't match expected type: IO [Int]\n              with actual type: [Int]"
      fired src (diag 1 30 (Just 83865) long) @?= ["loop-list"]
      fired src (diag 1 30 (Just 83865) (mismatchMsg "IO [Int]" "[Int]")) @?= ["loop-list"]
      assertBool "the text" ("`pure(for (…) { … })`" `T.isInfixOf` hintText' src (diag 1 30 Nothing long))
      fired src (diag 2 26 (Just 83865) (mismatchMsg "Int" "[Int]")) @?= ["loop-action"]
      fired src (diag 2 26 (Just 83865) (mismatchMsg "[Int]" "m0 [Int]")) @?= ["loop-action"]
      -- a list of other elements; not at the loop; the loop that runs actions where an action is expected
      fired src (diag 1 30 (Just 83865) (mismatchMsg "[String]" "[Int]")) @?= []
      fired src (diag 1 68 (Just 83865) (mismatchMsg "IO [Int]" "[Int]")) @?= []
      fired src (diag 2 26 (Just 83865) (mismatchMsg "IO [Int]" "[Int]")) @?= []
  , testCase "for-collection" $ do
      let src = "fn f(n: Int, t: Text): Int {\n  for (let x <- n) {\n    if (x > 3) { return x }\n  }\n  for (let c <- t, let y <- n) {\n    if (y > c) { return y }\n  }\n  0\n}\n"
      fired src (diag 2 17 (Just 83865) (mismatchMsg "t2 Int" "Int")) @?= ["for-collection"]
      assertBool "a range" ("`[1 .. n]`" `T.isInfixOf` hintText' src (diag 2 17 Nothing (mismatchMsg "t2 Int" "Int")))
      assertBool "a text" ("`unpack(t)`" `T.isInfixOf` hintText' src (diag 5 17 Nothing (mismatchMsg "t0 a0" "Text")))
      fired src (diag 5 29 (Just 83865) (mismatchMsg "t1 Int" "Int")) @?= ["for-collection"]
      -- a collection of the wrong elements; a kind error; not what the loop goes through
      fired src (diag 2 17 (Just 83865) (mismatchMsg "[Int]" "Int")) @?= []
      fired src (diag 2 17 (Just 25897) ("• Couldn't match kind ‘k’ with ‘Type’\n  Expected: t1 a1\n    Actual: t a")) @?= []
      fired src (diag 3 9 (Just 83865) (mismatchMsg "t2 Int" "Int")) @?= []
  , testCase "tuple-argument" $ do
      let src = "let a = add(1, 2)\nlet b = plus((1, 2))\nlet c = plus(1)\n"
          many n = mismatchMsg "t1 -> Int" "Int" <> "\n• The function ‘add’ is applied to two " <> n <> " arguments,\n    but its type ‘(Int, Int) -> Int’ has only one"
          few = mismatchMsg "Int" "Int -> Int" <> "\n• Probable cause: ‘plus’ is applied to too few arguments"
      fired src (diag 1 9 (Just 83865) (many "value")) @?= ["tuple-argument"]
      fired src (diag 1 9 (Just 83865) (many "visible")) @?= ["tuple-argument"]
      assertBool "the text" ("`add((1, 2))`" `T.isInfixOf` hintText' src (diag 1 9 Nothing (many "value")))
      fired src (diag 2 9 (Just 83865) few) @?= ["tuple-argument"]
      assertBool "the text" ("`plus(1, 2)`" `T.isInfixOf` hintText' src (diag 2 9 Nothing few))
      -- a function without a tuple among its parameters; one argument that is no tuple
      fired src (diag 1 9 (Just 83865) (mismatchMsg "t1 -> Int" "Int" <> "\n• The function ‘add’ is applied to two value arguments,\n    but its type ‘Int -> Int’ has only one")) @?= []
      fired src (diag 3 9 (Just 83865) few) @?= []
      -- a tuple that is one of several parameters: no call is spelled out
      let scale = mismatchMsg "t0 -> Int" "Int" <> "\n• The function ‘add’ is applied to two value arguments,\n    but its type ‘Int -> (Int, Int) -> Int’ has only two"
      assertBool "the text" ("`f(a, (b, c))`" `T.isInfixOf` hintText' src (diag 1 9 Nothing scale))
  , testCase "if-without-else" $ do
      let src = "fn f(x: Int): IO<()> {\n  if (x > 0) { 5 }\n  if (x > 1) { getLine() }\n  if (x > 2) { x } else { pure(()) }\n  pure(())\n}\n"
          added = "• Couldn't match type ‘()’ with ‘[Char]’\n  Expected: String\n    Actual: ()\n• In the first argument of ‘pure’, namely ‘()’\n  In the expression: pure ()"
      fired src (diag 2 16 (Just 39999) "• No instance for ‘Num (IO ())’ arising from the literal ‘5’") @?= ["if-without-else"]
      fired src (diag 2 16 (Just 83865) (mismatchMsg "m0 ()" "Int")) @?= ["if-without-else"]
      assertBool "the text" ("`5` is a value" `T.isInfixOf` hintText' src (diag 2 16 Nothing (mismatchMsg "IO ()" "Int")))
      -- behind the tokens of the line, where the translation has its `else`
      fired src (diag 3 44 (Just 83865) added) @?= ["if-without-else"]
      -- an `if` with `else`; another message at the same place; not the last statement of the block
      fired src (diag 4 16 (Just 83865) (mismatchMsg "IO ()" "Int")) @?= []
      fired src (diag 2 16 (Just 83865) (mismatchMsg "Bool" "Int")) @?= []
      fired src (diag 2 7 (Just 83865) (mismatchMsg "m0 ()" "Int")) @?= []
  , testCase "ambiguous-field" $ do
      let src = "data A { name: String }\ndata B { name: String, size: Int }\nfn f(a: A): A = { ...a, name = \"x\" }\nfn g(b) = { ...b, name = \"x\" }\nlet h = B { name = \"x\", size = 1 }\n"
          warning line col text = (diag line col (Just 2256) text) { ghcSeverity = GhcWarning, ghcFlags = ["ambiguous-fields"] }
          old = "The record update a {name = \"x\"} with type A is ambiguous.\nThis will not be supported by -XDuplicateRecordFields in future releases of GHC."
          new = "Ambiguous record update with parent type constructor ‘A’.\nThis type-directed disambiguation mechanism will not be supported by -XDuplicateRecordFields in future releases of GHC."
      fired src (warning 3 25 old) @?= ["ambiguous-field"]
      fired src (warning 3 25 new) @?= ["ambiguous-field"]
      assertBool "the field" ("a field `name`" `T.isInfixOf` hintText' src (warning 3 25 old))
      assertBool "the warning" ("warns that a future version will not" `T.isInfixOf` hintText' src (warning 3 25 new))
      fired src (diag 4 16 (Just 99339) "• Record update is ambiguous, and requires a type signature\n• In the expression: b {name = \"x\"}") @?= ["ambiguous-field"]
      fired src (diag 4 16 (Just 99339) "• Ambiguous record update with field ‘name’\n  This field appears in both datatypes ‘A’ and ‘B’") @?= ["ambiguous-field"]
      assertBool "the signature" ("A signature that gives the type" `T.isInfixOf` hintText' src (diag 4 16 Nothing "• Record update is ambiguous, and requires a type signature"))
      assertBool "the field of the record" ("a field `name`" `T.isInfixOf` hintText' src (diag 4 16 Nothing "• Record update is ambiguous, and requires a type signature"))
      -- the warning about a selector; another warning in an update; a construction, which is no update
      fired src (warning 3 25 "The field ‘name’ belonging to type A is ambiguous.") @?= []
      fired src ((diag 3 25 (Just 40910) "Defined but not used: ‘name’") { ghcSeverity = GhcWarning, ghcFlags = ["unused-top-binds"] }) @?= []
      fired src (warning 5 13 old) @?= []
  , testCase "block-value" $ do
      let src = "fn f(n: Int): IO<Int> {\n  putStrLn(\"x\")\n  n\n}\nfn g(xs: [Int]): IO<()> {\n  for (let x <- xs) {\n    print(x)\n    x\n  }\n  pure(())\n}\nfn h(n: Int): IO<Int> = n\n"
      fired src (diag 3 3 (Just 83865) (mismatchMsg "IO Int" "Int")) @?= ["block-value"]
      assertBool "the text" ("`pure(n)`" `T.isInfixOf` hintText' src (diag 3 3 Nothing (mismatchMsg "IO Int" "Int")))
      -- a type GHC has not found; a statement that is not the last; the body of a loop; no block
      fired src (diag 3 3 (Just 83865) (mismatchMsg "IO b1" "Int")) @?= []
      fired src (diag 2 3 (Just 83865) (mismatchMsg "IO Int" "Int")) @?= []
      fired src (diag 8 5 (Just 83865) (mismatchMsg "IO ()" "Int")) @?= []
      fired src (diag 12 25 (Just 83865) (mismatchMsg "IO Int" "Int")) @?= []
  , testCase "pure-block" $ do
      let src = "fn f(x: Int): Int {\n  print(x)\n  let y = x\n  x + y\n}\n"
      fired src (diag 2 3 (Just 83865) (mismatchMsg "Int" "IO b1")) @?= ["pure-block"]
      fired src (diag 2 3 (Just 83865) (mismatchMsg "Int" "m0 b0")) @?= ["pure-block"]
      -- an action of another type than the block's
      fired src (diag 2 3 (Just 83865) (mismatchMsg "Int" "IO ()")) @?= []
      assertBool "the text" ("the type `Int` expected here" `T.isInfixOf` hintText' src (diag 2 3 Nothing (mismatchMsg "Int" "m0 b0")))
      -- the last statement; a definition
      fired src (diag 4 3 (Just 83865) (mismatchMsg "Int" "m0 b0")) @?= []
      fired src (diag 3 3 (Just 83865) (mismatchMsg "Int" "m0 b0")) @?= []
  , testCase "interpolation" $ do
      let src = "fn f(n: Int, s: String): String = \"n = ${n}, ${shout(s, n)}\" ++ show(n)\n"
          msg = "• Couldn't match type ‘Int’ with ‘[Char]’\n  Expected: String\n    Actual: Int\n• In the second argument of ‘(<>)’, namely ‘n’"
      fired src (diag 1 42 (Just 83865) msg) @?= ["interpolation"]
      fired src (diag 1 48 (Just 83865) msg) @?= ["interpolation"]
      assertBool "the text" ("write `#{n}`" `T.isInfixOf` hintText' src (diag 1 42 Nothing msg))
      -- `#{n}` is shown: the message is about something else
      fired "fn f(n: Int): Int = \"n = #{n}, ${n}\"\n" (diag 1 28 (Just 83865) msg) @?= []
      fired "fn f(n: Int): Int = \"n = #{n}, ${n}\"\n" (diag 1 34 (Just 83865) msg) @?= ["interpolation"]
      -- inside an inserted expression; outside of the string; another message
      fired src (diag 1 54 (Just 83865) msg) @?= []
      fired src (diag 1 68 (Just 83865) msg) @?= []
      fired src (diag 1 42 (Just 83865) (mismatchMsg "String" "Int")) @?= []
  , testCase "return-value" $ do
      let src = "fn f(n: Int): IO<Int> {\n  if (n > 3) { return 0 }\n  if (n > 2) { return n + 1 }\n  pure(n)\n}\n"
          number = "• No instance for ‘Num (IO Int)’ arising from the literal ‘0’\n• In the expression: 0"
      fired src (diag 2 23 (Just 39999) number) @?= ["return-value"]
      fired src (diag 2 23 Nothing "• No instance for (Num (IO Int)) arising from the literal ‘0’") @?= ["return-value"]
      fired src (diag 3 23 (Just 83865) (mismatchMsg "IO Int" "Int")) @?= ["return-value"]
      assertBool "the text" ("`return pure(n + 1)`" `T.isInfixOf` hintText' src (diag 3 23 Nothing (mismatchMsg "IO Int" "Int")))
      -- a number where no action is expected; types that are not `m a` and `a`; not at a `return`
      fired src (diag 2 23 (Just 39999) "• No instance for ‘Num Bool’ arising from the literal ‘0’") @?= []
      fired src (diag 3 23 (Just 83865) (mismatchMsg "Maybe Int" "Bool")) @?= []
      fired src (diag 4 8 (Just 83865) (mismatchMsg "IO Int" "Int")) @?= []
  , testCase "single-quotes" $ do
      let src = "let a = 'hello' ++ \"x\"\nlet b = 'show\nlet c = ''Int\n"
          msg = "• Not in scope: ‘hello'’\n• In the Template Haskell quotation 'hello'"
      fired src (diag 1 9 (Just 76037) msg) @?= ["single-quotes"]
      assertBool "the text" ("`\"hello\"`" `T.isInfixOf` hintText' src (diag 1 9 Nothing msg))
      -- a quotation of a name that has no tick at its end; of a type
      fired src (diag 2 9 (Just 76037) "• Not in scope: ‘show’\n• In the Template Haskell quotation 'show") @?= []
      fired src (diag 3 9 (Just 76037) "• Not in scope: type constructor or class ‘Int’\n• In the Template Haskell quotation ''Int") @?= []
  , testCase "let-bind" $ do
      let src = "fn main(): IO<()> {\n  let line = getLine()\n  let n = length(line)\n  let w = words\n  putStrLn(line)\n  print(n)\n  print(w)\n}\n"
          expectedActual e a = "• Couldn't match type: " <> a <> "\n                 with: " <> e <> "\n  Expected: " <> e <> "\n    Actual: " <> a
      fired src (diag 5 12 (Just 83865) (expectedActual "String" "IO String")) @?= ["let-bind"]
      fired src (diag 5 12 Nothing (mismatchMsg "[Char]" "IO String")) @?= ["let-bind"]
      fired src (diag 5 12 Nothing (mismatchMsg "Maybe Int" "StateT Int IO (Maybe Int)")) @?= ["let-bind"]
      -- the JSON spelling of the quotation marks
      fired src (diag 5 12 Nothing "Couldn't match expected type `String' with actual type `IO String'") @?= ["let-bind"]
      assertBool "names both forms" ("`let line <- getLine()`" `T.isInfixOf` hintText' src (diag 5 12 Nothing (mismatchMsg "String" "IO String")))
      -- the types are not `m a` and `a`
      fired src (diag 6 9 (Just 83865) (mismatchMsg "String" "Int")) @?= []
      fired src (diag 5 12 (Just 83865) (mismatchMsg "Int" "Maybe String")) @?= []
      -- bound to something that is not a call
      fired src (diag 7 9 (Just 83865) (mismatchMsg "String" "IO String")) @?= []
      -- not a mismatch; not at the variable
      fired src (diag 5 12 (Just 88464) "Variable not in scope: line") @?= []
      fired src (diag 5 3 (Just 83865) (mismatchMsg "String" "IO String")) @?= []
      -- a variable bound with `<-`
      fired "fn main(): IO<()> {\n  let line <- getLine()\n  putStrLn(line)\n}\n" (diag 3 12 Nothing (mismatchMsg "String" "IO String")) @?= []
  , testCase "empty-call" $ do
      let src = "fn total(): Int = bump() + 1\nfn other(): Int = bump(2) + twice\n"
          few = mismatchMsg "Int" "Int -> Int" <> "\n• Probable cause: ‘bump’ is applied to too few arguments"
      fired src (diag 1 19 (Just 83865) few) @?= ["empty-call"]
      fired src (diag 1 19 Nothing (mismatchMsg "Int" "a -> Int")) @?= ["empty-call"]
      assertBool "the text" ("`bump(())`" `T.isInfixOf` hintText' src (diag 1 19 Nothing few))
      -- a call with arguments; a name without parentheses; another kind of mismatch
      fired src (diag 2 19 (Just 83865) few) @?= []
      fired src (diag 2 29 (Just 83865) few) @?= []
      fired src (diag 1 19 (Just 83865) (mismatchMsg "Int" "Bool")) @?= []
  , testCase "field-access" $ do
      let src = "fn n(xs: [Int]): Int = xs.length + f(xs).size\n"
          missing = "• No instance for ‘GHC.Records.HasField \"length\" [Int] Int’\n    arising from selecting the field ‘length’"
      fired src (diag 1 24 (Just 39999) missing) @?= ["field-access"]
      fired src (diag 1 24 Nothing "• No instance for (GHC.Records.HasField \"length\" [Int] Int)") @?= ["field-access"]
      fired src (diag 1 36 (Just 39999) missing) @?= ["field-access"]
      assertBool "the text" ("`length(xs)`" `T.isInfixOf` hintText' src (diag 1 24 Nothing missing))
      -- another instance; not at a field access
      -- a receiver in brackets: the span begins one column early
      fired "let n = [1, 2, 3].length\n" (diag 1 8 (Just 39999) missing) @?= ["field-access"]
      fired src (diag 1 24 (Just 39999) "• No instance for ‘Show (Int -> Int)’") @?= []
      fired "fn n(xs: [Int]): Int = getField(xs)\n" (diag 1 24 (Just 39999) missing) @?= []
  , testCase "operator-name" $ do
      let src = "fn f(a: Int, b: Int): Bool = a !== b && a %% b && a === b\nfn g(a: Int): Int = a % 2\n"
          scope op = "Variable not in scope: (" <> op <> ") :: Int -> Int -> Bool"
      fired src (diag 1 32 (Just 88464) (scope "!==")) @?= ["operator-name"]
      fired src (diag 1 53 (Just 88464) (scope "===")) @?= ["operator-name"]
      fired src (diag 2 23 Nothing (scope "%")) @?= ["operator-name"]
      hintText' src (diag 1 32 Nothing (scope "!==")) @?= "inequality is `!=`."
      -- an operator without another name; a name; an operator elsewhere
      fired src (diag 1 43 (Just 88464) (scope "%%")) @?= []
      fired src (diag 1 30 (Just 88464) "Variable not in scope: a") @?= []
      fired src (diag 1 38 (Just 88464) (scope "!==")) @?= []
  , testCase "string-plus" $ do
      let src = "fn greet(name: String): String = \"hello \" + name\nfn add(a: Int): Int = a + \"1\" - \"2\"\nfn cat(xs: [Int]): [Int] = xs - xs\n"
          noInstance t = "• No instance for ‘Num " <> t <> "’ arising from a use of ‘+’"
          literal = "• Couldn't match type ‘[Char]’ with ‘Int’\n  Expected: Int\n    Actual: String"
      fired src (diag 1 43 (Just 39999) (noInstance "String")) @?= ["string-plus"]
      fired src (diag 1 43 Nothing "• No instance for (Num [Char]) arising from a use of ‘+’") @?= ["string-plus"]
      fired src (diag 1 43 Nothing (noInstance "[Int]")) @?= ["string-plus"]
      fired src (diag 2 27 (Just 83865) literal) @?= ["string-plus"]
      -- a type that is not text or a list; another operator; a literal that is not beside `+`
      fired src (diag 1 43 (Just 39999) (noInstance "(Int -> Int)")) @?= []
      fired src (diag 3 31 (Just 39999) "• No instance for ‘Num [Int]’ arising from a use of ‘-’") @?= []
      fired src (diag 2 33 (Just 83865) literal) @?= []
  , testCase "constraint-arrow" $ do
      let src = "fn apply(f: Int => Int, x: Int): Int = f(x)\nfn shown(x: Int, y: Maybe): Int = 1\n"
          msg = "• Expected a constraint, but ‘Int’ is a type\n• In the type signature: apply :: (Int => Int) -> Int"
      fired src (diag 1 13 (Just 83865) msg) @?= ["constraint-arrow"]
      assertBool "the text" ("`Int -> Int`" `T.isInfixOf` hintText' src (diag 1 13 Nothing msg))
      -- to the right of the arrow; outside of it; another message
      fired src (diag 1 20 (Just 83865) "• Expected a constraint, but ‘Int’ is a type") @?= []
      fired src (diag 1 41 (Just 83865) msg) @?= []
      fired src (diag 2 21 (Just 83865) "• Expecting one more argument to ‘Maybe’") @?= []
  , testCase "kind-annotation" $ do
      let src = "fn showIt<a: Show, b>(x: a, y: b): Maybe = show(x)\n"
          msg = "• Expecting one more argument to ‘Show’\n  Expected a type, but ‘Show’ has kind ‘* -> Constraint’"
      fired src (diag 1 14 (Just 83865) msg) @?= ["kind-annotation"]
      assertBool "the text" ("`where Show<a>`" `T.isInfixOf` hintText' src (diag 1 14 Nothing msg))
      -- a kind error in an annotation, not in the binder list; another message in the list
      fired src (diag 1 36 (Just 83865) "• Expecting one more argument to ‘Maybe’") @?= []
      fired src (diag 1 14 (Just 76037) "Not in scope: type constructor or class ‘Show’") @?= []
  , testCase "binder-list" $ do
      let src = "fn pair<a>(x: a, y: b): (a, b) = (x, y)\nfn loose(x: c): c = x\nlet sig: forall<a> a -> b = f\n"
          msg v = "Not in scope: type variable ‘" <> v <> "’"
      fired src (diag 1 21 (Just 76037) (msg "b")) @?= ["binder-list"]
      fired src (diag 1 21 Nothing "Not in scope: type variable `b'") @?= ["binder-list"]
      assertBool "the text" ("`<a, b>`" `T.isInfixOf` hintText' src (diag 1 21 Nothing (msg "b")))
      -- a function without a binder list; the annotation of a `let`; a variable the list has
      fired src (diag 2 13 (Just 76037) (msg "c")) @?= []
      fired src (diag 3 25 (Just 76037) (msg "b")) @?= []
      fired src (diag 1 15 (Just 76037) (msg "a")) @?= []
  , testCase "trailing-block" $ do
      let src = "fn older(p: P, age: Int): P = p { age }\nfn run(c: Bool): IO<()> = when(c) { step() }\nfn make(): P = P { age = 1 }\n"
          msg = mismatchMsg "Int -> P" "P" <> "\n• The function ‘p’ is applied to one value argument,\n    but its type ‘P’ has none"
          msg912 = mismatchMsg "Int -> P" "P" <> "\n• The function ‘p’ is applied to one visible argument,\n    but its type ‘P’ has none"
      fired src (diag 1 31 (Just 83865) msg) @?= ["trailing-block"]
      fired src (diag 1 31 (Just 83865) msg912) @?= ["trailing-block"]
      fired src (diag 1 31 Nothing (mismatchMsg "P" "t0" <> "\n• Possible cause: ‘p’ is applied to too many arguments")) @?= ["trailing-block"]
      assertBool "the text" ("`{ ...p, field = value }`" `T.isInfixOf` hintText' src (diag 1 31 Nothing msg))
      -- a trailing block after a call with arguments; record construction; another mismatch
      fired src (diag 2 27 (Just 83865) msg) @?= []
      fired src (diag 3 16 (Just 83865) msg) @?= []
      fired src (diag 1 31 (Just 83865) (mismatchMsg "Int" "P")) @?= []
  , testCase "hole" $ do
      let src = "fn incs(xs: [Int]): [Int] = map(_ + 1, xs)\nfn k(xs: [Int]): [Int] = map(_named, xs)\n"
          found = "• Found hole: _ :: Int -> Int\n• In the first argument of ‘(+)’, namely ‘_’"
      fired src (diag 1 33 (Just 88464) found) @?= ["hole"]
      assertBool "the text" ("`x => x + 1`" `T.isInfixOf` hintText' src (diag 1 33 Nothing found))
      -- a named hole; another message at the `_`
      fired src (diag 2 30 (Just 88464) "• Found hole: _named :: Int -> Int") @?= []
      fired src (diag 1 33 (Just 83865) (mismatchMsg "Int" "Bool")) @?= []
  , testCase "extension" $ do
      let src = "fn f(x: Int): Int = x\n"
      hintText' src (diag 1 5 Nothing "Illegal thing\nSuggested fix: Perhaps you intended to use MagicHash") @?=
        "the language extensions of curly are fixed and `MagicHash` is not one of them: write what needs it in a Haskell module of the same package."
      fired src (diag 1 5 Nothing "Enable any of the following extensions: ImplicitParams, Arrows") @?= ["extension"]
      assertBool "curly.toml" ("curly.toml" `T.isInfixOf` hintText' src (diag 1 5 Nothing "Perhaps you intended to use OverloadedStrings"))
      -- a message that only mentions a word, or names no extension
      fired src (diag 1 5 Nothing "Not in scope: data constructor ‘MagicHash’") @?= []
      fired src (diag 1 5 Nothing "Perhaps you intended to use Foo") @?= []
  , testCase "not-stock-derivable" $ do
      let src = "newtype Age(Int) deriving Show, Num\n"
          msg = "• Can't make a derived instance of\n    ‘Num Age’ with the stock strategy:\n    ‘Num’ is not a stock derivable class (Eq, Show, etc.)"
      fired src (diag 1 33 (Just 158) msg) @?= ["not-stock-derivable"]
      fired src (diag 1 33 Nothing "• No instance for ‘Num Age’") @?= []
  , testCase "failed-pattern" $ do
      let src = "fn f(m: Maybe<Int>): Int {\n  let Just(x) = m\n  x\n}\nlet g = match (m) { Just(x) -> x }\nlet h = (Just(x)) => x\n"
          at l c = (diag l c (Just 62161) "Pattern match(es) are non-exhaustive") { ghcSeverity = GhcWarning, ghcFlags = ["incomplete-uni-patterns"] }
      fired src (at 2 7) @?= ["failed-pattern"]
      fired src (at 2 7) { ghcFlags = ["incomplete-patterns"] } @?= []
      -- the parameter of a lambda on the right of a `let` is not the pattern of the `let`
      fired src (at 6 9) @?= []
  , testCase "tuple-parameter" $ do
      let src = "let v = map((a, b) => a + b, xs)\nlet w = map(p => fst(p), xs)\nlet s = sortBy((a, b) => compare(fst(a), b), xs)\n"
          msg = mismatchMsg "Int" "(Int, Int) -> (Int, Int)"
      fired src (diag 1 13 (Just 83865) msg) @?= ["tuple-parameter"]
      assertBool "the text" ("`((a, b)) => …`" `T.isInfixOf` hintText' src (diag 1 13 Nothing msg))
      -- one parameter; types without a tuple
      fired src (diag 2 13 (Just 83865) msg) @?= []
      fired src (diag 1 13 (Just 83865) (mismatchMsg "Int" "Bool")) @?= []
      -- a tuple in the body of a function of two parameters that is right
      fired src (diag 3 42 (Just 83865) (mismatchMsg "Int" "(Int, String)")) @?= []
  , testCase "tuple-parameter: GHC counts the parameters of the lambda" $ do
      let src = "let a = map((n, name) => name ++ show(n), pairs)\nlet b = foldr((n, _, acc) => n + acc, 0, pairs)\nlet c = forM_(pairs) { (n, name) =>\n  print(n)\n}\nlet d = foldr((x, acc, more) => x, 0, xs)\n"
          counted lam n ty k = mismatchMsg "[Char]" "[Char] -> [Char]" <> "\n• The lambda expression ‘" <> lam <> "’\n  has " <> n <> " arguments,\n    but its type ‘" <> ty <> "’ has only " <> k
          two = counted "\\ n name -> name ++ show n" "two value" "(Int, String) -> [Char]" "one"
      fired src (diag 1 13 (Just 83865) two) @?= ["tuple-parameter"]
      -- GHC 9.12 says `visible`
      fired src (diag 1 13 (Just 83865) (counted "\\ n name -> ..." "two visible" "(Int, String) -> String" "one")) @?= ["tuple-parameter"]
      assertBool "the text" ("`((n, name)) => …`" `T.isInfixOf` hintText' src (diag 1 13 Nothing two))
      -- the parameters of a trailing block
      fired src (diag 3 24 (Just 83865) (counted "\\ n name -> ..." "two value" "(Int, String) -> IO b0" "one")) @?= ["tuple-parameter"]
      -- a tuple beside another parameter
      let three = counted "\\ n _ acc -> n + acc" "three value" "(Int, String) -> Int -> Int" "two"
      assertBool "the text" ("`((n, _), acc) => …`" `T.isInfixOf` hintText' src (diag 2 15 Nothing three))
      -- the list is of something whose type is open: a tuple is possible
      fired src (diag 1 13 (Just 83865) (counted "\\ n name -> ..." "two value" "a -> [Char]" "one")) @?= ["tuple-parameter"]
      -- a parameter too many where the type has no tuple, or no tuple of that size
      fired src (diag 1 13 (Just 83865) (counted "\\ n name -> ..." "two value" "Int -> [Char]" "one")) @?= []
      fired src (diag 6 15 (Just 83865) (counted "\\ x acc more -> x" "three value" "(Int, Int, Int) -> Int -> Int" "two")) @?= []
      fired src (diag 2 15 (Just 83865) (counted "\\ n _ acc -> n + acc" "three value" "Int -> Int -> Int" "two")) @?= []
  , testCase "tuple-parameter: the error is where the result of the call is used" $ do
      let src = T.unlines
            [ "fn f(pairs: [(Int, String)]): IO<()> {"
            , "  print(map((n, name) => name ++ show(n), pairs))"
            , "  let labels = map((n, name) => name ++ show(n), pairs)"
            , "  print(labels)"
            , "  mapM_(print, pairs |> map((n, name) => name))"
            , "  for (let l <- map((n, name) => name, pairs)) {"
            , "    putStrLn(l)"
            , "  }"
            , "  forM_(pairs) { (n, name) => print(n) }"
            , "  print(map((k, v) => k ++ v, pairs))"
            , "  print(zipWith((x, y) => x + y, pairs))"
            , "  print(foldr((x, acc) => x + acc, 0))"
            , "  print(Map.foldrWithKey((k, v, acc) => v + acc, 0))"
            , "  print(map(p => fst(p), pairs))"
            , "  print(other)"
            , "}" ]
          noShow t = "• No instance for ‘Show (" <> t <> ")’\n    arising from a use of ‘print’\n    (maybe you haven't applied a function to enough arguments?)"
          function = "• Couldn't match type: [Char] -> [Char]\n                 with: [Char]\n  Expected: String\n    Actual: [Char] -> [Char]"
          tuples = "• Couldn't match type: (Int, String)\n                 with: [Char]\n  Expected: [[Char]]\n    Actual: [(Int, String)]"
      -- a missing instance for a function: at the call around the call, at a name it was given, at a function next to it
      fired src (diag 2 3 (Just 39999) (noShow "[Char] -> [Char]")) @?= ["tuple-parameter"]
      fired src (diag 2 3 Nothing "• No instance for (Show ([Char] -> [Char]))\n    arising from a use of ‘print’") @?= ["tuple-parameter"]
      fired src (diag 4 3 (Just 39999) (noShow "[Char] -> [Char]")) @?= ["tuple-parameter"]
      fired src (diag 5 9 (Just 39999) (noShow "p0 -> p0")) @?= ["tuple-parameter"]
      assertBool "the text" ("`(n, name) => …`, which is passed to `map`, is a function of 2 parameters" `T.isInfixOf` hintText' src (diag 2 3 Nothing (noShow "[Char] -> [Char]")))
      assertBool "the text" ("`((n, name)) => …`" `T.isInfixOf` hintText' src (diag 2 3 Nothing (noShow "[Char] -> [Char]")))
      -- a function where a value is expected, at a name from a `let` or a `for`
      fired src (diag 4 9 (Just 83865) function) @?= ["tuple-parameter"]
      fired src (diag 7 14 (Just 83865) function) @?= ["tuple-parameter"]
      -- tuples where the first parameter of the lambda is expected, at the argument beside it
      fired src (diag 10 31 (Just 83865) tuples) @?= ["tuple-parameter"]
      -- functions of two parameters that are right: `zipWith`, `foldr` and `foldrWithKey` call theirs with two and three values
      fired src (diag 11 3 (Just 39999) (noShow "[Int] -> [Int]")) @?= []
      fired src (diag 12 3 (Just 39999) (noShow "t0 b0 -> b0")) @?= []
      fired src (diag 13 3 (Just 39999) (noShow "Map k0 b0 -> b0")) @?= []
      fired src (diag 11 34 (Just 83865) tuples) @?= []
      -- a lambda of one parameter; no lambda at all; another message at such a call
      fired src (diag 14 3 (Just 39999) (noShow "[Char] -> [Char]")) @?= []
      fired src (diag 15 3 (Just 39999) (noShow "[Char] -> [Char]")) @?= []
      fired src (diag 2 3 (Just 39999) "• No instance for ‘Show Thing’ arising from a use of ‘print’") @?= []
      fired src (diag 2 3 (Just 83865) (mismatchMsg "IO ()" "Maybe ()")) @?= []
      fired src (diag 10 31 (Just 83865) (mismatchMsg "[[Char]]" "[Int]")) @?= []
  , testCase "trailing-return" $ do
      let src = T.unlines
            [ "fn firstBig(xs: [Int]): IO<Int> {"
            , "  forM_(xs) { x => if (x > 3) { return pure(x) } }"
            , "  forM_(xs) { x =>"
            , "    if (x > 3) { return pure(x) }"
            , "    print(x)"
            , "  }"
            , "  mapM_(x => { if (x > 3) { return pure(x) } }, xs)"
            , "  withFile(path) { h => if (c) { return pure(1) } }"
            , "  if (null(xs)) { return pure(1) }"
            , "  forM_(xs) { x => if (x > 3) { print(x) } }"
            , "  for (let x <- xs) {"
            , "    if (x > 3) { return pure(x) }"
            , "  }"
            , "  pure(0)"
            , "}" ]
          added = "• Couldn't match expected type ‘Int’ with actual type ‘()’\n• In the first argument of ‘pure’, namely ‘()’\n  In the expression: pure ()\n  In the expression: if (x > 3) then pure x else pure ()"
          later = "• Couldn't match type ‘()’ with ‘Int’\n  Expected: IO Int\n    Actual: IO ()\n• In the expression: print x"
      -- behind the tokens of the line, where the `else` is: after the `}` of the block, and after the `}` of the `if`
      fired src (diag 2 63 (Just 83865) added) @?= ["trailing-return"]
      fired src (diag 4 48 (Just 83865) added) @?= ["trailing-return"]
      fired src (diag 7 63 Nothing added) @?= ["trailing-return"]
      let text' = hintText' src (diag 2 63 Nothing added)
      assertBool "the block" ("ends the block passed to `forM_`, and `firstBig` goes on" `T.isInfixOf` text')
      assertBool "the loop" ("`for (let x <- xs) { … }`" `T.isInfixOf` text')
      assertBool "a lambda" ("ends the lambda it is in" `T.isInfixOf` hintText' src (diag 7 63 Nothing added))
      assertBool "the loop of a lambda" ("`for (let x <- xs) { … }`" `T.isInfixOf` hintText' src (diag 7 63 Nothing added))
      assertBool "no loop" ("use `if` and `for` as statements of the function itself" `T.isInfixOf` hintText' src (diag 8 60 Nothing added))
      -- the statements behind the `if`, which are its other branch
      fired src (diag 5 5 (Just 83865) later) @?= ["trailing-return"]
      -- an `if` of the function itself; a block without `return`; a loop of the function
      fired src (diag 9 40 (Just 83865) added) @?= ["if-without-else"]
      fired src (diag 10 50 (Just 83865) added) @?= ["if-without-else"]
      fired src (diag 12 40 (Just 83865) added) @?= ["if-without-else"]
      -- another mismatch at a statement behind such an `if`
      fired src (diag 5 5 (Just 83865) (mismatchMsg "Int" "String")) @?= []
      fired src (diag 5 5 (Just 83865) "• Couldn't match type ‘IO’ with ‘Maybe’\n  Expected: Maybe Int\n    Actual: IO Int") @?= []
  , testCase "generated-signature" $ do
      let src = "fn f<a>(x: Maybe, y: a): Int = size(y)\nfn sig(x) = 1\n"
          msg name = "• Expecting one more argument to ‘Maybe’\n• In the type signature: " <> name <> " :: forall a. Maybe -> a -> Int"
      fired src (diag 1 12 (Just 83865) (msg "f")) @?= ["generated-signature"]
      assertBool "the text" ("generated from the annotations of `fn f`" `T.isInfixOf` hintText' src (diag 1 12 Nothing (msg "f")))
      -- in the body; a function without annotations; a message without a signature
      fired src (diag 1 32 (Just 83865) (msg "f")) @?= []
      fired src (diag 2 8 (Just 83865) (msg "sig")) @?= []
      fired src (diag 1 12 (Just 83865) "• Expecting one more argument to ‘Maybe’") @?= []
  , testCase "a diagnostic of curly itself gets no hint" $ do
      let src = "fn total(): Int = bump() + 1\n"
          d = diag 1 19 Nothing (mismatchMsg "Int" "Int -> Int")
      fired src d @?= ["empty-call"]
      fired src d { ghcRule = Just "lint/empty-parens" } @?= []
  , testCase "a position outside the file, and a file with syntax errors" $ do
      fired "let x = 1\n" (diag 40 1 Nothing (mismatchMsg "String" "IO String")) @?= []
      fired "fn main( {\n  let a = b()\n  c(a)\n" (diag 3 5 Nothing (mismatchMsg "String" "IO String")) @?= ["let-bind"]
  , testCase "interpolation: at an operand of arithmetic in the inserted expression" $ do
      let src = "fn f(xs: [Int], n: Int, s: String): String = \"${sum(xs)} ${1 + n} ${take(n, s)} ${g(n)}\"\n"
          list = "• Couldn't match type ‘Int’ with ‘[Char]’\n  Expected: [String]\n    Actual: [Int]\n• In the first argument of ‘sum’, namely ‘xs’\n  In the first argument of ‘(<>)’, namely ‘sum xs’"
          operand = "• Couldn't match type ‘Int’ with ‘[Char]’\n  Expected: String\n    Actual: Int\n• In the second argument of ‘(+)’, namely ‘n’\n  In the second argument of ‘(<>)’, namely ‘(1 + n)’"
      fired src (diag 1 53 (Just 83865) list) @?= ["interpolation"]
      assertBool "the text" ("`#{sum(xs)}`" `T.isInfixOf` hintText' src (diag 1 53 Nothing list))
      fired src (diag 1 64 (Just 83865) operand) @?= ["interpolation"]
      assertBool "the text" ("`#{1 + n}`" `T.isInfixOf` hintText' src (diag 1 64 Nothing operand))
      -- an argument of a function that is not arithmetic: its type is its own
      fired src (diag 1 74 (Just 83865) operand) @?= []
      fired src (diag 1 85 (Just 83865) operand) @?= []
      -- a mismatch that is not with the type of the string
      fired src (diag 1 53 (Just 83865) "• Couldn't match type ‘Int’ with ‘Bool’\n  Expected: [Bool]\n    Actual: [Int]\n• In the first argument of ‘(<>)’, namely ‘sum xs’") @?= []
  , testCase "tuple-argument: a constructor of one field" $ do
      let src = "let a: Maybe<(Int, Int)> = Just(1, 2)\nlet b = one(1, 2)\n"
          msg f n ty = "• Couldn't match expected type: t0 -> Maybe (Int, Int)\n              with actual type: Maybe a0\n• The function ‘" <> f <> "’ is applied to two " <> n <> " arguments,\n    but its type ‘" <> ty <> "’ has only one"
      fired src (diag 1 28 (Just 83865) (msg "Just" "value" "a0 -> Maybe a0")) @?= ["tuple-argument"]
      fired src (diag 1 28 (Just 83865) (msg "Just" "visible" "a -> Maybe a")) @?= ["tuple-argument"]
      assertBool "the text" ("`Just((1, 2))`" `T.isInfixOf` hintText' src (diag 1 28 Nothing (msg "Just" "value" "a0 -> Maybe a0")))
      -- a constructor whose field is not of any type; a function
      fired src (diag 1 28 (Just 83865) (msg "Just" "value" "Int -> Maybe Int")) @?= []
      fired src (diag 2 9 (Just 83865) (msg "one" "value" "a0 -> a0")) @?= []
  , testCase "tuple-pattern" $ do
      let src = "fn f(m: Maybe<(Int, Int)>): Int = match (m) {\n  Just(a, b) -> a + b\n  Nothing -> 0\n}\nfn g(Just(x)) = x\n"
          msg what = "• The " <> what <> " ‘Just’ should have 1 argument, but has been given 2\n• In the pattern: Just a b"
      fired src (diag 2 3 Nothing (msg "constructor")) @?= ["tuple-pattern"]
      fired src (diag 2 3 (Just 27346) (msg "data constructor")) @?= ["tuple-pattern"]
      assertBool "the text" ("`Just((a, b))`" `T.isInfixOf` hintText' src (diag 2 3 Nothing (msg "constructor")))
      -- a constructor of two fields with three; a pattern with one part
      fired src (diag 2 3 Nothing "• The constructor ‘P’ should have 2 arguments, but has been given 3") @?= []
      fired src (diag 5 6 Nothing (msg "constructor")) @?= []
  , testCase "where-constraint" $ do
      let src = "fn same<a>(p: (a, a)): Bool = fst(p) == snd(p)\nlet both: (a, a) -> Bool = p => fst(p) == snd(p)\n"
          msg inst name = "• No instance for " <> inst <> " arising from a use of ‘==’\n  Possible fix:\n    add (Eq a) to the context of\n      the type signature for:\n        " <> name <> " :: forall a. (a, a) -> Bool\n• In the expression: fst p == snd p"
      fired src (diag 1 38 (Just 39999) (msg "‘Eq a’" "same")) @?= ["where-constraint"]
      fired src (diag 1 38 Nothing (msg "(Eq a)" "same")) @?= ["where-constraint"]
      assertBool "the text" ("`fn same(…): T where Eq<a> = …`" `T.isInfixOf` hintText' src (diag 1 38 Nothing (msg "‘Eq a’" "same")))
      assertBool "a let" ("`let both: T where Eq<a> = …`" `T.isInfixOf` hintText' src (diag 2 40 Nothing (msg "‘Eq a’" "both")))
      -- the signature of another declaration; a message without the advice
      fired src (diag 1 38 (Just 39999) (msg "‘Eq a’" "other")) @?= []
      fired src (diag 1 38 (Just 39999) "• No instance for ‘Eq a’ arising from a use of ‘==’") @?= []
  , testCase "import-constructors" $ do
      let src = "import Acct { Account }\nlet a = Account { owner = \"a\" }\n"
          old = "Not in scope: data constructor ‘Account’\nSuggested fix:\n  Perhaps you want to add ‘Account’ to the import list\n  in the import of ‘Acct’ (a.curly:1:1-22)."
          new = "• Illegal term-level use of the type constructor ‘Account’\n• imported from ‘Acct’ at a.curly:1:15-21\n• Add ‘Account’ to the import list in the import of ‘Acct’\n  (at a.curly:1:1-22)."
      fired src (diag 2 9 (Just 76037) old) @?= ["import-constructors"]
      fired src (diag 2 9 Nothing old) @?= ["import-constructors"]
      fired src (diag 2 19 (Just 1928) new) @?= ["import-constructors"]
      assertBool "the text" ("`Account(..)`" `T.isInfixOf` hintText' src (diag 2 9 Nothing old))
      -- a constructor no import has; a variable
      fired src (diag 2 9 (Just 76037) "Not in scope: data constructor ‘Account’") @?= []
      fired src (diag 2 9 (Just 88464) "Variable not in scope: account\nSuggested fix:\n  Perhaps you want to add ‘account’ to the import list\n  in the import of ‘Acct’ (a.curly:1:1-22).") @?= []
  , testCase "unused-result" $ do
      let src = "fn f(a: Int): IO<()> {\n  withdraw(a, 1)\n  print(a)\n}\n"
          at l c = (diag l c (Just 81995) "A do-notation statement discarded a result of type ‘Int’\nSuggested fix:\n  Suppress this warning by saying ‘_ <- withdraw a 1’") { ghcSeverity = GhcWarning, ghcFlags = ["unused-do-bind"] }
      fired src (at 2 3) @?= ["unused-result"]
      assertBool "the text" ("`let _ <- withdraw(a, 1)`" `T.isInfixOf` hintText' src (at 2 3))
      -- not at a statement; another warning there
      fired src (at 2 12) @?= []
      fired src ((at 2 3) { ghcFlags = ["type-defaults"], ghcMessage = "Defaulting the type variable ‘a0’ to type ‘Integer’" }) @?= []
  , testCase "renderHint" $
      renderHint (Hint "hint/x" "text") @?= "curly: text"
  ]
