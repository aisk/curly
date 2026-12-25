-- |
-- Golden tests of the emitter.
--
-- * The example files (@test/data/examples/*.curly@) that parse without a
--   diagnostic, each next to the expected Haskell
--   (@test/golden/emit/NAME.hs@).
-- * The cells of @test/data/cells.txt@, each in the first wrapping that
--   makes it a complete file ("ExampleTests"), all in one golden file.
-- * Larger programs (@test/golden/emit/extra/*.curly@) for what the examples
--   do not show: tabs, characters outside the BMP, function heads over
--   several lines, splices, and so on.
--
-- Every output also goes through the invariant checker ("Curly.Check") and
-- must come out without a violation.
module EmitTests
  ( emitTests
  , emitText
  , extraInputs
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (listDirectory)
import System.FilePath (takeExtension, (-<.>), (</>))
import Test.Tasty
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit

import Curly.Check
import Curly.Diagnostic
import Curly.Emit
import Examples
import ExampleTests (cellExceptions, cellWrappings, emittedExamples)

goldenDir :: FilePath
goldenDir = "test/golden/emit"

-- | Emit a source; a failure is rendered as text so that it shows up in the
-- golden diff.
emitText :: Positions -> FilePath -> Text -> Text
emitText positions name src =
  case emitSource (defaultEmitOptions (T.pack name)) { eoPositions = positions } src of
    (_, Just r) -> erText r
    (diags, Nothing) -> "EMISSION FAILED\n" <> renderDiagnostics name src diags

violations :: Positions -> FilePath -> Text -> [Text]
violations positions name src =
  map (renderViolation name) (checkOutput (CheckOptions (T.pack name) positions) src (emitText positions name src))

assertChecked :: Positions -> FilePath -> Text -> Assertion
assertChecked positions name src = case violations positions name src of
  [] -> pure ()
  vs -> assertFailure (T.unpack (T.unlines vs))

bytes :: Text -> BL.ByteString
bytes = BL.fromStrict . TE.encodeUtf8

-- | The programs of @test/golden/emit/extra@, sorted by name.
extraInputs :: IO [(FilePath, Text)]
extraInputs = do
  names <- sort . filter ((== ".curly") . takeExtension) <$> listDirectory (goldenDir </> "extra")
  mapM (\n -> (,) n . TE.decodeUtf8 <$> BS.readFile (goldenDir </> "extra" </> n)) names

-- The first wrapping of a cell that parses.  The cells under "patterns" are
-- patterns and those under "types" types, so there the cell is tried as one
-- first.
cellSource :: Text -> Text -> Maybe Text
cellSource topic code = case [w | w <- order (cellWrappings code), (_, Just _) <- [emitSource (defaultEmitOptions "cell.curly") w]] of
  (w : _) -> Just w
  [] -> Nothing
  where
    order ws = case (topic, ws) of
      ("patterns", [d, e, s, t, p]) -> [p, d, e, s, t]
      ("types", [d, e, s, t, p]) -> [t, d, e, s, p]
      _ -> ws

emitTests :: [(String, Text)] -> [Cell] -> [(FilePath, Text)] -> TestTree
emitTests examples cellList extras = testGroup "emitter"
  [ testGroup "examples: output (golden)"
      [ goldenVsString name (goldenDir </> (name ++ ".hs")) (pure (bytes (emitText PositionsFull (file name) src)))
      | (name, src) <- blocks ]
  , testGroup "examples: invariants"
      [ testCase name (assertChecked PositionsFull (file name) src) | (name, src) <- blocks ]
  , goldenVsString "cells (golden)" (goldenDir </> "cells.txt") (pure (bytes cellReport))
  , testGroup "cells: invariants"
      [ testCase (T.unpack code) (assertChecked PositionsFull "cell.curly" src) | (_, code, Just src) <- cells ]
  , testCase "cells: every cell outside the listed exceptions is emitted" $
      [code | (_, code, Nothing) <- cells, code `notElem` map fst cellExceptions] @?= []
  , testGroup "programs: output (golden)"
      [ goldenVsString name (goldenDir </> "extra" </> (name -<.> "hs")) (pure (bytes (emitText PositionsFull name src)))
      | (name, src) <- extras ]
  , testGroup "programs: invariants"
      [ testCase name (assertChecked PositionsFull name src) | (name, src) <- extras ]
  , testGroup "diagnostics of the emitter"
      [ testCase (T.unpack rule) $ case emitSource (defaultEmitOptions file') src of
          (diags, Nothing) -> assertBool (show (map diagRule diags)) (rule `elem` map diagRule diags)
          (_, Just _) -> assertFailure "emitted"
      | (rule, file', src) <-
          [ ("emit/escaped-keyword", "a.curly", "fn `type`(x) = x\n")
          , ("emit/line-path", "a\"b.curly", "let x = 1\n")
          ] ]
  , testCase "a file with a syntax error is not emitted" $
      case emitSource (defaultEmitOptions "a.curly") "let x = (1 +\n" of
        (diags, Nothing) -> assertBool "no error reported" (any isError diags)
        (_, Just _) -> assertFailure "emitted"
  , testCase "a field on the line after its operand goes to the operand's line, behind a `?` as without one" $ do
      -- `.name` selects a field only where it touches what it selects from,
      -- so it cannot keep a line of its own; GHC reports the selection at
      -- the start of the operand in both cases
      let fieldLines src = [n | (n, l) <- sourceLines (emitText PositionsFull "a.curly" src), ".zz" `T.isInfixOf` l]
      fieldLines "fn plain(p) {\n  let a = p\n    .zz\n  pure(a)\n}\n\nfn marked(p) {\n  let a = mk(p)?\n    .zz\n  pure(a)\n}\n" @?= [2, 8]
      fieldLines "fn plain(p) {\n  let a = mk(\n    p)\n    .zz\n  pure(a)\n}\n\nfn marked(p) {\n  let a = mk(\n    p)?\n    .zz\n  pure(a)\n}\n" @?= [3, 10]
      fieldLines "fn plain(p) {\n  print(\n    p\n      .yy\n      .zz)\n}\n\nfn marked(p) {\n  print(\n    mk(p)?\n      .yy\n      .zz)\n}\n" @?= [3, 10]
  , testCase "the options of the header: no warning about shadowed names, and the options of the file behind them" $ do
      let options src = [l | l <- T.splitOn "{-# OPTIONS_GHC " (emitText PositionsFull "a.curly" src), "-W" `T.isPrefixOf` l]
          flags = map (T.strip . fst . T.breakOn "#-}")
      flags (options "fn f(x) = x\n") @?= ["-Wincomplete-uni-patterns -Wno-name-shadowing"]
      flags (options "fn f(n) {\n  var x = n\n  x = x + 1\n  x\n}\n") @?= ["-Wincomplete-uni-patterns -Wno-name-shadowing"]
      -- GHC reads them in this order, and the last word about a warning counts
      flags (options "{-# OPTIONS_GHC -Wname-shadowing #-}\nfn f(x) = x\n")
        @?= ["-Wincomplete-uni-patterns -Wno-name-shadowing", "-Wname-shadowing"]
  , testCase "a tuple of names at the top level with the type of a tuple: a signature for every name" $ do
      let signatures src = [T.unwords (take 2 ws) | l <- T.splitOn ";" (unpositioned (emitText PositionsFull "a.curly" src))
                                                 , let ws = dropWhile (== "{") (T.words l), take 1 (drop 1 ws) == ["::"]]
          unpositioned = T.unwords . filter (not . T.null) . concatMap (take 1 . T.splitOn "{-#") . T.splitOn "#-}" . T.replace "\n" " "
      signatures "let (lo, hi): (Int, Bool) = p\n" @?= ["lo ::", "hi ::"]
      signatures "let ((a, _), !b, (c)): ((Int, String), Bool, ([Char])) = p\n" @?= ["a ::", "b ::", "c ::"]
      -- a type variable is quantified in the signature of its name
      signatures "let (e, n): ([x], Maybe<y>) = p\n" @?= ["e ::", "n ::"]
      -- no type, a type of another shape, a pattern with a constructor, a definition in a block
      signatures "let (a, b) = p\n" @?= []
      signatures "let (a, b): Pair = p\n" @?= []
      signatures "let (a, (b, c)): (Int, Bool) = p\n" @?= []
      signatures "let (a, Just(b)): (Int, Maybe<Int>) = p\n" @?= []
      signatures "let (_, _): (Int, Bool) = p\n" @?= []
      signatures "fn f(p) {\n  let (a, b): (Int, Bool) = p\n  a\n}\n" @?= []
  , testCase "a lambda with a name is written like a function" $ do
      let out src = T.concat (T.words (emitText PositionsHeader "a.curly" src))
          has part src = assertBool (T.unpack (out src)) (T.concat (T.words part) `T.isInfixOf` out src)
      has "same x y = " "let same = (x, y) => x == y\n"
      has "same x y = " "let same: (Int, Int) -> Bool = (x, y) => x == y\n"
      has "g x = " "fn f(n) {\n  let g = x => x + n\n  g(1)\n}\n"
      has "f = g (" "let f = g(x => x)\n"
  , testCase "a tuple of names whose type has a variable: the pattern has no signature of its own" $ do
      let out = emitText PositionsFull "a.curly"
      assertBool "the pattern signature is kept" ("(lo, hi)::(Int, Bool))" `T.isInfixOf` out "let (lo, hi): (Int, Bool) = p\n")
      assertBool "a pattern signature with a type variable" (not ("(e, n)::" `T.isInfixOf` out "let (e, n): ([x], Maybe<y>) = p\n"))
      assertBool "the variable is quantified" ("e :: forall x." `T.isInfixOf` out "let (e, n): ([x], Maybe<y>) = p\n")
  , testCase "`let _ <- e` and `let _ = e?` at the end of a block: the bind, and then what follows the block" $ do
      let binds src = length (T.splitOn "_ <-" (emitText PositionsFull "a.curly" src)) - 1
      binds "fn f(c: Bool): IO<Unit> {\n  if (c) { let _ = g(c)? }\n  h\n}\n" @?= 1
      binds "fn f(xs: [Int]): IO<Unit> {\n  for (let x <- xs) {\n    let _ = g(x)?\n  }\n}\n" @?= 1
  , testGroup "--positions=header: output (golden)"
      [ goldenVsString name (goldenDir </> "header" </> (name -<.> "hs")) (pure (bytes (emitText PositionsHeader name src)))
      | (name, src) <- headerInputs ]
  , testGroup "--positions=header: invariants"
      [ testCase name (assertChecked PositionsHeader name src) | (name, src) <- headerInputs ]
  ]
  where
    blocks = emittedExamples examples
    file name = name ++ ".curly"
    cells = [(c, cellCode c, cellSource (cellTopic c) (cellCode c)) | c <- cellList]
    cellReport = T.concat
      [ "==== " <> cellTopic c <> ": " <> code <> "\n" <> case src of
          Just s -> s <> "---- haskell\n" <> emitText PositionsFull "cell.curly" s
          Nothing -> "(not emitted: " <> maybe "no reason listed" T.pack (lookup code cellExceptions) <> ")\n"
      | (c, code, src) <- dedup cells ]
    -- a cell that occurs under several topics is reported once
    dedup = go []
      where
        go _ [] = []
        go seen (x@(_, code, _) : rest)
          | code `elem` seen = go seen rest
          | otherwise = x : go (code : seen) rest
    headerInputs = [(file name, src) | (name, src) <- blocks, name == "program"] ++ extras

-- The lines of an emitted file with the source line each one stands for,
-- as its `LINE` pragmas say.
sourceLines :: Text -> [(Int, Text)]
sourceLines = go 0 . T.lines
  where
    go :: Int -> [Text] -> [(Int, Text)]
    go _ [] = []
    go n (l : ls) = case T.words l of
      ("{-#" : "LINE" : k : _) | [(m, "")] <- reads (T.unpack k) -> go (m - 1) ls
      _ -> (n + 1, l) : go (n + 1) ls
