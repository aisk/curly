-- | What the syntax tree knows about a completion request, the probes for
-- haskell-language-server, and the two lists put together.
module CompleteTests (tests) where

import Control.Monad (forM_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Emit
import Curly.Lsp.Complete
import Curly.Lsp.Json
import Curly.Lsp.Probe
import Curly.Lsp.SourceMap

tests :: TestTree
tests = testGroup "completion"
  [ testGroup "sites" siteTests
  , testGroup "scopes" scopeTests
  , testGroup "names of the module" globalTests
  , testGroup "probes" probeTests
  , testGroup "merging" mergeTests
  ]

-- | The site at the @¦@ of a text.
at :: Text -> Site
at marked = let (a, b) = T.breakOn "¦" marked in siteAt (a <> T.drop 1 b) (T.length a)

-- | (mode, qualifier, word)
place :: Text -> (Mode, Text, Text)
place marked = let s = at marked in (siteMode s, siteQualifier s, siteWord s)

named :: Rank -> Site -> [Text]
named rank s = [ownLabel o | o <- siteOwn s, ownRank o == rank]

locals :: Text -> [Text]
locals = named Local . at

-- | A function body with the cursor in it.
inMain :: [Text] -> Text
inMain body = T.unlines (["module M", "", "let main: IO<Unit> = do {", "  let counts = load"] ++ body)

siteTests :: [TestTree]
siteTests =
  [ testCase "an open call bracket" $ do
      let s = at (inMain ["  putStrLn(sho¦", "}"])
      (siteMode s, siteQualifier s, siteWord s) @?= (Expression, "", "sho")
      named Local s @?= ["counts"]
      -- the second argument, and nothing typed yet
      place (inMain ["  let best = top(3, cou¦", "}"]) @?= (Expression, "", "cou")
      place (inMain ["  let best = top(3, ¦", "}"]) @?= (Expression, "", "")
      locals (inMain ["  let best = top(3, ¦", "}"]) @?= ["counts"]
  , testCase "an open block at the end of the file" $ do
      let s = at (inMain ["  forM_(top(3, counts)) { c =>", "    TIO.putS¦"])
      (siteMode s, siteQualifier s, siteWord s) @?= (Expression, "TIO", "putS")
      -- behind a qualifier only the other module has names
      siteOwn s @?= []
      locals (inMain ["  forM_(top(3, counts)) { c =>", "    print(¦"]) @?= ["c", "counts"]
  , testCase "an incomplete let" $ do
      place (inMain ["  let keys = M.¦", "}"]) @?= (Expression, "M", "")
      place (inMain ["  let keys = Data.Map.fro¦", "}"]) @?= (Expression, "Data.Map", "fro")
      place (inMain ["  let total = ¦", "}"]) @?= (Expression, "", "")
      locals (inMain ["  let total = ¦", "}"]) @?= ["counts"]
      -- the name that is being given is nobody's to complete
      place (inMain ["  let tot¦", "}"]) @?= (Nowhere, "", "tot")
  , testCase "behind the dot of a record" $ do
      place (inMain ["  print(c.wo¦", "}"]) @?= (Field, "", "wo")
      place (inMain ["  print(c.¦", "}"]) @?= (Field, "", "")
      place (inMain ["  print(first(counts).¦", "}"]) @?= (Field, "", "")
      place (inMain ["  print(c.inner.na¦)", "}"]) @?= (Field, "", "na")
      -- a field of a record expression
      place (inMain ["  let c = Count { word = w, ti¦ }", "}"]) @?= (Field, "", "ti")
      locals (inMain ["  print(c.wo¦", "}"]) @?= []
  , testCase "around a `?` that takes the result of an action" $ do
      -- a field of the result
      place (inMain ["  print(load(p)?.na¦", "}"]) @?= (Field, "", "na")
      place (inMain ["  print(load(p)?.¦", "}"]) @?= (Field, "", "")
      place (inMain ["  print(c?.inner.na¦)", "}"]) @?= (Field, "", "na")
      -- `m?.Name` and `m ?. name` are operators
      assertBool "an operator and a constructor" (siteMode (at (inMain ["  print(c?.Na¦", "}"])) /= Field)
      assertBool "an operator with blanks" (siteMode (at (inMain ["  print(c ?. na¦", "}"])) /= Field)
      -- behind a mark, and after a statement that ends with one
      place (inMain ["  print(length(getLine?) + cou¦", "}"]) @?= (Expression, "", "cou")
      place (inMain ["  let line = getLine?", "  print(li¦", "}"]) @?= (Expression, "", "li")
      locals (inMain ["  let line = getLine?", "  print(li¦", "}"]) @?= ["line", "counts"]
      locals (inMain ["  let n = length(getLine?)", "  print(¦", "}"]) @?= ["n", "counts"]
  , testCase "types" $ do
      let header ls = T.unlines (["module M", ""] ++ ls)
      place (header ["fn total(counts: M.Map<Text, Int>): In¦"]) @?= (Type, "", "In")
      place (header ["fn total(counts: ¦"]) @?= (Type, "", "")
      place (header ["fn total(counts: M.Ma¦"]) @?= (Type, "M", "Ma")
      place (header ["fn lookupCount(w: Text, m: M.Map<Text, In¦"]) @?= (Type, "", "In")
      place (header ["fn lookupCount(w: Text, m: M.Map<¦"]) @?= (Type, "", "")
      place (header ["export fn tshow(x: a): Text where Sh¦"]) @?= (Type, "", "Sh")
      place (header ["export data Count deriving Show, Eq { word: Text, times: In¦"]) @?= (Type, "", "In")
      place (header ["data Count deriving Sh¦"]) @?= (Type, "", "Sh")
      place (header ["type Table = Map<Te¦"]) @?= (Type, "", "Te")
      place (inMain ["  let limit: In¦", "}"]) @?= (Type, "", "In")
      -- no local is a type
      locals (inMain ["  let limit: In¦", "}"]) @?= []
  , testCase "imports" $ do
      let header ls = T.unlines (["module M", ""] ++ ls ++ ["", "let one: Int = 1"])
      place (header ["import Da¦"]) @?= (ImportModule, "", "Da")
      place (header ["import Data.¦"]) @?= (ImportModule, "Data", "")
      place (header ["import Data.Li¦"]) @?= (ImportModule, "Data", "Li")
      place (header ["import Data.Map.Str¦"]) @?= (ImportModule, "Data.Map", "Str")
      place (header ["import Data.List { sortBy, sortO¦"]) @?= (ImportList "Data.List", "", "sortO")
      place (header ["import Data.List { ¦ }"]) @?= (ImportList "Data.List", "", "")
      place (header ["import Data.Ord { comparing, Down(Do¦) }"]) @?= (ImportList "Data.Ord", "", "Do")
      place (header ["import Data.Map.Strict as Ma¦"]) @?= (Nowhere, "", "Ma")
      place (T.unlines ["module M", "export { one, tw¦ }", "let one: Int = 1"]) @?= (Export, "", "tw")
  , testCase "string interpolation" $ do
      place (inMain ["  putStrLn(\"${c.word}: ${tsh¦", "}"]) @?= (Expression, "", "tsh")
      locals (inMain ["  putStrLn(\"${c.word}: ${tsh¦", "}"]) @?= ["counts"]
      place (inMain ["  putStrLn(\"${c.word}: ${tshow(c.ti¦)}\")", "}"]) @?= (Field, "", "ti")
      place (inMain ["  putStrLn(\"${¦}\")", "}"]) @?= (Expression, "", "")
      -- a show insertion
      place (inMain ["  putStrLn(\"${c.word}: #{sho¦", "}"]) @?= (Expression, "", "sho")
      locals (inMain ["  putStrLn(\"${c.word}: #{sho¦", "}"]) @?= ["counts"]
      place (inMain ["  putStrLn(\"#{c.times}: #{length(c.wo¦)}\")", "}"]) @?= (Field, "", "wo")
      place (inMain ["  putStrLn(\"#{¦}\")", "}"]) @?= (Expression, "", "")
      -- the text of the string is no place for a name
      forM_ ["  putStrLn(\"hello wo¦rld\")", "  putStrLn(\"${counts} wo¦\")", "  putStrLn(\"a wo¦ ${counts}\")", "  putStrLn(\"${counts} wo¦ ${counts}\")"
            , "  putStrLn(\"#{counts} wo¦\")", "  putStrLn(\"a wo¦ #{counts}\")", "  putStrLn(\"\\#{wo¦}\")"] $ \l ->
        place (inMain [l, "}"]) @?= (Nowhere, "", "wo")
      place (inMain ["  putStrLn(\"hello\" ++ sho¦", "}"]) @?= (Expression, "", "sho")
  , testCase "comments and numbers" $ do
      place (inMain ["  // a comm¦", "}"]) @?= (Nowhere, "", "comm")
      place (inMain ["  /* a comm¦ */", "}"]) @?= (Nowhere, "", "comm")
      place (inMain ["  print(12¦)", "}"]) @?= (Nowhere, "", "12")
      place (inMain ["  // done", "  pri¦", "}"]) @?= (Expression, "", "pri")
  , testCase "the end of the file" $ do
      let s = at "module M\n\nfn total(counts: [Int]): Int = sum(M.elems(cou¦"
      (siteMode s, siteWord s, named Local s) @?= (Expression, "cou", ["counts"])
      place "module M\n\nfn total(counts: [Int]): Int = sum(M.ele¦" @?= (Expression, "M", "ele")
      place "" @?= (Expression, "", "")
  , testCase "patterns" $ do
      place (inMain ["  match (counts) {", "    Ju¦", "  }", "}"]) @?= (Pattern, "", "Ju")
      place (inMain ["  match (counts) {", "    M.Bi¦", "  }", "}"]) @?= (Pattern, "M", "Bi")
      -- a variable of a pattern is a new name
      place (inMain ["  match (counts) {", "    Just(val¦", "  }", "}"]) @?= (Nowhere, "", "val")
      place "module M\n\nfn total(cou¦" @?= (Nowhere, "", "cou")
      place (inMain ["  for (let ent¦", "}"]) @?= (Nowhere, "", "ent")
  , testCase "in the middle of a word, and with damage elsewhere" $ do
      let s = at (T.unlines ["module M", "", "fn broken(: Int = 1", "", "fn top(n: Int, counted: [Int]): [Int] {", "  take(n, sortB¦y(compare, counted))", "}"])
      (siteMode s, siteWord s, named Local s) @?= (Expression, "sortB", ["n", "counted"])
  ]

scopeTests :: [TestTree]
scopeTests =
  [ testCase "parameters and the bindings above; what is bound below is not offered" $
      locals (T.unlines
        [ "module M"
        , "fn f(a: Int, b: Int): Int {"
        , "  let x = a"
        , "  let (y, z) = pair?"
        , "  ¦"
        , "  let later = 1"
        , "  x + later"
        , "}"
        , "fn g(other: Int): Int = other" ]) @?= ["y", "z", "x", "a", "b"]
  , testCase "a name that is bound twice is offered once, a binding not in its own right-hand side" $ do
      let s = at (T.unlines
            [ "module M"
            , "fn f(x: Int): Int {"
            , "  let g = (x) => {"
            , "    let x = 2"
            , "    x¦"
            , "  }"
            , "  g(1)"
            , "}" ])
      named Local s @?= ["x"]
      [ownKind o | o <- siteOwn s, ownLabel o == "x"] @?= [6]
  , testCase "the pattern variables of the enclosing arm only" $ do
      let text cursor = T.unlines
            [ "module M"
            , "fn f(p: Maybe<Int>, q: Maybe<Int>): Int = match (p) {"
            , "  Just(first) -> first"
            , "  Nothing -> match (q) {"
            , "    Just(second) | second > 0, let third = second -> " <> cursor
            , "    _ -> 0"
            , "  }"
            , "}" ]
      locals (text "thi¦") @?= ["third", "second", "p", "q"]
      -- in the guard only what stands in front
      locals (T.replace "second > 0" "sec¦ > 0" (text "third")) @?= ["second", "p", "q"]
  , testCase "behind a match its variables are gone" $
      locals (T.unlines
        [ "module M"
        , "fn f(p: Maybe<Int>): Int {"
        , "  let r = match (p) {"
        , "    Just(v) -> v"
        , "    Nothing -> 0"
        , "  }"
        , "  ¦"
        , "}" ]) @?= ["r", "p"]
  , testCase "an unfinished arm" $
      locals "module M\n\nfn describe(c: Count): Text = match (c.times) {\n  0 -> T.pack(\"none\")\n  many -> tshow(ma¦" @?= ["many", "c"]
  , testCase "loop variables" $ do
      let loop body = T.unlines
            ["module M", "fn f(entries: [(Text, Maybe<Int>)]): IO<Unit> {", body, "  }", "}"]
      locals (loop "  for (let (name, value) <- entries, let Just(n) = value, n > 0) {\n    print(¦") @?= ["name", "value", "n", "entries"]
      -- a qualifier sees the ones in front of it
      locals (loop "  for (let (name, value) <- entries, let Just(n) = val¦) {") @?= ["name", "value", "entries"]
      locals (loop "  var i = 0\n  while (i < 3) {\n    i = ¦") @?= ["i", "entries"]
  , testCase "lambdas and trailing blocks" $ do
      locals (inMain ["  let add = (a, b) => a + ¦", "}"]) @?= ["a", "b", "counts"]
      locals (inMain ["  let same = y => ¦", "}"]) @?= ["y", "counts"]
      locals (inMain ["  mapM_(counts) { (k, v) =>", "    print(¦", "  }", "}"]) @?= ["k", "v", "counts"]
      -- the parameters are not in scope in front of the arrow
      locals (inMain ["  let add = (a, ¦) => a", "}"]) @?= []
  , testCase "the bindings of a condition are those of the first branch" $ do
      locals (inMain ["  let n = if (let Just(q) <- counts) ¦ else 0", "}"]) @?= ["q", "counts"]
      locals (inMain ["  let n = if (let Just(q) <- counts) q else ¦", "}"]) @?= ["counts"]
  , testCase "var, a local fn and its own name" $ do
      let s = at (T.unlines
            [ "module M"
            , "fn f(n: Int): Int {"
            , "  var total = 0"
            , "  fn step(k: Int): Int = ¦"
            , "  step(n)"
            , "}" ])
      named Local s @?= ["k", "step", "total", "n"]
      [ownKind o | o <- siteOwn s, ownLabel o `elem` ["step", "total"]] @?= [3, 6]
      -- behind it the function is a name like the others
      locals (T.unlines ["module M", "fn f(n: Int): Int {", "  fn step(k: Int): Int = k", "  ste¦", "}"]) @?= ["step", "n"]
  , testCase "list comprehensions" $ do
      locals (inMain ["  let xs = [k + ¦ | let k <- counts, let m = k]", "}"]) @?= ["k", "m", "counts"]
      locals (inMain ["  let xs = [k | let k <- counts, let m = ¦]", "}"]) @?= ["k", "counts"]
  , testCase "let with else" $ do
      locals (inMain ["  let Just(z) = counts else { return ¦ }", "}"]) @?= ["counts"]
      locals (inMain ["  let Just(z) = counts else { return 0 }", "  ¦", "}"]) @?= ["z", "counts"]
  ]

shapes :: [Text] -> Text
shapes rest = T.unlines (
  [ "module Shapes"
  , ""
  , "import Data.List { sortOn }"
  , "import Data.Ord { comparing, Down(Down, getDown) }"
  , "import Data.Map as M"
  , ""
  , "data Shape { Circle(Double), Rect { width: Double, height: Double } }"
  , "class Area<a> { fn area(x: a): Double }"
  , "instance Area<Shape> { fn area(s) = 1.0 }"
  , "type Name = String"
  , "let unit: Shape = Circle(1.0)"
  , "" ] ++ rest)

globalTests :: [TestTree]
globalTests =
  [ testCase "values: functions, constants, methods, constructors, fields, what the imports name, their aliases" $ do
      let s = at (shapes ["fn describe(s: Shape): String = ¦"])
      named Local s @?= ["s"]
      [(ownLabel o, ownKind o) | o <- siteOwn s, ownRank o == Global] @?=
        [ ("Circle", 4), ("Rect", 4), ("width", 5), ("height", 5), ("area", 2), ("unit", 6), ("describe", 3)
        , ("sortOn", 3), ("comparing", 3), ("Down", 4), ("getDown", 3), ("M", 9) ]
      named Keyword s @?= ["let", "var", "fn", "if", "else", "match", "for", "while", "return", "try", "do"]
  , testCase "`yield` in the body of a loop whose list is used, and nowhere else" $ do
      let keywords = ["let", "var", "fn", "if", "else", "match", "for", "while", "return", "try", "do"]
      named Keyword (at (shapes ["fn sizes(ss: [Shape]): [Double] = for (let s <- ss) {", "  ¦", "}"])) @?= keywords ++ ["yield"]
      named Keyword (at (shapes ["fn sizes(ss: [Shape]): [Double] {", "  let out = for (let s <- ss) { if (True) { ¦ } }", "  out", "}"]))
        @?= keywords ++ ["yield"]
      named Keyword (at (shapes ["fn sizes(ss: [Shape]): IO<Unit> {", "  for (let s <- ss) {", "    ¦", "  }", "}"])) @?= keywords
  , testCase "`catch` and `finally` behind the `}` of a `try`, on its line" $ do
      let keywords = ["let", "var", "fn", "if", "else", "match", "for", "while", "return", "try", "do"]
          load rest = at (shapes (["fn load(p: FilePath): IO<Unit> {"] ++ rest ++ ["}"]))
      named Keyword (load ["  try { print(p) } ¦"]) @?= keywords ++ ["catch", "finally"]
      named Keyword (load ["  try {", "    print(p)", "  } ca¦"]) @?= keywords ++ ["catch", "finally"]
      named Keyword (load ["  try { print(p) } catch (e: IOException) { print(e) } ¦"]) @?= keywords ++ ["catch", "finally"]
      named Keyword (load ["  try { print(p) } catch (e: IOException) { print(e) } fin¦"]) @?= keywords ++ ["catch", "finally"]
      -- a clause does not begin on a new line, behind `finally` there is none, and other blocks have none
      named Keyword (load ["  try { print(p) }", "  ¦"]) @?= keywords
      named Keyword (load ["  try { print(p) } finally { print(1) } ¦"]) @?= keywords
      named Keyword (load ["  if (null(p)) { print(p) } ¦"]) @?= keywords
  , testCase "the exception of a `catch` clause is a name in its block" $ do
      let load rest = at (shapes (["fn load(p: FilePath): IO<Unit> {"] ++ rest ++ ["}"]))
      named Local (load ["  try { print(p) } catch (err: IOException) { print(¦) }"]) @?= ["err", "p"]
      named Local (load ["  try { print(p) } catch (Failed(why)) { print(¦) } finally { print(0) }"]) @?= ["why", "p"]
      named Local (load ["  try { print(p) } catch (err: IOException) { print(err) } finally { print(¦) }"]) @?= ["p"]
      named Local (load ["  try { let x = 1; print(¦) } catch (err: IOException) { print(err) }"]) @?= ["x", "p"]
  , testCase "types" $ do
      let s = at (shapes ["fn describe(s: ¦"])
      [(ownLabel o, ownKind o) | o <- siteOwn s] @?= [("Shape", 22), ("Area", 7), ("Name", 22), ("Down", 22), ("M", 9)]
  , testCase "constructors in a pattern, fields behind a dot, everything in the export list" $ do
      map ownLabel (siteOwn (at (shapes ["fn describe(s: Shape): String = match (s) {", "  ¦"]))) @?= ["Circle", "Rect", "Down", "M"]
      map ownLabel (siteOwn (at (shapes ["fn describe(s: Shape): String = show(s.¦"]))) @?= ["width", "height"]
      map ownLabel (siteOwn (at (T.replace "module Shapes\n" "module Shapes\nexport { ¦ }\n" (shapes ["fn describe(s: Shape): String = \"\""]))))
        @?= ["Shape", "Area", "area", "Name", "unit", "describe", "sortOn", "comparing", "Down", "getDown"]
  , testCase "the name at the cursor is not offered to itself, a keyword starts a declaration" $ do
      let s = at (shapes ["fn descr¦"])
      assertBool (show (siteOwn s)) ("descr" `notElem` map ownLabel (siteOwn s))
      let top = at (shapes ["fn describe(s: Shape): String = \"\"", "", "da¦"])
      siteMode top @?= Expression
      named Keyword top @?= ["fn", "let", "data", "newtype", "type", "class", "instance", "import", "export"]
  ]

-- ---------------------------------------------------------------------------
-- Probes

source :: Text
source = T.unlines
  [ "module Words"                                   -- 1
  , ""
  , "import Data.Char { isAlpha }"
  , "import Data.Map.Strict as M"
  , ""
  , "export data Count { word: Text, times: Int }"
  , ""
  , "export fn countWords(text: Text): M.Map<Text, Int> ="
  , "  foldr((w, seen) => M.insertWith((+), w, 1, seen), M.empty, tokens(text))"
  , ""
  , "fn tokens(text: Text): [Text] = words(text)"
  , ""
  , "let limit: Int = 3"
  ]

haskell :: Text
haskell = case emitSource (defaultEmitOptions "gen/Words.hs") source of
  (_, Just result) -> plainText (sourceMap source (erText result))
  (ds, Nothing) -> error ("the fixture does not translate: " ++ show ds)

found :: Anchors
found = anchors (generatedLexOptions haskell) haskell

probeTests :: [TestTree]
probeTests =
  [ testCase "the word stands in front of the cursor, the rest of the text is the translation" $
      forM_ [AtValue, AtType, AtImport, AtNothing] $ \context -> forM_ ["", "to", "M.ins", "Data.Map.Strict.insertWithK"] $ \word -> do
        (text, (l, c)) <- maybe (assertFailure (show (context, word))) pure (probe found haskell context word)
        let before = T.splitOn "\n" haskell
            changed = T.splitOn "\n" text
        assertBool "the marker" (probeMarker `T.isPrefixOf` text)
        assertBool "not on the first line" (l > 0)
        T.take c (changed !! l) @?= T.replicate (c - T.length word) " " <> word
        T.strip (changed !! l) @?= word
        -- every other line is as it was
        let same = [(a, b) | (n, a, b) <- zip3 [0 :: Int ..] (probeMarker <> head before : tail before) changed, n /= l]
        assertBool (show (context, word)) (all (uncurry (==)) (take (length before - 1) same))
  , testCase "the cursor is inside a declaration of the kind" $ do
      let ls = T.splitOn "\n" haskell
          declaration context word = do
            (_, (l, c)) <- maybe (assertFailure (show (context, word))) pure (probe found haskell context word)
            pure (T.drop (c - 1) (ls !! l))
      value <- declaration AtValue "to"
      assertBool (T.unpack value) (any (`T.isPrefixOf` value) ["countWords text", "tokens text", "limit "])
      signature <- declaration AtType "In"
      assertBool (T.unpack signature) (any (`T.isPrefixOf` signature) ["countWords ::", "tokens ::", "limit ::"])
      -- inside an import, in front of its list, where the names of that module would be offered
      forM_ ["Da", "Data.Li", "Data.Char.Extra"] $ \word -> do
        (_, (l, c)) <- maybe (assertFailure "import") pure (probe found haskell AtImport word)
        let (before, behind) = T.splitAt c (ls !! l)
        assertBool (show (before, behind)) ("import " `T.isPrefixOf` (before <> behind) && c > 0 && not ("(" `T.isInfixOf` before) && not (T.null behind))
  , testCase "outside every declaration: a line behind the module" $ do
      (text, (l, c)) <- maybe (assertFailure "nothing") pure (probe found haskell AtNothing "tok")
      (l, c) @?= (length (T.splitOn "\n" (T.dropWhileEnd (== '\n') haskell)), 3)
      assertBool "at the end" ("\ntok\n" `T.isSuffixOf` text)
  , testCase "a module without such a declaration has no probe for it" $ do
      let bare = "{-# LANGUAGE GHC2021 #-} module M (M.x) where { x = 1 }\n"
          none = anchors (generatedLexOptions bare) bare
      -- the first line is the marker's
      map (\context -> fmap snd (probe none bare context "w")) [AtValue, AtType, AtImport] @?= [Nothing, Nothing, Nothing]
      fmap snd (probe none bare AtNothing "w") @?= Just (1, 1)
  , testCase "the diagnostics of a probe are known by the marker" $ do
      assertBool "its own" (probeDiagnostic "Unsupported extension: CurlyLspCompletion")
      assertBool "another" (not (probeDiagnostic "Unsupported extension: Foo"))
      assertBool "the name" (maybe False probeDiagnostic (T.stripPrefix "{-# LANGUAGE " probeMarker))
  ]

-- ---------------------------------------------------------------------------
-- Merging

item :: Text -> Integer -> [(Text, Value)] -> Value
item label kind more = JObject ([("label", JString label), ("kind", JInt kind)] ++ more)

labelsOf :: Value -> [Text]
labelsOf r = [l | i <- fromMaybe [] (field "items" r >>= asArray), Just l <- [field "label" i >>= asText]]

mergeTests :: [TestTree]
mergeTests =
  [ testCase "curly's names first, each name once, with the type the other server has for it" $ do
      let s = at (inMain ["  let total = 1", "  print(to¦", "}"])
          theirs = JObject
            [ ("isIncomplete", JBool False)
            , ("items", JArray
                [ item "tokens" 3 [("sortText", JString "00"), ("detail", JString ":: Text -> [Text]")]
                , item "total" 3 [("sortText", JString "01"), ("detail", JString ":: Int"), ("data", JObject [])]
                , item "total" 3 [("sortText", JString "02"), ("detail", JString "from Other")]
                , item "where" 14 []
                , item "OPTIONS_GHC" 14 [("insertTextFormat", JInt 2)] ]) ]
          merged = merge False s theirs
      field "isIncomplete" merged @?= Just (JBool True)
      labelsOf merged @?= ["total", "tokens"]
      case field "items" merged >>= asArray of
        Just (first : _) -> do
          field "detail" first @?= Just (JString ":: Int")
          field "sortText" first @?= Just (JString "!00000")
          field "data" first @?= Just (JObject [])
        other -> assertFailure (show other)
      -- nothing from there: the local names that the word can become, and the keywords
      labelsOf (merge False s (JArray [])) @?= ["total"]
      labelsOf (merge False (at (inMain ["  print(co¦", "}"])) JNull) @?= ["counts"]
      labelsOf (merge False (at (inMain ["  f¦", "}"])) JNull) @?= ["fn", "if", "for"]
  , testCase "the answer to a probe is reduced to the kinds the site wants" $ do
      let theirs = JArray [item "Text" 22 [], item "text" 3 [], item "Tee" 4 [], item "Data.Text" 9 [], item "word" 5 []]
          kept marked = labelsOf (merge True (at marked) theirs)
      kept (inMain ["  print(te¦", "}"]) @?= ["text", "Tee", "Data.Text", "word"]
      kept (inMain ["  let n: Te¦", "}"]) @?= ["Text", "Data.Text"]
      kept (inMain ["  match (counts) {", "    Te¦"]) @?= ["Tee", "Data.Text"]
      kept (inMain ["  print(c.te¦", "}"]) @?= ["text", "word"]
      labelsOf (merge True (at (inMain ["  print(c.¦", "}"])) (JArray [item "text" 3 [], item "word" 5 [], item "times" 6 []])) @?= ["word", "times"]
      kept "module M\nimport Data.Te¦\n" @?= ["Data.Text"]
      -- where the other server saw the context itself, its choice stands
      labelsOf (merge False (at (inMain ["  print(te¦", "}"])) theirs) @?= ["Text", "text", "Tee", "Data.Text", "word"]
      -- but behind the dot of a record it offers everything
      labelsOf (merge False (at (inMain ["  print(c.te¦)", "}"])) theirs) @?= ["text", "word"]
  , testCase "in an import list: the names of that module if they are known, each once" $ do
      let s = at "module M\nimport Data.List { sortBy, sortO¦\n"
          from m = [("detail", JString ("from " <> m))]
          theirs = JArray [item "sortOn" 3 (from "Data.List"), item "sortOn" 3 (from "GHC.OldList"), item "sortOf" 3 (from "Other"), item "Sorted" 22 (from "Data.List")]
      labelsOf (merge True s theirs) @?= ["sortOn", "Sorted"]
      labelsOf (merge True s (JArray [item "sortOn" 3 (from "GHC.OldList"), item "sortOn" 3 (from "Data.OldList")])) @?= ["sortOn"]
  , testCase "without the other server: everything in scope, for the editor to choose from" $ do
      let s = at (inMain ["  let total = 1", "  print(to¦", "}"])
      labelsOf (ownAnswer False s) @?= ["total", "counts", "main", "let", "var", "fn", "if", "else", "match", "for", "while", "return", "try", "do"]
      field "isIncomplete" (ownAnswer False s) @?= Just (JBool False)
      labelsOf (ownAnswer True s) @?= ["total"]
      labelsOf (ownAnswer False (at (inMain ["  // to¦", "}"]))) @?= []
  ]
