-- | Document symbols, folding ranges and selection ranges.
module OutlineTests (tests) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck hiding (sample)

import Curly.Lsp.Json
import Curly.Lsp.Outline
import Curly.Lsp.Position
import Curly.Parser
import Curly.Position
import TestUtil

tests :: TestTree
tests = testGroup "outline"
  [ testGroup "symbols" symbolTests
  , testGroup "folding" foldTests
  , testGroup "selection ranges" selectionTests
  , testGroup "requests" requestTests
  ]

-- | A symbol as @kind name [children]@; kinds by their LSP names.
data Shown = Shown Text Text [Shown]
  deriving (Eq, Show)

shown :: Symbol -> Shown
shown s = Shown (kindName (symKind s)) (symName s) (map shown (symChildren s))
  where
    kindName k = fromMaybe (T.pack (show k)) (lookup k
      [ (12, "function"), (13, "variable"), (23, "struct"), (9, "constructor"), (8, "field")
      , (11, "interface"), (6, "method"), (19, "object"), (26, "type") ])

outline :: Text -> [Shown]
outline = map shown . symbols . parseModule

leaf :: Text -> Text -> Shown
leaf kind name = Shown kind name []

-- | The lines (from 1) a symbol covers.
linesOf :: Text -> [(Text, Int, Int)]
linesOf src = [(symName s, posLine (spanStart (symSpan s)), posLine (spanEnd (symSpan s))) | s <- symbols (parseModule src)]

sample :: Text
sample = T.unlines
  [ "module Shapes (Shape(..), area)"            -- 1
  , ""
  , "import Data.List (sortOn)"                  -- 3
  , "import qualified Data.Map as M"
  , ""
  , "/// A shape."                               -- 6
  , "data Shape"
  , "  = Circle(Double)"
  , "  | Rect { width: Double, height: Double }"
  , "  deriving (Show)"                          -- 10
  , ""
  , "data Point { x: Int, y: Int }"              -- 12
  , ""
  , "newtype Wrapper<a> = Wrapper(a)"            -- 14
  , ""
  , "type Name = String"                         -- 16
  , ""
  , "area : Shape -> Double"                     -- 18
  , "fn area(Circle(r)) = pi * r * r"
  , "fn area(Rect { width, height }) = width * height"   -- 20
  , ""
  , "fn total(shapes: [Shape]): Double {"        -- 22
  , "  fn one(s) = area(s)"
  , "  let sorted = sortOn(one, shapes)"
  , "  sum(map(one, sorted))"
  , "} where {"                                  -- 26
  , "  let unit = 1.0"
  , "  fn scale(v) = v * unit"
  , "}"                                          -- 29
  , ""
  , "let limit: Int = 10"                        -- 31
  , ""
  , "class Sized<a> {"                           -- 33
  , "  size : a -> Int"
  , "  fn size(_) = 0"
  , "  bigger : a -> a -> Bool"
  , "}"                                          -- 37
  , ""
  , "instance Sized<Shape> {"                    -- 39
  , "  fn size(s) = 1"
  , "}"                                          -- 41
  ]

symbolTests :: [TestTree]
symbolTests =
  [ testCase "the declarations of a module" $
      outline sample @?=
        [ Shown "struct" "Shape"
            [ leaf "constructor" "Circle"
            , Shown "constructor" "Rect" [leaf "field" "width", leaf "field" "height"] ]
        , Shown "struct" "Point" [leaf "field" "x", leaf "field" "y"]
        , Shown "struct" "Wrapper" [leaf "constructor" "Wrapper"]
        , leaf "type" "Name"
        , leaf "function" "area"
        , Shown "function" "total" [leaf "function" "one", leaf "variable" "unit", leaf "function" "scale"]
        , leaf "variable" "limit"
        , Shown "interface" "Sized<a>" [leaf "method" "size", leaf "method" "bigger"]
        , Shown "object" "instance Sized<Shape>" [leaf "method" "size"]
        ]
  , testCase "a signature and the clauses of its function are one symbol" $ do
      lookup3 "area" (linesOf sample) @?= Just (18, 20)
      lookup3 "total" (linesOf sample) @?= Just (22, 29)
      lookup3 "Shape" (linesOf sample) @?= Just (7, 10)
  , testCase "functions of the same name that do not follow each other stay apart" $
      outline "fn f(0) = 1\nlet x = 2\nfn f(n) = n\n" @?= [leaf "function" "f", leaf "variable" "x", leaf "function" "f"]
  , testCase "other declarations" $
      outline (T.unlines
        [ "{-# LANGUAGE TypeFamilies #-}"
        , "module M (go)"
        , "infixl 6 <+>"
        , "(<+>) : Int -> Int -> Int"
        , "fn (<+>)(a, b) = a + b"
        , "let (p, q) = (1, 2)"
        , "data Expr<a> where {"
        , "  Lit : Int -> Expr<Int>"
        , "  Pair, Both : { left: a, right: a } -> Expr<a>"
        , "}"
        , "type family Elem<c>"
        , "pattern Zero = 0"
        , "foreign import ccall \"math.h sin\" c_sin : Double -> Double"
        , "data Void"
        ]) @?=
        [ leaf "function" "<+>"
        , leaf "variable" "(p, q)"
        , Shown "struct" "Expr"
            [ leaf "constructor" "Lit"
            , Shown "constructor" "Pair" [leaf "field" "left", leaf "field" "right"]
            , Shown "constructor" "Both" [leaf "field" "left", leaf "field" "right"] ]
        , leaf "type" "Elem"
        , leaf "constructor" "Zero"
        , leaf "function" "c_sin"
        , leaf "struct" "Void"
        ]
  , testCase "a file with syntax errors still has an outline" $
      outline "fn ok(x) = x\nfn broken(x) = if (x) 1\nlet y = f x\ndata T = A | B\n" @?=
        [ leaf "function" "ok", leaf "function" "broken", leaf "variable" "y"
        , Shown "struct" "T" [leaf "constructor" "A", leaf "constructor" "B"] ]
  , testCase "an empty file, and one with nothing but an error" $ do
      outline "" @?= []
      outline ")))\n" @?= []
  , testCase "as JSON: ranges in the units of the client, the name inside the whole" $ do
      let src = "let s = \"😀\"; fn f(x) = x\n"
          json enc = documentSymbols enc src (parseModule src)
          ranges v = [ (field "name" s >>= asText, range "range" s, range "selectionRange" s)
                     | s <- fromMaybe [] (asArray v) ]
          range k s = [fromMaybe (-1) (path [k, end, part] s >>= asInteger) | end <- ["start", "end"], part <- ["line", "character"]]
      ranges (json Utf16) @?=
        [ (Just "s", [0, 0, 0, 12], [0, 4, 0, 5]), (Just "f", [0, 14, 0, 25], [0, 17, 0, 18]) ]
      ranges (json Utf32) @?=
        [ (Just "s", [0, 0, 0, 11], [0, 4, 0, 5]), (Just "f", [0, 13, 0, 24], [0, 16, 0, 17]) ]
  ]
  where lookup3 name xs = case [(x, y) | (n, x, y) <- xs, n == name] of
          (r : _) -> Just r
          [] -> Nothing

foldsOf :: Text -> [(Int, Int, Maybe Text)]
foldsOf src = [(foldStart f + 1, foldEnd f + 1, foldKind f) | f <- folds (parseModule src)]

foldTests :: [TestTree]
foldTests =
  [ testCase "the sample module (lines from 1)" $
      foldsOf sample @?=
        [ (3, 4, Just "imports")
        , (7, 10, Nothing)        -- data Shape
        , (22, 25, Nothing)       -- the block of fn total
        , (26, 28, Nothing)       -- the braces of its where clause
        , (33, 36, Nothing)       -- class: the line of the closing brace stays
        , (39, 40, Nothing)
        ]
  , testCase "brackets over several lines: the closing line stays visible" $
      foldsOf "let xs = [\n  1,\n  2,\n]\nlet t = f(\n  1,\n  2)\nlet one = [1,\n  2]\n" @?=
        -- the last one has no line between its brackets: the declaration folds
        [(1, 3, Nothing), (5, 6, Nothing), (8, 9, Nothing)]
  , testCase "nested blocks" $
      foldsOf "fn main() {\n  when(c) {\n    a()\n    b()\n  }\n  forM_(xs, x => {\n    c(x)\n  })\n}\n" @?=
        [(1, 8, Nothing), (2, 4, Nothing), (6, 7, Nothing)]
  , testCase "a declaration without brackets" $
      foldsOf "fn f(x) =\n  x +\n  1\n\nlet y = 2\n" @?= [(1, 3, Nothing)]
  , testCase "comments: blocks, documentation, runs of line comments" $
      foldsOf "/* a\n   b */\nlet x = 1 // not\n// one\n// two\n// three\nlet y = 2\n\n/** doc\n */\nlet z = 3 /* in a line */\n// alone\n" @?=
        [(1, 2, Just "comment"), (4, 6, Just "comment"), (9, 10, Just "comment")]
  , testCase "nothing to fold" $ do
      foldsOf "" @?= []
      foldsOf "let x = 1\nlet y = 2\n" @?= []
  , testCase "an unclosed bracket folds nothing by itself" $
      foldsOf "let x = (1 +\n\nlet y = 2\n" @?= []
  ]

selectionTests :: [TestTree]
selectionTests =
  [ testCase "from the token outwards" $ do
      let src = "fn f(x) = g(x + 1, y)\n"
      chain src (0, 14) @?=
        [ (0, 14, 0, 15)   -- +
        , (0, 12, 0, 17)   -- x + 1
        , (0, 11, 0, 21)   -- (x + 1, y)
        , (0, 10, 0, 21)   -- g(x + 1, y)
        , (0, 8, 0, 21)    -- = g(x + 1, y)
        , (0, 0, 0, 21)    -- the declaration
        , (0, 0, 1, 0)     -- the file
        ]
  , testCase "directly after a token; in white space; past the end" $ do
      take 1 (chain "let abc = 1\n" (0, 7)) @?= [(0, 4, 0, 7)]
      take 1 (chain "let abc = 1\n" (0, 5)) @?= [(0, 4, 0, 7)]
      chain "let abc = 1\n\n\nlet d = 2\n" (2, 0) @?= [(0, 0, 4, 0)]
      chain "let abc = 1\n" (7, 3) @?= [(0, 0, 1, 0)]
  , testCase "UTF-16 positions in, UTF-16 positions out" $
      take 2 (chain "let s = \"😀\" ++ t\n" (0, 16)) @?= [(0, 16, 0, 17), (0, 8, 0, 17)]
  , testProperty "every range contains the one inside it" $
      forAll (choose (0, 40)) $ \line -> forAll (choose (0, 60)) $ \character ->
        let ranges = chain sample (line, character)
            inside (l1, c1, l2, c2) (m1, d1, m2, d2) = (m1, d1) <= (l1, c1) && (l2, c2) <= (m2, d2) && (l1, c1, l2, c2) /= (m1, d1, m2, d2)
        in not (null ranges) .&&. and (zipWith inside ranges (drop 1 ranges))
  , testCase "positionToOffset" $ do
      let index = lineIndex "a😀b\r\ncd\n"
      map (positionToOffset Utf16 index) [(0, 0), (0, 1), (0, 2), (0, 3), (0, 4), (0, 9), (1, 0), (1, 2), (2, 0), (5, 0)] @?= [0, 1, 1, 2, 3, 3, 5, 7, 8, 8]
      map (positionToOffset Utf32 index) [(0, 2), (0, 3)] @?= [2, 3]
  ]
  where
    chain src position = unchain (selectionRanges Utf16 src (parseModule src) [position])
    unchain v = case asArray v of
      Just [r] -> go r
      _ -> []
    go r = case field "range" r of
      Just range ->
        let n ks = fromInteger (fromMaybe (-1) (path ks range >>= asInteger)) :: Int
        in (n ["start", "line"], n ["start", "character"], n ["end", "line"], n ["end", "character"]) : maybe [] go (field "parent" r)
      Nothing -> []

requestTests :: [TestTree]
requestTests =
  [ testCase "documentSymbol, foldingRange and selectionRange for an open document" $ do
      let out = run [ initialize [], didOpen uri "curly" 1 "fn f(x) {\n  x\n}\n"
                    , ask 2 "textDocument/documentSymbol" []
                    , ask 3 "textDocument/foldingRange" []
                    , ask 4 "textDocument/selectionRange" [("positions", JArray [position 1 2, position 0 3])] ]
          reply n = [r | m <- out, field "id" m == Just (JInt n), Just r <- [field "result" m]]
      map (fmap (map (field "name")) . asArray) (reply 2) @?= [Just [Just (JString "f")]]
      reply 3 @?= [JArray [JObject [("startLine", JInt 0), ("endLine", JInt 1)]]]
      map (fmap length . asArray) (reply 4) @?= [Just 2]
  , testCase "the text is the one of the last change" $ do
      let out = run [ initialize [], didOpen uri "curly" 1 "fn f(x) = x\n", didChange uri 2 "fn g(x) = x\nfn h(x) = x\n"
                    , ask 2 "textDocument/documentSymbol" [] ]
      [fmap (map (field "name")) (asArray r) | m <- out, Just r <- [field "result" m], field "id" m == Just (JInt 2)]
        @?= [Just [Just (JString "g"), Just (JString "h")]]
  , testCase "null for a document that is not open or not a curly source" $ do
      let hs = "file:///work/Plain.hs"
          out = run [ initialize [], didOpen hs "haskell" 1 "module Plain where\n"
                    , JObject [("jsonrpc", JString "2.0"), ("id", JInt 2), ("method", JString "textDocument/documentSymbol"), ("params", JObject [("textDocument", JObject [("uri", JString hs)])])]
                    , ask 3 "textDocument/foldingRange" []
                    , request 4 "textDocument/selectionRange" (JObject []) ]
      [field "result" m | m <- out, field "id" m `elem` map (Just . JInt) [2, 3, 4]] @?= replicate 3 (Just JNull)
  ]
  where
    uri = "file:///work/src/A.curly"
    ask n method more = request n method (JObject (("textDocument", JObject [("uri", JString uri)]) : more))
    position l c = JObject [("line", JInt l), ("character", JInt c)]
