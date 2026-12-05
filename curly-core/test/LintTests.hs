-- |
-- Tests of "Curly.Lint": for every rule
-- at least one input that triggers it, with the position and the level, and
-- at least one similar input that must not; the @curly-ignore@ comments, the
-- levels and the command line options.
module LintTests (lintTests) where

import Data.List (nub, sort)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Diagnostic
import Curly.Lint
import Curly.Parser
import Curly.Position


-- | @(rule name, line, column)@ of the findings with the default levels.
findings :: Text -> [(Text, Int, Int)]
findings = findingsWith defaultLintConfig

findingsWith :: LintConfig -> Text -> [(Text, Int, Int)]
findingsWith cfg src =
  [ (T.drop 5 (diagRule d), posLine p, posCol p)
  | d <- lintSource cfg src, let p = spanStart (diagSpan d) ]

-- | Wrap statements into the block of a function.
block :: [Text] -> Text
block ls = T.unlines (["fn main() {"] ++ map ("  " <>) ls ++ ["}"])

-- A rule, inputs that trigger it (with every expected finding of that rule)
-- and inputs that look alike and must not trigger it.
data RuleCase = RuleCase
  { rcRule :: Text
  , rcHits :: [(Text, [(Int, Int)])]
  , rcMiss :: [Text]
  }

ruleCases :: [RuleCase]
ruleCases =
  [ RuleCase "cons-as-annotation"
      [ ("let v = match (l) { (x : xs) -> 1 }\n", [(1, 24)])
      , ("fn f((x : xs)) = x\n", [(1, 9)])
        -- `a` is bound by another function, not by this one
      , ("fn f<a>(y: a): a = y\nfn g(l) = match (l) { (z : a) -> z }\n", [(2, 26)])
      ]
      [ "let v = match (l) { (x :: xs) -> 1 }\n"
      , "let v = match (l) { (x : Int) -> 1 }\n"
      , "let v = match (l) { (x : [a]) -> 1 }\n"
        -- bound by the binder list of the enclosing fn
      , "fn f<a>(y: a): a = match (y) { (z : a) -> z }\n"
        -- bound by the forall of the separate signature
      , "f : forall a. a -> a\nfn f(y) = match (y) { (z : a) -> z }\n"
        -- a variable of the instance head
      , "instance C<[a]> {\n  fn m(l) = match (l) { (z : a) -> z }\n}\n"
      ]
  , RuleCase "let-call-unit"
      [ (block ["let x = getLine()", "pure(x)"], [(2, 11)])
      , (block ["let (a, b) = M.pair()", "pure(a)"], [(2, 16)])
      ]
      [ block ["let x <- getLine()", "pure(x)"]
      , block ["let x = f(1)", "pure(x)"]
      , block ["let x = getLine", "pure(x)"]
      , block ["let x = f()(1)", "pure(x)"]
        -- not a statement of a block: there is no `<-` to suggest
      , "let x = defaultConfig()\n"
      ]
  , RuleCase "unit-call-pure"
      [ (block ["pure()"], [(2, 3)])
      , ("fn f() = return()\n", [(1, 10)])
      ]
      [ block ["pure(())"]
      , block ["return(x)"]
      , block ["M.pure()"]
      , block ["purely()"]
      ]
  , RuleCase "shadowing-let"
      [ ("fn f(x) {\n  let x = x + 1\n  x\n}\n", [(2, 11)])
      , (block ["let n <- get()", "let n = n + n", "pure(n)"], [(3, 11), (3, 15)])
        -- another let group: the parser's duplicate check does not see it
      , (block ["let n = 1", "tick()", "let n = n + 1", "pure(n)"], [(4, 11)])
      , ("fn f(xs) = match (xs) {\n  y :: ys -> { let ys = tail(ys); ys }\n  _ -> []\n}\n", [(2, 30)])
      , ("fn f(r) {\n  let (a, r) = split(r)\n  a\n}\n", [(2, 22)])
      , ("fn f(x) {\n  let p = P { x }\n  let x = P { x }\n  p\n}\n", [(3, 15)])
      , ("fn f(x) = y where {\n  let x = x + 1\n}\n", [(2, 11)])
      ]
      [ -- a recursive definition: nothing was bound before
        block ["let xs = 1 :: xs", "pure(xs)"]
        -- a new name
      , "fn f(x) {\n  let y = x + 1\n  y\n}\n"
        -- the right-hand side does not mention it
      , "fn f(x) {\n  let x = 1\n  x\n}\n"
        -- the use refers to the lambda's parameter
      , "fn f(x) {\n  let x = (x => x)(1)\n  x\n}\n"
      , "fn f(x) {\n  let x = match (y) { Just(x) -> x; Nothing -> 0 }\n  x\n}\n"
      , "fn f(x) {\n  let x = [x | let x <- ys]\n  x\n}\n"
        -- a top level name is not a binding of the function
      , "let limit = 1\nfn f() {\n  let limit = limit + 1\n  limit\n}\n"
        -- bound later, not before
      , block ["let a = b + 1", "tick()", "let b = 2", "pure(a)"]
        -- a field name is not a use
      , "fn f(x) {\n  let x = P { x = 1 }\n  x\n}\n"
      ]
  , RuleCase "return-not-last"
      [ (block ["return(1)", "pure(2)"], [(2, 3)])
      , (block ["when(c) {", "  pure(0)", "  log(1)", "}", "pure(2)"], [(3, 5)])
      ]
      [ block ["step()", "return(1)"]
      , block ["let x <- pure(1)", "pure(x)"]
      , block ["M.return(1)", "pure(2)"]
      , block ["returning(1)", "pure(2)"]
      ]
  , RuleCase "empty-parens"
      [ ("let v = f()()\n", [(1, 12)])
      , ("let v = Nothing()\n", [(1, 16)])
      , ("let v = 3()\n", [(1, 10)])
      , ("let v = \"s\"()\n", [(1, 12)])
      ]
      [ "let v = f()\n"
      , "let v = f(x)()\n"
      , "let v = f()(x)\n"
      , "let v = Just(1)\n"
      , "let v = f(())\n"
      ]
  , RuleCase "nullary-lambda"
      [ ("let v = () => 1\n", [(1, 9)])
      , ("let v = later(() => step())\n", [(1, 15)])
      ]
      [ "let v = (()) => 1\n"
      , "let v = (x) => 1\n"
      , "let v = x => ()\n"
      ]
  , RuleCase "hole-in-operator-arg"
      [ ("let v = map(_ + 1, xs)\n", [(1, 13)])
      , ("let v = f(x, a * _ + _)\n", [(1, 18), (1, 22)])
      , ("let v = map((_ + 1), xs)\n", [(1, 14)])
      ]
      [ "let v = f(_, x)\n"
      , "let v = map((+ 1), xs)\n"
      , "let v = map(_x + 1, xs)\n"
        -- not inside an argument: an ordinary typed hole
      , "let v = _ + 1\n"
        -- the hole is a whole argument of the inner call
      , "let v = f(g(_) + 1)\n"
      ]
  , RuleCase "js-operator"
      [ ("let v = a != b\n", [(1, 11)])
      , ("let v = a !== b\n", [(1, 11)])
      , ("let v = a === b\n", [(1, 11)])
      , ("let v = filter((!= 0), xs)\n", [(1, 17)])
      , ("let v = if (!done) a else b\n", [(1, 13)])
      ]
      [ "let v = a /= b\n"
      , "let v = a == b\n"
      , "let v = a ! b\n"
      , "let v = not(done)\n"
        -- the file defines the operator itself
      , "fn (!=)(a, b) = not(a == b)\nlet v = 1 != 2\n"
        -- a bang pattern
      , "fn f(!x) = x\n"
      ]
  , RuleCase "negation-precedence"
      [ ("let v = -x ^ 2\n", [(1, 9)])
      , ("let v = -x `div` y\n", [(1, 9)])
      , ("let v = -2 ** 2\n", [(1, 9)])
      , ("let v = -f(x).y ^^ 2\n", [(1, 9)])
      ]
      [ "let v = (-x) ^ 2\n"
      , "let v = -(x ^ 2)\n"
      , "let v = -x * 2\n"
      , "let v = -x + y ^ 2\n"
      , "let v = a ^ -x\n"
      ]
  , RuleCase "pun-in-trailing-block"
      [ ("let v = p { age }\n", [(1, 11)])
      , ("let v = cfg.user { name }\n", [(1, 18)])
      ]
      [ "let v = { ...p, age }\n"
      , "let v = P { age }\n"
      , "let v = forever { tick() }\n"
      , "let v = f(x) { age }\n"
      , "let v = p { age; name }\n"
      ]
  , RuleCase "trailing-lambda-scope"
      [ ("let v = forM_(xs) { x =>\n  print(x)\n  log(x)\n}\n", [(1, 21)])
      , ("let v = forM_(xs) { (x, y) => print(x); log(y) }\n", [(1, 21)])
      ]
      [ "let v = forM_(xs) { x => print(x) }\n"
      , "let v = forM_(xs, x => {\n  print(x)\n  log(x)\n})\n"
      , "let v = forM_(xs) { x => {\n  print(x)\n  log(x)\n} }\n"
      , "let v = run { step(); x => x }\n"
      ]
  , RuleCase "constraint-in-return-type"
      [ ("fn f<a>(x: a): Show<a> => String = show(x)\n", [(1, 24)])
      , ("fn f(x: a): (Show<a>, Eq<a>) => String = show(x)\n", [(1, 30)])
      ]
      [ "fn f<a>(x: a): String where Show<a> = show(x)\n"
      , "f : Show<a> => a -> String\nfn f(x) = show(x)\n"
        -- not at the top of the return type
      , "fn f(x: Int): (Show<a> => a) = undefined\n"
      , "fn f(g: (Show<a> => a)): Int = 1\n"
      ]
  , RuleCase "glued-operator"
      [ ("let v = x=>-x\n", [(1, 10)])
      , ("let v = (a, b) =>-a\n", [(1, 16)])
      , ("let v = (x ->- y)\n", [(1, 12)])
      , ("let v = (<-- 1)\n", [(1, 10)])
      , (block ["when(a =/ b) {", "  pure(())", "}"], [(2, 10)])
      ]
      [ "let v = x => -x\n"
      , "let v = a == b\n"
      , "let v = f =<< g\n"
      , "let v = a <= b\n"
        -- an arrow at the end of an operator is not a glued arrow
      , "let v = f >=> g\n"
        -- operators the file itself names
      , "fn (=>-)(a, b) = a\nlet v = x =>- y\n"
      , "import Ops ((->-))\nlet v = x ->- y\n"
      , "infixr 1 =>>>\nlet v = x =>>> y\n"
        -- reported by the js-operator rule
      , "let v = a === b\n"
      ]
  , RuleCase "tuple-trailing-comma"
      [ ("let v = (\n  a,\n  b,\n)\n", [(3, 4)])
      , ("let v = f((a,\n  b,))\n", [(2, 4)])
      , (block ["pure((", "  1,", "  2,", "))"], [(4, 6)])
      ]
      [ -- a section on one line is written on purpose
        "let v = (a, b,)\n"
      , "let v = (\n  a,\n  b\n)\n"
        -- more than the last component is left out
      , "let v = (,\n  a,\n)\n"
      , "let v = (a, ,\n  )\n"
        -- a trailing comma that is dropped: argument lists, lists, records
      , "let v = f(\n  a,\n  b,\n)\n"
      , "let v = [\n  a,\n  b,\n]\n"
      ]
  , RuleCase "tuple-param-lambda"
      [ ("let v = map((a, b) => a + b, zip(xs, ys))\n", [(1, 13)])
      , ("let v = map((k, v) => k, M.toList(m))\n", [(1, 13)])
      , ("let v = filter((a, b) => a > b, [(1, 2), (3, 4)])\n", [(1, 16)])
      , ("let v = forM_(zip3(as, bs, cs), (a, b, c) => print(a))\n", [(1, 33)])
      ]
      [ "let v = map(((a, b)) => a + b, zip(xs, ys))\n"
      , "let v = zipWith((a, b) => a + b, xs, ys)\n"
      , "let v = foldl((acc, x) => acc + x, 0, xs)\n"
        -- one parameter
      , "let v = map(p => fst(p), zip(xs, ys))\n"
        -- the tuples have another size
      , "let v = foldr((a, b) => a, 0, [(1, 2, 3)])\n"
      , "let v = map((a, b) => a, [1, 2])\n"
      ]
  , RuleCase "pure-block-statement"
      [ ("fn f(x: Int): Int {\n  print(x)\n  x + 1\n}\n", [(2, 3)])
      , ("fn f(x: Int): Int = {\n  let y = x\n  log(y)\n  y\n}\n", [(3, 3)])
      , ("fn f(x: Int): (Int, Int) {\n  check(x)\n  (x, x)\n}\n", [(2, 3)])
      , ("fn f(x: Int): Int -> Bool {\n  check(x)\n  even\n}\n", [(2, 3)])
      ]
      [ "fn f(x: Int): IO<Int> {\n  print(x)\n  pure(x + 1)\n}\n"
      , "fn f<m>(x: Int): m<Int> where Monad<m> {\n  step(x)\n  pure(x)\n}\n"
        -- a bind says the block is monadic, whatever the type is called
      , "fn f(x: Int): Parser {\n  let y <- item\n  skip(y)\n  done\n}\n"
        -- only declarations before the value
      , "fn f(x: Int): Int {\n  let y = x\n  y + 1\n}\n"
        -- no inline annotation: nothing is known about the type
      , "fn f(x) {\n  print(x)\n  x + 1\n}\n"
        -- the result of the function type is an application
      , "fn f(x: Int): Int -> IO<()> {\n  check(x)\n  print\n}\n"
        -- a syntax error in the block: the statements are not what they seem
      , "fn f(x: Int): Int {\n  let y = g x\n  y\n}\n"
        -- a nested block is somebody else's
      , "fn f(x: Int): Int = run {\n  step(x)\n  done\n}\n"
      ]
  , RuleCase "export-doc-heading"
      [ ("module M (\n  /// * Queries\n  f,\n  /// $notes\n  g,\n)\n", [(2, 3), (4, 3)])
      , ("module M (\n  f, /// ** Sub\n  g,\n)\n", [(2, 6)])
      ]
      [ "module M (\n  /// The queries.\n  f,\n  // * a plain comment\n  g,\n)\n"
      , "module M (f)\n\n/// * a list item in the documentation of f\nlet f = 1\n"
      ]
  , RuleCase "export-qualified-module"
      [ ("module M (module F)\nimport Data.Foldable as F\n", [(1, 18)])
      , ("module M (f, module Data.Map)\nimport qualified Data.Map\n", [(1, 21)])
      ]
      [ "module M (module Data.Foldable)\nimport Data.Foldable\n"
        -- one unqualified import under the name is enough
      , "module M (module F)\nimport Data.Foldable as F\nimport F\n"
        -- the module itself, or a name no import has
      , "module M (module M)\nimport Data.Foldable as F\n"
      ]
  , RuleCase "newline-open-paren"
      [ (block ["foo(1)", "(a, b)"], [(3, 3)])
      , (block ["let x <- get", "(put)(x)"], [(3, 3)])
        -- after a declaration only when it is indented like a continuation
      , (block ["let x = f", "  (1, 2)", "x"], [(3, 5)])
      , ("let x = f\n  (1)\n", [(2, 3)])
      ]
      [ block ["foo(1)", "pure((a, b))"]
        -- the value of a pure block
      , block ["let a = 1", "(a, a)"]
        -- an explicit semicolon says it is meant
      , block ["foo(1);", "(a, b)"]
      , block ["let x = f(", "  1, 2)", "x"]
      , "let x = [\n  (1, 2),\n  (3, 4)\n]\n"
      ]
  , RuleCase "newline-prefix-operator"
      [ (block ["foo(a)", "-b"], [(3, 3)])
      , (block ["let x = a", "  -b", "x"], [(3, 5)])
      , (block ["let x = xs", "  !i", "x"], [(3, 5)])
      ]
      [ block ["let x = a", "  - b", "x"]
      , block ["let x = a -", "  b", "x"]
        -- the value of a pure block
      , block ["let a = 1", "-a"]
      , block ["foo(a);", "-b"]
      , "let x = (a\n  - b)\n"
      ]
  , RuleCase "newline-pragma"
      [ ("data T {\n  x: {-# UNPACK #-}\n    !Int\n}\n", [(2, 6)])
      , (block ["{-# SCC \"x\" #-}", "foo"], [(2, 3)])
      , ("instance {-# OVERLAPPING #-}\n  Show<T> {}\n", [(1, 10)])
      ]
      [ "data T {\n  x: {-# UNPACK #-} !Int\n}\n"
      , "{-# INLINE f #-}\nfn f(x) = x\n"
        -- inside parentheses a line break means nothing
      , "data T = A({-# UNPACK #-}\n  !Int)\n"
      , "let v = {-# SCC \"x\" #-} foo\n"
      ]
  , RuleCase "newline-backtick"
      [ (block ["foo", "`match`(x)"], [(3, 3)])
      , (block ["foo(1)", "`fn`"], [(3, 3)])
      , (block ["foo", "`go`(x)"], [(3, 3)])
      ]
      [ block ["foo", "  `div` x"]
      , block ["foo", "  `div` (x + 1)"]
      , block ["foo;", "(`match`)(x)"]
      , block ["foo `match` (x)"]
      ]
  ]

-- | The arguments are the example files and the test programs of the
-- emitter (name, source).
lintTests :: [(String, Text)] -> [(FilePath, Text)] -> TestTree
lintTests examples programs = testGroup "lint"
  [ testGroup "every rule: findings" $
      [ testCase (T.unpack (rcRule rc) ++ " " ++ show i ++ ": " ++ show src) $
          sort [(l, c) | (r, l, c) <- findings src, r == rcRule rc] @?= sort want
      | rc <- ruleCases, (i, (src, want)) <- zip [1 :: Int ..] (rcHits rc) ]
  , testGroup "every rule: similar input without a finding" $
      [ testCase (T.unpack (rcRule rc) ++ " " ++ show i ++ ": " ++ show src) $
          [x | x@(r, _, _) <- findings src, r == rcRule rc] @?= []
      | rc <- ruleCases, (i, src) <- zip [1 :: Int ..] (rcMiss rc) ]
  , testCase "every rule has both kinds of cases" $ do
      sort (map rcRule ruleCases) @?= sort (map lrName lintRules)
      [rcRule rc | rc <- ruleCases, null (rcHits rc) || null (rcMiss rc)] @?= []
  , testCase "the rules and their levels" $
      [(lrCode r, lrName r, lrSeverity r) | r <- lintRules, "L" `T.isPrefixOf` lrCode r] @?=
        [ ("L1", "cons-as-annotation", SevError), ("L2", "let-call-unit", SevWarning)
        , ("L3", "unit-call-pure", SevError), ("L4", "shadowing-let", SevError)
        , ("L5", "return-not-last", SevWarning), ("L6", "empty-parens", SevWarning)
        , ("L7", "nullary-lambda", SevWarning), ("L8", "hole-in-operator-arg", SevWarning)
        , ("L9", "tuple-trailing-comma", SevWarning)
        , ("L10", "js-operator", SevWarning), ("L11", "tuple-param-lambda", SevInfo)
        , ("L12", "pure-block-statement", SevInfo), ("L13", "negation-precedence", SevWarning)
        , ("L14", "pun-in-trailing-block", SevWarning), ("L15", "trailing-lambda-scope", SevWarning)
        , ("L16", "constraint-in-return-type", SevWarning), ("L17", "glued-operator", SevWarning)
        , ("L18", "export-doc-heading", SevWarning)
        , ("L19", "export-qualified-module", SevWarning) ]
  , testCase "the level of a finding is the level of its rule" $ do
      let sev src = [(diagRule d, diagSeverity d) | d <- lintSource defaultLintConfig src]
      sev "let v = match (l) { (x : xs) -> 1 }\n" @?= [("lint/cons-as-annotation", SevError)]
      sev "let v = () => 1\n" @?= [("lint/nullary-lambda", SevWarning)]
      sev "let v = map((a, b) => a, zip(xs, ys))\n" @?= [("lint/tuple-param-lambda", SevInfo)]
  , testCase "a remark is printed as info and does not fail anything" $ do
      let src = "let v = map((a, b) => a, zip(xs, ys))\n"
          ds = lintSource defaultLintConfig src
      map isError ds @?= [False]
      assertBool "the header says info" (any (": info: [lint/tuple-param-lambda]" `T.isInfixOf`) (map (renderDiagnostic "A.curly" src) ds))
  , testGroup "messages"
      [ testCase "the advice is written with the names of the source" $ do
          let msgs src = map diagMessage (lintSource defaultLintConfig src)
          msgs (block ["let line = getLine()", "pure(line)"]) @?=
            ["if `getLine` is an action and you want its result, write `let line <- getLine()`; `=` only gives the action itself another name"]
          msgs "let v = map(_ + 1, xs)\n" @?= ["a placeholder can only be a whole argument; here write `(+ 1)` or `x => x + 1`"]
          msgs "let v = -x ^ 2\n" @?=
            ["curly's negation binds tighter than any infix operator, so this is `(-x) ^ 2`, unlike Haskell 2010's `-(x ^ 2)`; add parentheses to make it explicit"]
          msgs "let v = p { age }\n" @?= ["this passes `age` to `p`; a record update is written `{ ...p, age }`"]
      ]
  , testGroup "curly-ignore comments"
      [ testCase "at the end of the line" $
          findings "let v = () => 1 // curly-ignore: nullary-lambda\n" @?= []
      , testCase "on the line before" $
          findings "// curly-ignore: nullary-lambda\nlet v = () => 1\n" @?= []
      , testCase "by code, by identifier, several rules" $ do
          findings "let v = () => f()() // curly-ignore: L7, lint/empty-parens\n" @?= []
          findings "let v = () => f()() // curly-ignore: l6\n" @?= [("nullary-lambda", 1, 9)]
      , testCase "only the named rule, only that line" $ do
          findings "let v = () => 1 // curly-ignore: empty-parens\n" @?= [("nullary-lambda", 1, 9)]
          findings "// curly-ignore: nullary-lambda\nlet v = () => 1\nlet w = () => 2\n" @?= [("nullary-lambda", 3, 9)]
          findings "let v = () => 1\n// curly-ignore: nullary-lambda\n" @?= [("nullary-lambda", 1, 9)]
      , testCase "an ordinary comment that mentions the words does nothing" $
          findings "let v = () => 1 // see curly-ignore: nullary-lambda\n" @?= [("nullary-lambda", 1, 9)]
      ]
  , testGroup "configuration"
      [ testCase "modes" $ do
          let src = "let v = match (l) { (x : xs) -> () => 1 }\n"
              sev cfg = [diagSeverity d | d <- lintSource cfg src]
          sev defaultLintConfig @?= [SevError, SevWarning]
          sev defaultLintConfig { lcMode = ModeOff } @?= []
          sev defaultLintConfig { lcMode = ModeWarn } @?= [SevWarning, SevWarning]
          sev defaultLintConfig { lcMode = ModeError } @?= [SevError, SevError]
      , testCase "a rule's own level wins over the mode" $ do
          let src = "let v = match (l) { (x : xs) -> () => 1 }\n"
              run cfg = [(diagRule d, diagSeverity d) | d <- lintSource cfg src]
          run (LintConfig ModeDefault (M.fromList [("cons-as-annotation", LevelOff)]))
            @?= [("lint/nullary-lambda", SevWarning)]
          run (LintConfig ModeOff (M.fromList [("nullary-lambda", LevelError)]))
            @?= [("lint/nullary-lambda", SevError)]
          run (LintConfig ModeError (M.fromList [("cons-as-annotation", LevelWarning)]))
            @?= [("lint/cons-as-annotation", SevWarning), ("lint/nullary-lambda", SevError)]
      , testCase "command line options" $ do
          let opt o = lintOption o defaultLintConfig
          opt "--lint=off" @?= Just (Right (LintConfig ModeOff M.empty))
          opt "--lint=warn" @?= Just (Right (LintConfig ModeWarn M.empty))
          opt "--lint=error" @?= Just (Right (LintConfig ModeError M.empty))
          opt "--no-lint=L7,empty-parens" @?=
            Just (Right (LintConfig ModeDefault (M.fromList [("nullary-lambda", LevelOff), ("empty-parens", LevelOff)])))
          opt "--lint-error=lint/let-call-unit" @?=
            Just (Right (LintConfig ModeDefault (M.fromList [("let-call-unit", LevelError)])))
          opt "--lint-warn=L1" @?=
            Just (Right (LintConfig ModeDefault (M.fromList [("cons-as-annotation", LevelWarning)])))
          opt "--lint-info=L1" @?=
            Just (Right (LintConfig ModeDefault (M.fromList [("cons-as-annotation", LevelInfo)])))
          opt "--lint-warn=L11" @?=
            Just (Right (LintConfig ModeDefault (M.fromList [("tuple-param-lambda", LevelWarning)])))
          opt "--check" @?= Nothing
          opt "src" @?= Nothing
          either (const True) (const False) <$> opt "--lint=loud" @?= Just True
          either (const True) (const False) <$> opt "--no-lint=L99" @?= Just True
      , testCase "names and codes are unique and resolve to their rule" $ do
          let keys = concat [[lrName r, lrCode r] | r <- lintRules]
          length (nub keys) @?= length keys
          [k | r <- lintRules, k <- [lrName r, lrCode r, lintRuleId r], fmap lrName (findLintRule k) /= Just (lrName r)] @?= []
      ]
  , testGroup "what the lint leaves alone"
      [ testCase "a finding does not change what the parser reports" $ do
          let src = "let v = () => 1\n"
          map diagRule (parseDiagnostics (parseModule src)) @?= []
      , testCase "a file with syntax errors is linted where it parsed" $
          findings "let a = f x\nlet v = () => 1\n" @?= [("nullary-lambda", 2, 9)]
      , testCase "a duplicate let of one group is the parser's error only" $
          findings (block ["let x = 1", "let x = x + 1", "pure(x)"]) @?= []
      , testCase "the example program (test/data/examples/program.curly)" $
          case lookup "program" examples of
            Just src -> findings src @?= []
            Nothing -> assertFailure "no example named program"
      , testGroup "the test programs of the emitter"
          [ testCase name $ findings src @?= M.findWithDefault [] name expected
          | (name, src) <- programs ]
      ]
  ]
  where
    -- Expressions.curly has a `() => 9` on purpose
    expected = M.fromList [("Expressions.curly", [("nullary-lambda", 36, 4)])]
