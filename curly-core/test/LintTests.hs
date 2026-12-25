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
      [ "let v = match (l) { [x, ...xs] -> 1 }\n"
      , "let v = match (l) { (x : Int) -> 1 }\n"
      , "let v = match (l) { (x : [a]) -> 1 }\n"
        -- bound by the type parameters of the enclosing fn
      , "fn f<a>(y: a): a = match (y) { (z : a) -> z }\n"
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
      ]
      [ block ["pure(())"]
      , block ["pure(x)"]
      , block ["M.pure()"]
      , block ["purely()"]
      ]
  , RuleCase "shadowing-let"
      [ ("fn f(x) {\n  let x = x + 1\n  x\n}\n", [(2, 11)])
      , (block ["let n <- get()", "let n = n + n", "pure(n)"], [(3, 11), (3, 15)])
        -- another let group: the parser's duplicate check does not see it
      , (block ["let n = 1", "tick()", "let n = n + 1", "pure(n)"], [(4, 11)])
      , ("fn f(xs) = match (xs) {\n  [y, ...ys] -> { let ys = tail(ys); ys }\n  _ -> []\n}\n", [(2, 33)])
      , ("fn f(r) {\n  let (a, r) = split(r)\n  a\n}\n", [(2, 22)])
      , ("fn f(x) {\n  let p = P { x }\n  let x = P { x }\n  p\n}\n", [(3, 15)])
      , ("fn f(x) {\n  let x = h(g(x)?, x)\n  pure(x)\n}\n", [(2, 20)])
      , ("fn f(x) {\n  let x = y => { let z = g(x)?; pure(z) }\n  x\n}\n", [(2, 28)])
      ]
      [ -- a recursive definition: nothing was bound before
        block ["let xs = [1, ...xs]", "pure(xs)"]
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
        -- the action of a `?` runs before the definition
      , "fn f(x) {\n  let x = g(x)?\n  pure(x)\n}\n"
      , "fn f(x) {\n  let x = h(g(x)?)\n  pure(x)\n}\n"
      ]
  , RuleCase "pure-not-last"
      [ (block ["pure(1)", "pure(2)"], [(2, 3)])
      , (block ["when(c) {", "  pure(0)", "  log(1)", "}", "pure(2)"], [(3, 5)])
      ]
      [ block ["step()", "pure(1)"]
      , block ["let x <- pure(1)", "pure(x)"]
      , block ["M.pure(1)", "pure(2)"]
      , block ["purely(1)", "pure(2)"]
      , block ["if (c) { return pure(1) }", "pure(2)"]
      ]
  , RuleCase "return-nothing"
      [ (block ["if (c) { return [] }", "[x]"], [(2, 12)])
      , (block ["if (c) { return mempty }", "x"], [(2, 12)])
      ]
      [ block ["if (c) { return [[]] }", "[x]"]
      , block ["if (c) { return pure([]) }", "x"]
      ]
  , RuleCase "return-last"
      [ (block ["step()", "return pure(1)"], [(3, 3)])
      , ("let v = f(x => { return x })\n", [(1, 18)])
      , (block ["forM_(xs) { x => return x }", "y"], [(2, 20)])
      ]
      [ block ["if (c) { return 1 }", "2"]
      , block ["if (c) { return 1 } else { return 2 }"]
        -- the parser reports these two itself
      , block ["when(c) { return pure(1) }", "x"]
      , block ["return"]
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
  , RuleCase "js-operator"
      [ ("let v = a !== b\n", [(1, 11)])
      , ("let v = a === b\n", [(1, 11)])
      , ("let v = foldr((===), xs)\n", [(1, 16)])
      , ("let v = if (!done) a else b\n", [(1, 13)])
      ]
      [ "let v = a != b\n"
      , "let v = a == b\n"
      , "let v = a ! b\n"
      , "let v = not(done)\n"
        -- the file defines the operator itself
      , "fn (===)(a, b) = not(a == b)\nlet v = 1 === 2\n"
        -- a bang pattern
      , "fn f(!x) = x\n"
      ]
  , RuleCase "pun-in-trailing-block"
      [ ("let v = p { age }\n", [(1, 11)])
      , ("let v = cfg.user { name }\n", [(1, 18)])
      ]
      [ "let v = { ...p, age = age }\n"
      , "let v = P { age }\n"
      , "let v = forever { tick() }\n"
      , "let v = f(x) { age }\n"
      , "let v = p { age; name }\n"
      ]
  , RuleCase "constraint-in-return-type"
      [ ("fn f<a>(x: a): Show<a> => String = show(x)\n", [(1, 24)])
      , ("fn f(x: a): (Show<a>, Eq<a>) => String = show(x)\n", [(1, 30)])
      ]
      [ "fn f<a>(x: a): String where Show<a> = show(x)\n"
        -- not at the top of the return type
      , "fn f(x: Int): (Show<a> => a) = undefined\n"
      , "fn f(g: (Show<a> => a)): Int = 1\n"
      ]
  , RuleCase "glued-operator"
      [ ("let v = x=>-x\n", [(1, 10)])
      , ("let v = (a, b) =>-a\n", [(1, 16)])
      , ("let v = (x ->- y)\n", [(1, 12)])
      , (block ["when(a =/ b) {", "  pure(())", "}"], [(2, 10)])
        -- a `?` that touches its operand and is followed by more symbols
      , (block ["print(g()?+1)"], [(2, 12)])
      , (block ["print(g()?? 1)"], [(2, 12)])
      , (block ["print((g()?: Int))"], [(2, 13)])
      ]
      [ "let v = x => -x\n"
      , "let v = a == b\n"
      , "let v = f =<< g\n"
      , "let v = a <= b\n"
        -- an arrow at the end of an operator is not a glued arrow
      , "let v = f >=> g\n"
        -- operators the file itself names
      , "fn (=>-)(a, b) = a\nlet v = x =>- y\n"
      , "import Ops { (->-) }\nlet v = x ->- y\n"
      , "infixr 1 =>>>\nlet v = x =>>> y\n"
        -- an operator with blanks around it, a mark with a blank behind it
      , block ["print(a ?+ b)", "print(a ?? b)", "print(g()? + 1)"]
      , "fn (?+)(a, b) = a\n" <> block ["print(g()?+1)"]
        -- reported by the js-operator rule
      , "let v = a === b\n"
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
      , ("fn f(x: Int): Int {\n  let y = x\n  log(y)\n  y\n}\n", [(3, 3)])
      , ("fn f(x: Int): (Int, Int) {\n  check(x)\n  (x, x)\n}\n", [(2, 3)])
      , ("fn f(x: Int): Int -> Bool {\n  check(x)\n  even\n}\n", [(2, 3)])
        -- in the body of a loop the last statement is no value either
      , ("fn f(xs: [Int]): Int {\n  for (let x <- xs) {\n    x + 1\n  }\n  0\n}\n", [(3, 5)])
      , ("fn f(n: Int): Int {\n  var i = 0\n  while (i < n) {\n    for (let x <- [i]) { log(x) }\n    i = i + 1\n  }\n  i\n}\n", [(4, 26)])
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
        -- a loop of an action; a loop of definitions, assignments and jumps
      , "fn f(xs: [Int]): IO<()> {\n  for (let x <- xs) {\n    print(x)\n  }\n}\n"
      , "fn f(xs: [Int]): Int {\n  var t = 0\n  for (let x <- xs) {\n    if (x > 1) { continue }\n    let y = x\n    t = t + y\n  }\n  t\n}\n"
      ]
  , RuleCase "no-exports"
      [ ("module M\nlet x = 1\n", [(1, 8)]) ]
      [ "module Main\nlet x = 1\n"
      , "let x = 1\n"
      , "export module M\nlet x = 1\n"
      , "module M\nexport let x = 1\n"
      , "module M\nexport { x }\nlet x = 1\n"
      , "module M\nexport import N\n"
      , "module M\ninstance C<Int>\n"
      ]
  , RuleCase "curried-call"
      [ ("let v = g(a)(b)\n", [(1, 13)])
      , ("let v = M.g(a, b)(c)\n", [(1, 18)])
      ]
      [ "let v = g(a, b)\n"
      , "let v = (g(a))(b)\n"
      , "let v = g()(b)\n"
      , "let v = (x => x)(b)\n"
      ]
  , RuleCase "piped-division"
      [ ("let v = n & div(2)\n", [(1, 13)]) ]
      [ "let v = div(n, 2)\n"
      , "let v = n & max(2)\n"
      , "let v = n & (x => div(x, 2))\n"
      ]
  , RuleCase "comparison-as-type-arguments"
      [ ("let v = f(a<b, c>(d))\n", [(1, 12)]) ]
      [ "let v = f(a < b, c > (d))\n"
      , "let v = f(read<Int>(d))\n"
      , "let v = a<b, c>(d)\n"
      ]
  , RuleCase "lowercase-type"
      [ ("fn f(x: int): string = show(x)\n", [(1, 9), (1, 15)])
      , ("let v: [bool] = []\n", [(1, 9)])
      ]
      [ "fn f(x: Int): String = show(x)\n"
      , "fn f<a>(x: a, y: integral): [a] = [x]\n"
      , "let int = 1\nlet v = int + 1\n"
      ]
  , RuleCase "literal-guard"
      [ ("let v = match (x) { 0 | 1 -> 1; _ -> 3 }\n", [(1, 25)])
      , ("let v = match (c) {\n  'a' | 'b' -> 1\n  _ -> 3\n}\n", [(2, 9)])
      ]
      [ "let v = match (x) { n | n > 1 -> 1; _ -> 3 }\n"
      , "let v = match (x) { 0, 1 -> 1; _ -> 3 }\n"
      , "let v = match (x) { n | True -> 1 }\n"
      ]
  , RuleCase "loop-without-yield"
      [ (block ["let ys <- for (let x <- xs) { print(x) }", "pure(ys)"], [(2, 13)])
      , (block ["var ys = while (c) { if (c) { break } }", "pure(ys)"], [(2, 12)])
      , ("fn f(xs) = g(for (let x <- xs) { h(x) })\n", [(1, 14)])
        -- the `yield` of a loop inside belongs to that loop
      , ("fn f(xs) = for (let x <- xs) {\n  let ys = for (let y <- x) { yield y }\n  g(ys)\n}\n", [(1, 12)])
        -- a call of a function with that name
      , ("fn f(xs) = for (let x <- xs) { `yield`(x) }\n", [(1, 12)])
      ]
      [ block ["let ys <- for (let x <- xs) { print(x); yield x }", "pure(ys)"]
        -- through a branch and a loop that is a statement
      , "fn f(xs) = for (let x <- xs) { while (c) { if (x) { yield x } } }\n"
        -- a loop that is a statement
      , block ["for (let x <- xs) { print(x) }"]
      , "fn f(xs) = match (xs) {\n  [] -> for (let x <- xs) { g(x) }\n  _ -> g(xs)\n}\n"
      ]
  , RuleCase "loop-as-comprehension"
      [ ("fn f(xs: [Int]) = for (let x <- xs, x > 0) { yield x * x }\n", [(1, 19)])
      , (block ["let ys = for (let x <- [1 .. 9]) { yield x }", "pure(ys)"], [(2, 12)])
      , ("fn f(xs: [(Int, Int)]) = g(for (let (a, b) <- xs, let c = a + b) { yield c })\n", [(1, 28)])
        -- what the loop goes through is a list by the way it is written
      , ("let v = for (let x <- [a, b], let y <- [z | let z <- x], let c <- \"ab\", let d <- (e : [Int])) { yield (y, c, d) }\n", [(1, 9)])
      , ("fn f(s: String, n: Int) {\n  let xs: [Int] = g(n)\n  h(for (let c <- s, let x <- xs) { yield (c, x) })\n}\n", [(3, 5)])
      ]
      [ "fn f(xs) = [x * x | let x <- xs, x > 0]\n"
        -- a `for` goes through everything `Foldable`, a comprehension through
        -- lists: a name without a type, a call, a field, a `Set`, a `Maybe`
      , "fn f(xs) = for (let x <- xs, x > 0) { yield x * x }\n"
      , "fn f() = for (let x <- Set.fromList([3, 1, 2])) { yield x * 10 }\n"
      , "fn f(s: Set<Int>, m: Maybe<Int>) = g(for (let x <- s) { yield x }, for (let x <- m) { yield x })\n"
      , "fn f(p: P) = for (let x <- p.items) { yield x }\n"
        -- one of several generators is none
      , "fn f(xs: [Int], m) = for (let x <- xs, let y <- m) { yield x + y }\n"
        -- a name that the function declares twice
      , "fn f(xs: [Int]) {\n  let g = xs => for (let x <- xs) { yield x }\n  g(xs)\n}\n"
        -- a body with statements
      , "fn f(xs) = for (let x <- xs) { if (x > 0) { yield x * x } }\n"
      , "fn f(xs) = for (let x <- xs) { yield x; yield x }\n"
      , "fn f(xs) = for (let x <- xs) { let y = x * x; yield y }\n"
        -- a `while` has no generator
      , "fn f(xs) = while (c) { yield 1 }\n"
        -- a loop that is a statement, with a function called `yield`
      , block ["for (let x <- xs) { yield(x) }"]
        -- a comprehension runs no actions
      , block ["let ys <- for (let x <- xs) { yield g(x)? }", "pure(ys)"]
      ]
  , RuleCase "bind-mark-let"
      [ (block ["let x = getLine()?", "pure(x)"], [(2, 20)])
      , (block ["let n: Int = count()?", "pure(n)"], [(2, 23)])
      , (block ["let !s = g()?", "pure(s)"], [(2, 15)])
        -- a result that is dropped
      , (block ["let _ = save()?", "pure(1)"], [(2, 17)])
      , (block ["for (let x <- xs) {", "  let _ = save(x)?", "}", "pure(1)"], [(3, 20)])
      ]
      [ block ["let x <- getLine()", "pure(x)"]
      , block ["let _ <- save()", "pure(1)"]
        -- the result is used inside a larger expression
      , block ["let x = length(getLine()?)", "pure(x)"]
        -- a pattern: the parts of the result
      , block ["let (a, b) = pair()?", "pure(a)"]
      ]
  , RuleCase "bind-mark-pattern"
      [ (block ["let Just(x) = find()?", "pure(x)"], [(2, 7)])
      , (block ["let [a, b] = g()?", "pure(a + b)"], [(2, 7)])
      ]
      [ block ["let Just(x) <- find()", "pure(x)"]
      , block ["let Just(x) = find()? else { return pure(0) }", "pure(x)"]
        -- a pattern that always matches
      , block ["let (a, b) = pair()?", "pure(a)"]
        -- an ordinary definition whose right side uses a result
      , block ["let Just(x) = h(find()?)", "pure(x)"]
      ]
  , RuleCase "show-insert-string"
      [ ("fn greet(name: String): String = \"hello #{name}\"\n", [(1, 43)])
      , ("fn f(c: Char, t: Text, u: T.Text): Text = \"#{c} #{t} #{(u)}\"\n", [(1, 46), (1, 51), (1, 57)])
      , (block ["let line: String = g()", "var n: Text = h()", "putStrLn(\"#{line} #{n}\")"], [(4, 15), (4, 23)])
        -- a literal, a string with insertions, a call of `show`
      , (block ["putStrLn(\"#{\"a\"} #{'c'} #{\"a ${b}\"}\")"], [(2, 15), (2, 22), (2, 29)])
      , (block ["putStrLn(\"n = #{show(n)}\")"], [(2, 19)])
        -- a parameter of a lambda with its type
      , ("fn f(xs: [String]) = map((x: String) => \"<#{x}>\", xs)\n", [(1, 45)])
      ]
      [ "fn greet(name: String): String = \"hello ${name}\"\n"
      , "fn greet(name: String, n: Int): String = \"${name} is #{n} or #{length(name)}\"\n"
        -- a string in a structure, and the quotes that are wanted
      , "fn f(name: String): String = \"#{Just(name)} #{[name]} ${show(name)}\"\n"
        -- a name without a type, and a name of a type that is not known to be a string
      , block ["let line = g()", "putStrLn(\"#{line}\")"]
      , "fn f(name: Name, xs: [String]): String = \"#{name} #{xs}\"\n"
        -- the name is declared a second time
      , "fn f(x: String): String {\n  let y = match (g(x)) { Just(x) -> \"#{x}\"; Nothing -> \"\" }\n  y\n}\n"
        -- a name of the function around
      , "fn f(x: String): [String] {\n  fn g(n: Int): String = \"#{x} #{n}\"\n  map(g, [1])\n}\n"
        -- `show` with something else around it, and a function of another name
      , block ["putStrLn(\"#{length(show(n))} #{M.show(n)} #{showHex(n, \"\")}\")"]
        -- the characters, not an insertion
      , block ["putStrLn(\"\\#{name} # {name}\")"]
      ]
  , RuleCase "newline-open-paren"
      [ (block ["foo(1)", "(a, b)"], [(3, 3)])
      , (block ["let x <- get", "(put)(x)"], [(3, 3)])
        -- after a declaration only when it is indented like a continuation
      , (block ["let x = f", "  (1, 2)", "x"], [(3, 5)])
      , (block ["var x = 1", "x = f", "  (1, 2)", "x"], [(4, 5)])
      ]
      [ block ["foo(1)", "pure((a, b))"]
        -- the value of a pure block
      , block ["let a = 1", "(a, a)"]
      , block ["var a = 1", "(a, a)"]
      , block ["var a = 1", "a = 2", "(a, a)"]
        -- an explicit semicolon says it is meant
      , block ["foo(1);", "(a, b)"]
      , block ["let x = f(", "  1, 2)", "x"]
      , "let x = [\n  (1, 2),\n  (3, 4)\n]\n"
      ]
  , RuleCase "clause-on-new-line"
      [ ("fn f() {\n  try { g() }\n  finally { h() }\n}\n", [(3, 3)])
      , ("fn f() {\n  try { g() }\n  catch (e) { h() }\n}\n", [(3, 3)])
      , ("fn f() {\n  try { g() }\n  catch (Con(x)) { h() }\n}\n", [(3, 3)])
      , ("fn f() {\n  let r <- try { g() }\n  finally { h() }\n}\n", [(3, 3)])
      ]
      [ "fn f() {\n  try { g() } finally { h() }\n}\n"
      , "fn f() {\n  try { g() }\n  k()\n  finally { h() }\n}\n"
      , "fn f() {\n  try { g() }\n  finally(a, b)\n}\n"
      , "fn f() {\n  try { g() }\n  catch(a, b)\n}\n"
      , "fn f() {\n  try(g())\n  finally { h() }\n}\n"
      ]
  , RuleCase "unreachable-catch"
      [ ("fn f() {\n  try { g() } catch (e: SomeException) { throwIO(e) } catch (e: T) { k() }\n}\n", [(2, 55)])
      , ("fn f() {\n  try { g() } catch (e: T) { h() } catch (_: T) { k() } catch (e: U) { k() }\n}\n", [(2, 36)])
      , ("fn f() {\n  try { g() } catch (e: E.SomeException) { throwIO(e) } catch (e: T) { k() } catch (U(x)) { k() }\n}\n", [(2, 57), (2, 78)])
        -- the same constructor again, behind a clause that takes every value of it
      , ("fn f() {\n  try { g() } catch (T(n)) { h() } catch (T(m)) { k() }\n}\n", [(2, 36)])
      , ("fn f() {\n  try { g() } catch (T(_, (a, b))) { h() } catch (U) { k() } catch (U) { k() } catch (T(1, c)) { k() }\n}\n", [(2, 62), (2, 80)])
      ]
      [ "fn f() {\n  try { g() } catch (e: T) { h() } catch (e: SomeException) { throwIO(e) }\n}\n"
        -- a pattern with a constructor can fail
      , "fn f() {\n  try { g() } catch (T(1)) { h() } catch (T(n)) { k() } catch (e: T) { k() }\n}\n"
      , "fn f() {\n  try { g() } catch (e: M.T) { h() } catch (e: N.T) { k() }\n}\n"
      , "fn f() {\n  try { g() } catch (e: T) { h() } finally { k() }\n}\n"
        -- another constructor, and one whose fields were not all taken
      , "fn f() {\n  try { g() } catch (T(n)) { h() } catch (U(n)) { k() } catch (M.T(n)) { k() }\n}\n"
      , "fn f() {\n  try { g() } catch (T(Just(n))) { h() } catch (T(m)) { k() } catch (R { x }) { k() } catch (R { x }) { k() }\n}\n"
      ]
  , RuleCase "yield-before-return"
      [ ("fn f(xs) {\n  let ys = for (let x <- xs) {\n    if (x < 0) {\n      yield x\n      return Left(x)\n    }\n    yield x\n  }\n  Right(ys)\n}\n", [(4, 7)])
      , ("fn f(xs) {\n  let ys = for (let x <- xs) {\n    yield x\n    if (x < 0) { return 1 } else { return 2 }\n  }\n  0\n}\n", [(3, 5)])
      ]
      [ "fn f(xs) {\n  let ys = for (let x <- xs) {\n    yield x\n    if (x < 0) { return Left(x) }\n  }\n  Right(ys)\n}\n"
      , "fn f(xs) {\n  let ys = for (let x <- xs) {\n    if (x < 0) { return Left(x) }\n    yield x\n  }\n  Right(ys)\n}\n"
        -- the loop goes on, or ends with its list
      , "fn f(xs) {\n  let ys = for (let x <- xs) {\n    yield x\n    if (x < 0) { break } else { continue }\n  }\n  ys\n}\n"
        -- the `return` stands behind the block of the `yield`
      , "fn f(xs) {\n  let ys = for (let x <- xs) {\n    if (x < 0) { yield x } else { return 1 }\n    return 2\n  }\n  0\n}\n"
      ]
  , RuleCase "catch-all"
      [ ("fn f() {\n  try { g() } catch (e: SomeException) { print(e) }\n}\n", [(2, 25)])
      , ("fn f() {\n  try { g() } catch (_: SomeException) { }\n  h()\n}\n", [(2, 25)])
      , ("fn f() {\n  let x <- try { g() } catch (e: E.SomeException) { pure(0) }\n  h(x)\n}\n", [(2, 34)])
      ]
      [ "fn f() {\n  try { g() } catch (e: SomeException) { print(e); throwIO(e) }\n}\n"
      , "fn f() {\n  try { g() } catch (e: SomeException) { if (c) { throw(e) }; print(e) }\n}\n"
      , "fn f() {\n  try { g() } catch (e: SomeException) { return 1 }\n  h()\n}\n"
      , "fn f(xs) {\n  for (let x <- xs) {\n    try { g() } catch (e: SomeException) { print(e); break }\n  }\n}\n"
      , "fn f() {\n  try { g() } catch (e: IOException) { print(e) }\n}\n"
      , "fn f() {\n  try { g() } catch (SomeException(e)) { print(e) }\n}\n"
      , "fn f() {\n  try { g() } catch (e: SomeException) { exitWith(e) }\n}\n"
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
        , ("L5", "pure-not-last", SevWarning), ("L6", "empty-parens", SevWarning)
        , ("L7", "nullary-lambda", SevWarning), ("L10", "js-operator", SevWarning)
        , ("L11", "tuple-param-lambda", SevInfo), ("L12", "pure-block-statement", SevInfo)
        , ("L14", "pun-in-trailing-block", SevWarning), ("L16", "constraint-in-return-type", SevWarning)
        , ("L17", "glued-operator", SevWarning), ("L18", "no-exports", SevWarning)
        , ("L19", "curried-call", SevInfo), ("L20", "piped-division", SevWarning)
        , ("L21", "comparison-as-type-arguments", SevWarning)
        , ("L22", "return-nothing", SevWarning), ("L23", "return-last", SevWarning)
        , ("L24", "lowercase-type", SevWarning), ("L25", "literal-guard", SevWarning)
        , ("L26", "loop-without-yield", SevWarning), ("L27", "loop-as-comprehension", SevInfo)
        , ("L28", "bind-mark-let", SevInfo), ("L29", "bind-mark-pattern", SevWarning)
        , ("L30", "show-insert-string", SevWarning), ("L31", "clause-on-new-line", SevWarning)
        , ("L32", "unreachable-catch", SevWarning), ("L33", "catch-all", SevInfo)
        , ("L34", "yield-before-return", SevWarning) ]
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
          msgs "let v = p { age }\n" @?= ["this passes `age` to `p`; a record update is written `{ ...p, age }`"]
      , testCase "code that spans lines is not joined into one" $ do
          let msgs src = map diagMessage (lintSource defaultLintConfig src)
              one rule src = case [m | (r, m) <- [(diagRule d, diagMessage d) | d <- lintSource defaultLintConfig src], r == rule] of
                [m] -> pure m
                ms -> assertFailure (show (rule, ms))
              inner = ["  let a = 1", "  a"]
          m1 <- one "lint/loop-as-comprehension"
                  "fn f(xs: [Int]): [Int] = for (let x <- xs) {\n  yield match (x) {\n    0 -> 1\n    9 -> 2\n    _ -> x\n  }\n}\n"
          assertBool (T.unpack m1) ("`[e | let x <- xs, …]`" `T.isInfixOf` m1 && not ("match" `T.isInfixOf` m1))
          m2 <- one "lint/pure-not-last" (block (["pure({"] ++ inner ++ ["})", "pure(())"]))
          assertBool (T.unpack m2) ("write `return pure(…)`" `T.isSuffixOf` m2)
          m3 <- one "lint/bind-mark-let" (block (["let v = foo({"] ++ inner ++ ["})?", "pure(v)"]))
          assertBool (T.unpack m3) ("`let v = e?` is `let v <- e`" `T.isPrefixOf` m3)
          m4 <- one "lint/show-insert-string" (block (["putStrLn(\"#{show({"] ++ inner ++ ["})}\")"]))
          assertBool (T.unpack m4) ("write `#{e}`" `T.isSuffixOf` m4)
          m5 <- one "lint/piped-division" (block (["let q = 5 |> div({"] ++ inner ++ ["})", "pure(q)"]))
          assertBool (T.unpack m5) ("this is `div(n, x)`" `T.isInfixOf` m5)
          -- on one line the code is quoted as it stands, without its comments
          msgs "fn f(xs: [Int]) = for (let x <- xs /* all */, x > 0) { yield x * x }\n" @?=
            ["a `for` over a list whose body is one `yield` is a list comprehension, `[x * x | let x <- xs, x > 0]`: a loop is for a body with statements, and builds its whole list before it gives it"]
      ]
  , testGroup "a line with a syntax error"
      [ testCase "a rule that guesses is silent on it" $ do
          let src = "fn f(n: Int): Int {\n  var i = 0\n  while (i < n) { i++ }\n  i\n}\n"
          [diagRule d | d <- lintSource defaultLintConfig src] @?= []
          -- the same statement without the error is a finding
          [diagRule d | d <- lintSource defaultLintConfig "fn f(n: Int): Int {\n  var i = 0\n  while (i < n) { i + 1 }\n  i\n}\n"]
            @?= ["lint/pure-block-statement"]
      , testCase "the other rules, and the other lines, are not" $ do
          [diagRule d | d <- lintSource defaultLintConfig "let v = () => f x\n"] @?= ["lint/nullary-lambda"]
          [(diagRule d, posLine (spanStart (diagSpan d))) | d <- lintSource defaultLintConfig "fn f(n: Int): Int {\n  print(n)\n  n\n}\nlet k = g n\n"]
            @?= [("lint/pure-block-statement", 2)]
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
    expected = M.empty
