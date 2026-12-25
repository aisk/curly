-- |
-- Negative tests: for every targeted message of the lexer and the parser
-- (targeted messages, post-parse checks, unsupported constructs)
-- at least one input, with the rule identifier and the position
-- of the diagnostic.
module NegativeTests (negativeTests) where

import qualified Data.ByteString as BS
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Cst
import Curly.Diagnostic
import Curly.Parser
import TestUtil

-- (rule, line, column, source).  The diagnostic must be present; with
-- 'only', it must be the only one.
data Case = Case { cOnly :: Bool, cRule :: Text, cLine :: Int, cCol :: Int, cSrc :: Text }

only, among :: Text -> Int -> Int -> Text -> Case
only = Case True
among = Case False

cases :: [Case]
cases =
  [ only "lex/dash-comment" 1 11 "let x = 1 -- c\n"
  , only "lex/dash-operator" 1 10 "let y = x--1\n"
  , only "lex/slash-operator" 1 11 "let r = a //~ 2\n"
  , only "lex/unterminated-comment" 2 1 "let x = 1\n/* abc\n"
  , only "lex/unterminated-string" 1 9 "let s = \"abc\n"
  , only "lex/unterminated-pragma" 1 1 "{-# OPTIONS_GHC -Wall\n"
  , only "lex/raw-block" 1 1 "[hs| foo |]\n"
  , only "lex/raw-block" 1 9 "let x = [hs| foo |]\n"
  , only "lex/unterminated-quasi-quote" 1 9 "let x = [sql| foo\n"
  , among "lex/bad-backtick" 1 11 "let x = a ` b\n"
  , only "lex/unexpected-character" 1 11 "let x = 1 \SOH\n"
  , only "lex/unclosed-bracket" 1 10 "let x = f(1\n"
  , among "lex/unmatched-bracket" 1 10 "let x = 1)\n"
  , among "lex/gt-operator-in-type-args" 1 12 "let x: F<a >= b> = 1\n"
  , only "lex/not-equal" 1 11 "let x = a /= b\n"
  , only "lex/double-colon" 1 11 "let x = a :: b\n"
  , only "lex/qualified-keyword" 1 9 "let f = M.do { x }\n"
  , only "lex/cpp-directive" 1 1 "#if X\nlet x = 1\n"
  , only "lex/tab" 1 8 "let x =\t1\n"
  , only "lex/doc-comment-form" 1 11 "let x = 1 //^ after\n"
  , only "lex/doc-comment-form" 1 1 "/** block */\nlet x = 1\n"
  , only "lex/unicode-syntax" 1 11 "let f = a \8594 b\n"
  , only "syntax/juxtaposition" 2 8 "fn f(x) {\n  pure x\n}\n"
  , only "syntax/if-without-else" 1 9 "let x = if (c) a\n"
  , only "syntax/record-update-haskell-style" 1 17 "let q = p { age = 2 }\n"
  , only "syntax/missing-let" 1 1 "x = 1\n"
  , only "syntax/missing-let" 2 3 "let f = do {\n  y = 2\n  y\n}\n"
  , only "syntax/record-colon" 1 18 "let p = Person { name: \"a\" }\n"
  , only "syntax/record-colon" 1 17 "let q = { ...p, age: 2 }\n"
  , only "syntax/object-literal" 1 14 "let p = do { name: \"a\", age: 1 }\n"
  , only "syntax/object-literal" 1 16 "let p = do { x = 1, y = 2 }\n"
  , only "syntax/missing-let" 2 3 "fn f(x: Int): Int {\n  const y = x\n  y\n}\n"
  , only "syntax/missing-let" 2 3 "fn f(x: Int): Int {\n  val y = x\n  y\n}\n"
  , only "syntax/for-generator" 2 14 "fn f(xs: [Int]): Int {\n  for (let x of xs) { return x }\n  0\n}\n"
  , only "syntax/for-generator" 2 14 "fn f(xs: [Int]): Int {\n  for (let x <- xs) { return x }\n  0\n}\n"
  , only "syntax/for-generator" 1 21 "let ys = [x | let x <- xs, x > 0]\n"
  , only "syntax/missing-let" 1 17 "let ys = [x | x in xs]\n"
  , only "syntax/missing-let" 2 8 "fn f(x) {\n  for (y of x) { g(y) }\n}\n"
  , only "syntax/condition-arrow" 1 25 "let z = if (let Just(x) in y) a else b\n"
  , only "syntax/missing-let" 1 15 "let z = if (x in y) a else b\n"
  , only "syntax/signature" 1 1 "f :: Int -> Int\n"
  , only "syntax/spread-with-constructor" 1 18 "let q = Person { ...p, age = 2 }\n"
  , only "syntax/spread-not-first" 1 16 "let q = do { a = 1, ...p }\n"
  , only "syntax/empty-record-update" 1 9 "let q = { ...p }\n"
  , only "syntax/spread-constructor-source" 1 14 "let q = { ...Config, port = 80 }\n"
  , only "syntax/trailing-spread" 1 14 "let q = f(k) { ...s, n = 1 }\n"
  , only "syntax/body-spread" 1 9 "fn f(s) { ...s, n = 1 }\n"
  , only "syntax/trailing-block-not-last" 1 19 "let q = f(a) { x }.y\n"
  , only "syntax/suffix-after-record" 1 20 "let q = C { x = 1 }.x\n"
  , only "syntax/record-wildcard" 1 13 "let q = C { .. }\n"
  , only "syntax/brace-on-new-line" 2 1 "fn f(x)\n{\n  x\n}\n"
  , only "syntax/missing-comma-or-operator" 3 3 "let x = [\n  a\n  b\n]\n"
  , only "syntax/else-without-if" 3 3 "fn f(c) {\n  when(c) { a }\n  else { b }\n}\n"
  , only "syntax/block-after-constructor" 1 16 "let x = Just { a; b }\n"
  , only "syntax/prefix-minus-after-operand" 1 11 "let x = a -b\n"
  , only "syntax/loose-minus-operand" 1 9 "let x = - y\n"
  , only "syntax/tight-minus-operand" 1 15 "let x = if (c)-1 else 1\n"
  , only "syntax/stray-bind-arrow" 1 11 "let x = a <-1\n"
  , only "syntax/operator-spacing" 1 11 "let x = a !b\n"
  , only "syntax/operator-spacing" 1 10 "let x: a !Int = 1\n"
  , only "syntax/reserved-type-variable" 1 8 "let x: family = 1\n"
  , only "syntax/star-kind" 1 13 "let x: Proxy<*> = 1\n"
  , only "syntax/unclosed-type-args" 1 11 "let x: Map<k, v = 1\n"
  , only "syntax/fat-arrow-in-alt" 1 23 "let x = match (e) { p => 1 }\n"
  , only "syntax/thin-arrow-lambda" 1 12 "let f = (x -> x)\n"
  , only "syntax/partial-annotation" 1 14 "fn f(x: Int, y): Int = x\n"
  , only "syntax/partial-annotation" 1 4 "fn f<a>(x: a) = x\n"
  , only "syntax/newline-before-context-keyword" 2 3 "import Data.Map\n  as M\n"
  , only "syntax/brace-on-new-line" 2 3 "import Data.Map\n  { lookup }\n"
  , among "syntax/brace-on-new-line" 3 3 "let f = do {\n  try\n  {\n    g\n  } catch (e: T) { h() }\n}\n"
  , among "syntax/brace-on-new-line" 3 3 "let f = do {\n  let x = (try\n  {\n    g\n  } catch (e: T) { h })?\n  pure(x)\n}\n"
  , only "syntax/brace-on-new-line" 2 1 "let f = try\n{\n  g()\n} catch (e: T) { h() }\n"
  , only "syntax/brace-on-new-line" 3 3 "let f = do {\n  k(try\n  {\n    g()\n  } catch (e: T) { h() })\n}\n"
  , only "syntax/standalone-deriving" 1 1 "deriving instance Show<T>\n"
  , only "syntax/duplicate-definition" 3 7 "let f = do {\n  let x = 1\n  let x = 2\n  x\n}\n"
  , only "syntax/duplicate-definition" 2 10 "let (a, b) = p\nlet Just(a) = q\n"
  , only "syntax/block-must-end-with-expression" 3 1 "let f = do {\n  let x = 1\n}\n"
  , only "syntax/expected-expression" 1 8 "let x =\n"
  , only "syntax/expected-pattern" 1 5 "let = 1\n"
  , only "syntax/expected-type" 1 8 "let x: = 1\n"
  , only "syntax/expected-declaration" 1 1 "+ 1\n"
  , only "syntax/expected-field-name" 1 10 "let x = a.1\n"
  , only "syntax/unexpected-token" 1 12 "let x = (1 = 2)\n"
  , only "syntax/glued-operator" 1 7 "let x =-1\n"
  , only "syntax/annotation-needs-parens" 1 11 "let x = y : Int\n"
  , only "syntax/lambda-params" 1 20 "let f = (x, y) + 1 => x\n"
  , only "syntax/condition-needs-parens" 1 15 "let x = match e { p -> a }\n"
  , only "syntax/type-juxtaposition" 1 12 "let x: Map k v = 1\n"
  , only "syntax/pattern-juxtaposition" 1 11 "fn f(Just x) = x\n"
  , only "syntax/angle-in-pattern" 1 22 "let v = match (e) { C<Int> -> 1 }\n"
  , only "syntax/constructor-juxtaposition" 1 15 "data T { Node Int Int }\n"
  , only "syntax/constructor-context" 1 17 "data T { A(Int) where Show<Int> }\n"
  , only "syntax/constructor-result" 1 11 "data T { A<a>(a): T }\n"
  , only "syntax/data-equals" 1 8 "data T = A | B\n"
  , only "syntax/data-where" 1 8 "data T where { A }\n"
  , only "syntax/kind-signature" 1 8 "data T : Type { A }\n"
  , only "syntax/datatype-context" 1 14 "data Show<a> => T<a> { A }\n"
  , only "syntax/data-body" 1 13 "data T(Int) { A }\n"
  , only "syntax/deriving-after-body" 1 14 "data T { A } deriving Show\n"
  , only "syntax/deriving-parentheses" 1 17 "data T deriving (Show) { A }\n"
  , only "syntax/deriving-stock" 1 17 "data T deriving stock Show { A }\n"
  , only "syntax/deriving-via" 1 22 "data T deriving Show via Int { A }\n"
  , only "syntax/field-names" 1 11 "data T { x, y: Int }\n"
  , only "syntax/lazy-field" 1 12 "data T { A(~Int) }\n"
  , only "syntax/empty-braces" 1 8 "data T {}\n"
  , only "syntax/data-family" 1 6 "data family D<a>\n"
  , only "syntax/body-where" 1 18 "type family F<a> where { F<Int> = Bool }\n"
  , only "syntax/fn-constructor-name" 1 4 "fn Foo(x) = x\n"
  , only "syntax/equals-block" 1 9 "fn f(x) = { x }\n"
  , only "syntax/definition-guard" 1 9 "fn f(x) | x = 1\n"
  , only "syntax/fn-cases" 1 4 "fn { x -> x }\n"
  , only "syntax/fn-expression" 1 9 "let f = fn { x -> x }\n"
  , only "syntax/where-block" 1 13 "fn f(x) = x where { let y = 1 }\n"
  , only "syntax/newtype-constructors" 1 11 "newtype T { A(Int), B(Int) }\n"
  , only "syntax/newtype-fields" 1 10 "newtype T(Int, Int)\n"
  , only "syntax/declaration-head" 1 8 "data T<Int> { A }\n"
  , only "syntax/import-after-declaration" 2 1 "let x = 1\nimport Data.Map\n"
  , only "syntax/misplaced-module-header" 2 1 "let x = 1\nmodule M\n"
  , only "syntax/export-list" 1 10 "module M (f)\nlet f = 1\n"
  , only "syntax/module-where" 1 10 "module M where\nlet x = 1\n"
  , only "syntax/export-twice" 2 1 "export module M\nexport let x = 1\n"
  , only "syntax/import-qualified" 1 8 "import qualified Data.Map as M\n"
  , only "syntax/import-form" 1 8 "import \"base\" Data.Map\n"
  , only "syntax/import-list" 1 17 "import Data.Map (lookup)\n"
  , only "syntax/import-alias-hiding" 1 22 "import Data.Map as M hiding { lookup }\n"
  , only "syntax/export-import-alias" 1 24 "export import Data.Map as M\n"
  , only "syntax/import-own-name" 2 1 "module M\nimport Data.Map as M\n"
  , only "syntax/language-pragma" 1 1 "{-# LANGUAGE GADTs #-}\nlet x = 1\n"
  , only "syntax/pragma" 1 1 "{-# INLINE f #-}\nfn f(x) = x\n"
  , only "syntax/misplaced-attribute" 1 1 "@inline data T\n"
  , only "syntax/unknown-attribute" 1 1 "@nope fn f(x) = x\n"
  , only "syntax/attribute-order" 1 8 "export @inline fn f(x) = x\n"
  , only "syntax/role-name" 1 7 "@role(nominl) data T<a>\n"
  , only "syntax/role" 1 6 "type role T nominal\n"
  , only "syntax/misplaced-export" 1 1 "export instance C<Int>\n"
  , only "syntax/pattern-synonym" 1 1 "pattern P = 1\n"
  , only "syntax/foreign" 1 1 "foreign import ccall \"sin\" s : Double\n"
  , only "syntax/default" 1 1 "default (Int)\n"
  , only "syntax/type-data" 1 6 "type data U = A | B\n"
  , only "syntax/default-signature" 2 3 "class C<a> {\n  default f : a\n}\n"
  , only "syntax/functional-dependency" 1 15 "class C<a, b> | a -> b\n"
  , only "syntax/body-where" 1 12 "class C<a> where { fn f(x: a): Int }\n"
  , only "syntax/class-variable" 2 8 "class C<a> {\n  fn m<a>(x: a): Int\n}\n"
  , only "syntax/associated-type" 1 19 "class C<a> { type family F<a> }\n"
  , only "syntax/context-first" 1 15 "class Show<a> => C<a>\n"
  , only "syntax/empty-braces" 1 12 "class C<a> {}\n"
  , only "syntax/instance-forall" 1 10 "instance forall<a> C<[a]>\n"
  , only "syntax/instance-shorthand" 1 22 "data instance T<Int> { x: Int }\n"
  , only "syntax/deriving-with-body" 1 27 "instance deriving Show<T> { x }\n"
  , only "syntax/bind-outside-block" 1 7 "let x <- e\n"
  , only "syntax/declaration-in-block" 2 3 "let f = do {\n  data T { A }\n  x\n}\n"
  , only "syntax/signature" 1 1 "f : Int -> Int\n"
  , only "syntax/let-constraint" 1 8 "let x: Show<a> => a = 1\n"
  , only "syntax/section" 1 10 "let x = (+ 1)\n"
  , only "syntax/tuple-section" 1 13 "let x = (a, )\n"
  , only "syntax/dollar" 1 11 "let x = f $ y\n"
  , only "syntax/backtick-infix" 1 11 "let x = a `div` b\n"
  , only "syntax/negated-power" 1 9 "let x = -y ^ 2\n"
  , only "syntax/type-application" 1 10 "let x = f@Int(y)\n"
  , only "syntax/multiway-if" 1 12 "let x = if { c -> a }\n"
  , only "syntax/condition-always-true" 1 12 "let z = if (let x = y) a else b\n"
  , only "syntax/condition-arrow" 1 25 "let z = if (let Just(x) <- y) a else b\n"
  , only "syntax/empty-match" 1 15 "let z = match () { x -> x }\n"
  , among "lex/unterminated-string" 1 15 "let s = \"a ${b\"\n"
  , only "lex/unterminated-string" 1 9 "let s = \"\"\"a\n"
  , only "lex/unclosed-bracket" 1 9 "let s = \"a ${b\n"
  , only "syntax/empty-interpolation" 1 14 "let s = \"a ${} b\"\n"
  , only "syntax/empty-interpolation" 1 14 "let s = \"a #{} b\"\n"
  , only "lex/unclosed-bracket" 1 9 "let s = \"a #{b\n"
  , only "syntax/interpolation-format" 1 15 "let s = \"a ${x:5.2f}\"\n"
  , only "syntax/interpolation-format" 1 16 "let s = \"a #{x : Int} ${y}\"\n"
  , only "syntax/interpolation-format" 1 25 "let s = \"${a} #{f(x) + 1: T}\"\n"
  , only "syntax/misplaced-return" 2 13 "fn f(x) {\n  when(x) { return pure(Unit) }\n  g(x)\n}\n"
  , only "syntax/misplaced-return" 1 9 "let y = return 1\n"
  , only "syntax/misplaced-return" 2 15 "fn f(x) {\n  let y = 1 + return 2\n  y\n}\n"
  , among "syntax/misplaced-return" 2 7 "fn f(x) {\n  g({ return 2 })\n}\n"
  , only "syntax/return-value" 2 12 "fn f(x: Bool): Int {\n  if (x) { return }\n  3\n}\n"
  , only "syntax/return-value" 2 10 "let f: Bool -> Int = x => {\n  if (x) return\n  3\n}\n"
  , only "syntax/top-level-bang" 1 5 "let !x = 1\n"
  , only "syntax/break-outside-loop" 2 3 "fn f(x) {\n  break\n}\n"
  , only "syntax/break-outside-loop" 2 29 "fn f(x) {\n  for (let y in x) { g(do { continue }) }\n  y\n}\n"
  , only "syntax/break-outside-loop" 2 38 "fn f(x) {\n  for (let y in x) { forM_(y) { z => break } }\n  y\n}\n"
  , only "syntax/break-outside-loop" 2 33 "fn f(x) {\n  for (let y in x) { mapM_(z => continue, y) }\n}\n"
  , only "syntax/break-outside-loop" 2 33 "fn f(x) {\n  for (let y in x) { mapM_(z => break, y) }\n}\n"
  -- `break` and `continue` where a value is expected, in a loop
  , only "syntax/misplaced-jump" 4 16 "fn f(xs) {\n  var d = 0\n  for (let x in xs) {\n    d = if (x) continue else x\n  }\n  d\n}\n"
  , only "syntax/misplaced-jump" 4 21 "fn f(xs) {\n  var d = 0\n  for (let x in xs) {\n    d = if (x == 9) break else x\n  }\n  d\n}\n"
  , only "syntax/misplaced-jump" 5 12 "fn f(xs) {\n  var d = 0\n  for (let x in xs) {\n    d = match (x) {\n      9 -> break\n      _ -> x * 2\n    }\n  }\n  d\n}\n"
  , only "syntax/misplaced-jump" 3 30 "fn f(xs) {\n  for (let x in xs) {\n    var d = match (x) { 0 -> continue; _ -> x }\n    print(d)\n  }\n}\n"
  , only "syntax/misplaced-jump" 2 55 "fn f(xs) {\n  let ys = for (let x in xs) { yield match (x) { 0 -> continue; _ -> x } }\n  ys\n}\n"
  , only "syntax/misplaced-jump" 2 38 "fn f(xs) {\n  let ys = for (let x in xs) { yield break }\n  ys\n}\n"
  , only "syntax/misplaced-jump" 4 9 "fn f(xs) {\n  var d = 0\n  while (d < 3) {\n    d = break\n  }\n  d\n}\n"
  , only "syntax/misplaced-jump" 2 31 "fn f(xs) {\n  for (let x in xs) { print(g(continue) + 1) }\n}\n"
  , only "syntax/misplaced-jump" 2 45 "fn f(xs) {\n  for (let x in xs) { print(x + (if (x > 1) break else 1)) }\n}\n"
  , only "syntax/misplaced-jump" 2 32 "fn f(xs) {\n  for (let x in xs) { let n = [continue, 1]; print(n) }\n}\n"
  , only "syntax/unreachable" 3 3 "fn f(x) {\n  return x\n  g(x)\n}\n"
  , only "syntax/unreachable" 3 3 "fn f(x) {\n  if (x) { return 1 } else { return 2 }\n  g(x)\n}\n"
  , only "syntax/unreachable" 3 3 "fn f(x) {\n  while (True) { g(x) }\n  g(x)\n}\n"
  , only "syntax/misplaced-loop" 2 30 "fn f(xs) {\n  for (let x in xs) { g(x) } + 1\n}\n"
  , only "syntax/misplaced-loop" 2 42 "fn f(xs) {\n  let ys = for (let x in xs) { yield x } ++ xs\n  ys\n}\n"
  , only "syntax/misplaced-loop" 1 44 "fn f(xs) = g(for (let x in xs) { yield x } + 1)\n"
  , only "syntax/misplaced-loop" 2 25 "fn f(xs) {\n  let Just(v) = if (xs) for (let x in xs) { g(x) } else xs else { return 1 }\n  v\n}\n"
  -- `yield` where no loop gives a list
  , only "syntax/yield-outside-loop" 2 23 "fn f(xs) {\n  for (let x in xs) { yield x }\n}\n"
  , only "syntax/yield-outside-loop" 2 23 "fn f(xs) {\n  for (let x in xs) { yield -x }\n}\n"
  , only "syntax/yield-outside-loop" 2 23 "fn f(xs) {\n  for (let x in xs) { yield [x] }\n}\n"
  , only "syntax/yield-outside-loop" 2 23 "fn f(xs) {\n  for (let x in xs) { yield \"a\" }\n}\n"
  , only "syntax/yield-outside-loop" 2 3 "fn f(xs) {\n  yield xs\n}\n"
  , only "syntax/yield-outside-loop" 3 3 "fn f(xs) {\n  let ys = for (let x in xs) { yield x }\n  yield ys\n}\n"
  , only "syntax/yield-outside-loop" 2 29 "fn f(xs) = match (xs) {\n  [] -> for (let x in xs) { yield x }\n  _ -> pure(Unit)\n}\n"
  , only "syntax/yield-outside-loop" 1 24 "fn f(xs) = xs.map(x => yield x)\n"
  , only "syntax/yield-outside-loop" 1 52 "fn f(xs) = g(for (let x in xs) { yield x }) { y => yield y }\n"
  -- `yield` in a function or a block inside the loop
  , only "syntax/yield-in-function" 2 49 "fn f(xs) {\n  let ys = for (let x in xs) { forM_(xs) { y => yield y } }\n  ys\n}\n"
  , only "syntax/yield-in-function" 2 42 "fn f(xs) {\n  let ys = for (let x in xs) { when(x) { yield x } }\n  ys\n}\n"
  , only "syntax/yield-in-function" 2 48 "fn f(xs) {\n  let ys = (for (let x in xs) { forM_(xs, y => yield y) })?\n  ys\n}\n"
  , only "syntax/yield-in-function" 2 50 "fn f(xs) {\n  let ys = for (let x in xs) { xs.forEach(y => { yield y }) }\n  ys\n}\n"
  , only "syntax/yield-in-function" 3 15 "fn f(xs) {\n  let ys = for (let x in xs) {\n    fn g(y) { yield y }\n    yield g\n  }\n  ys\n}\n"
  , only "syntax/yield-in-function" 3 18 "fn f(xs) {\n  let ys = for (let x in xs) {\n    let z = do { yield x; 1 }\n    yield z\n  }\n  ys\n}\n"
  , only "syntax/yield-unit" 2 32 "fn f(xs) {\n  let ys = for (let x in xs) { yield() }\n  ys\n}\n"
  , only "syntax/yield-unit" 2 32 "fn f(xs) {\n  let ys = for (let x in xs) { yield () }\n  ys\n}\n"
  -- `yield` on a line of its own and `yield.field` are the name: expression statements
  , only "syntax/action-in-let" 2 12 "fn f(xs) {\n  let ys = for (let x in xs) {\n    yield\n    x\n  }\n  ys\n}\n"
  , only "syntax/action-in-let" 2 12 "fn f(xs) {\n  let ys = for (let x in xs) { yield.field }\n  ys\n}\n"
  , only "syntax/missing-let" 2 32 "fn f(xs) {\n  let ys = for (let x in xs) { yield = 3 }\n  ys\n}\n"
  -- an operator behind the word makes it a name, and the file has none of that name
  , only "syntax/yield-operator" 2 38 "fn f(xs) {\n  let ys = for (let x in xs) { yield - 1 }\n  ys\n}\n"
  , only "syntax/yield-operator" 3 9 "fn f(x: Int): [Int] = for (let i in [x]) {\n  yield -i\n  yield - i\n}\n"
  , only "syntax/yield-operator" 2 51 "fn f(xs) {\n  let ys = for (let x in xs) { if (x > 0) { yield + x } }\n  ys\n}\n"
  , only "syntax/yield-operator" 2 61 "fn f(xs) {\n  let ys = (for (let x in xs) { print(x); while (c) { yield + x } })?\n  pure(ys)\n}\n"
  -- `=` and `<-` of a loop whose list is used
  , only "syntax/action-in-let" 2 12 "fn f(xs) {\n  let ys = for (let x in xs) { print(x); yield x }\n  ys\n}\n"
  , only "syntax/action-in-let" 2 12 "fn f(xs) {\n  let ys = for (let x in xs) { let y = g(x)?; yield y }\n  ys\n}\n"
  , only "syntax/action-in-let" 2 12 "fn f(xs) {\n  let ys = for (let x in xs) { if (x) yield 1 else 2 }\n  ys\n}\n"
  , only "syntax/action-in-let" 2 12 "fn f(xs) {\n  let ys = for (let x in xs) { while (x) { g(x) }; yield x }\n  ys\n}\n"
  , only "syntax/action-in-let" 2 12 "fn f(xs) {\n  let ys = for (let x in xs) { if (x) { var n = 0; n = n + 1; g(n) }; yield x }\n  ys\n}\n"
  , only "syntax/action-in-let" 2 12 "fn f(xs) {\n  let ys = for (let x in xs) { for (let y in x) { match (y) { 1 -> { break }; _ -> { g(y) } } }; yield x }\n  ys\n}\n"
  , only "syntax/action-in-let" 2 12 "fn f(xs) {\n  var ys = for (let x in xs) { print(x); yield x }\n  ys\n}\n"
  , only "syntax/action-in-let" 2 18 "fn f(xs) {\n  let Just(ys) = for (let x in xs) { print(x); yield x } else { return 1 }\n  ys\n}\n"
  , only "syntax/pure-loop-bind" 2 13 "fn f(xs) {\n  let ys = (for (let x in xs) { yield x })?\n  pure(ys)\n}\n"
  , only "syntax/pure-loop-bind" 2 13 "fn f(xs) {\n  let ys = (while (c) { if (c) { yield 1 } else { break } })?\n  pure(ys)\n}\n"
    -- a loop, an `if` and a `match` in the body are what the statements in them are
  , only "syntax/pure-loop-bind" 2 13 "fn f(xs) {\n  let ys = (for (let x in xs) {\n    for (let y in x) { if (y) { break } }\n    if (x) { var n = x; n = n + 1 }\n    yield x\n  })?\n  pure(ys)\n}\n"
  -- `try` with `catch` clauses and `finally`
  , only "syntax/catch-type" 2 20 "let f = do {\n  try { g } catch (e) { h }\n}\n"
  , only "syntax/catch-type" 2 20 "let f = do {\n  try { g } catch (_) { h }\n}\n"
  , only "syntax/clause-on-new-line" 3 3 "let f = do {\n  try { g }\n  catch (e: T) { h }\n}\n"
  , only "syntax/clause-on-new-line" 3 3 "let f = do {\n  try { g } catch (e: T) { h }\n  catch (e: U) { h }\n}\n"
  , only "syntax/clause-on-new-line" 3 3 "let f = do {\n  try { g } catch (e: T) { h }\n  finally { h }\n}\n"
  , only "syntax/clause-on-new-line" 3 3 "let f = do {\n  try { g } finally { h }\n  catch (Con(x)) { h }\n}\n"
  , only "syntax/clause-on-new-line" 2 3 "let f = (try { g }\n  catch (e: T) { h() })\n"
  , only "syntax/clause-on-new-line" 2 3 "let f = [try { g } catch (e: T) { h }\n  finally { h() }]\n"
  , among "syntax/clause-on-new-line" 3 3 "let f = do {\n  let x = (try { g } finally { h }\n  catch (e: T) { h })?\n  x\n}\n"
  , only "syntax/juxtaposition" 2 15 "let f = do {\n  `try` { g } catch (e: T) { h() }\n}\n"
  , only "syntax/juxtaposition" 2 15 "let f = do {\n  E.try { g } catch (e: T) { h() }\n}\n"
  , only "syntax/juxtaposition" 2 15 "let f = do {\n  r.try { g } catch (e: T) { h() }\n}\n"
  , only "syntax/juxtaposition" 2 16 "let f = do {\n  try(x) { g } catch (e: T) { h() }\n}\n"
  , only "syntax/juxtaposition" 2 16 "let f = do {\n  try<T> { g } catch (e: T) { h() }\n}\n"
  , only "syntax/outer-variable" 3 9 "let f = do {\n  var x = 0\n  try { x = 1 } catch (e: T) { h }\n  x\n}\n"
  , only "syntax/outer-variable" 3 18 "let f = do {\n  var x = 0\n  try { if (c) { x = x + 1 } } finally { h }\n  x\n}\n"
  , only "syntax/outer-variable" 3 23 "let f = do {\n  var x = 0\n  try { g } finally { x = 1 }\n  pure(x)\n}\n"
  , only "syntax/yield-in-try" 3 11 "fn f(xs) {\n  let ys = (for (let x in xs) {\n    try { yield x } catch (e: T) { h }\n  })?\n  ys\n}\n"
  , only "syntax/yield-in-try" 3 20 "fn f(xs) {\n  let ys = (for (let x in xs) {\n    try { if (x) { yield x } } finally { h }\n  })?\n  ys\n}\n"
  , only "syntax/finally-leaves" 3 25 "fn f(xs) {\n  let ys = (for (let x in xs) {\n    try { g } finally { yield x }\n  })?\n  ys\n}\n"
  , only "syntax/finally-leaves" 2 23 "let f = do {\n  try { g } finally { return 1 }\n}\n"
  , only "syntax/finally-leaves" 3 25 "fn f(xs) {\n  for (let x in xs) {\n    try { g } finally { break }\n  }\n}\n"
  , only "syntax/finally-leaves" 3 34 "fn f(xs) {\n  for (let x in xs) {\n    try { g } finally { if (x) { continue } }\n  }\n}\n"
  , only "syntax/finally-variable" 3 52 "let f = do {\n  var x = 0\n  try { g } catch (e: T) { x = 1 } finally { print(x) }\n  pure(x)\n}\n"
  , only "syntax/try-clause-order" 2 27 "let f = do {\n  try { g } finally { h } catch (e: T) { h }\n}\n"
  , only "syntax/try-clause-order" 2 27 "let f = do {\n  try { g } finally { h } finally { h }\n}\n"
  , only "syntax/try-block-parameters" 2 9 "let f = do {\n  try { x => g(x) } catch (e: T) { h }\n}\n"
  , only "syntax/action-in-let" 2 11 "let f = do {\n  let x = try { g } catch (e: T) { h }\n  x\n}\n"
  , only "syntax/action-in-let" 3 7 "let f = do {\n  var x = 0\n  x = try { g } catch (e: T) { h }\n  pure(x)\n}\n"
  , only "syntax/variable-bind" 2 11 "let f = do {\n  var x = try { g } catch (e: T) { h }\n  pure(x)\n}\n"
  , only "syntax/block-must-end-with-expression" 2 9 "let f = do {\n  try { } catch (e: T) { h }\n}\n"
  , only "syntax/block-must-end-with-expression" 2 37 "let f = do {\n  let x = (try { g } catch (e: T) { })?\n  x\n}\n"
  , only "syntax/block-must-end-with-expression" 2 47 "let f = do {\n  let x = (try { g } catch (e: T) { let y = 1 })?\n  x\n}\n"
  , only "syntax/block-must-end-with-expression" 2 28 "let f = do {\n  let x = (try { let y = 1 } catch (e: T) { h })?\n  x\n}\n"
  , only "syntax/misplaced-return" 1 17 "let f = k(try { return 1 } catch (e: T) { h })\n"
  , only "syntax/break-outside-loop" 3 13 "fn f(xs) {\n  for (let x in xs) {\n    k(try { break } catch (e: T) { h })\n  }\n}\n"
  , only "syntax/unreachable" 3 3 "let f = do {\n  try { return 1 } catch (e: T) { return 2 }\n  h\n}\n"
  , only "syntax/try-operand" 2 35 "let f = do {\n  k([try { g } catch (e: T) { h } + 1])\n  x\n}\n"
  , only "syntax/try-operand" 2 31 "let f = do {\n  try { g } catch (e: T) { h }.field\n}\n"
  , only "syntax/try-operand" 2 26 "let f = do {\n  try { g } finally { h }(1)\n}\n"
  , only "syntax/bind-mark-operand" 2 33 "let f = do {\n  k(try { g } catch (e: T) { h }?)\n}\n"
  , only "syntax/unexpected-token" 2 24 "let f = do {\n  try { g } catch (e: T, x) { h }\n}\n"
  , only "syntax/expected-pattern" 2 20 "let f = do {\n  try { g } catch () { h }\n}\n"
  , only "syntax/unexpected-token" 2 26 "let f = do {\n  try { g } catch (e: T) h()\n}\n"
  -- a loop inside an expression is closed
  , only "syntax/misplaced-return" 1 43 "fn f(xs) = g(for (let x in xs) { if (x) { return 1 }; yield x })\n"
  , only "syntax/misplaced-return" 2 39 "fn f(xs) {\n  return for (let x in xs) { if (x) { return [] }; yield x }\n}\n"
  , only "syntax/outer-variable" 3 25 "fn f(xs) {\n  var n = 0\n  g(for (let x in xs) { n = n + 1; yield x }, n)\n}\n"
  , only "syntax/outer-variable" 3 27 "fn f(xs) {\n  var n = 0\n  n = for (let x in xs) { n = 1; yield x }\n  n\n}\n"
  , only "syntax/used-before-definition" 2 26 "fn f(xs) {\n  let ys = for (let x in ys) { yield x }\n  ys\n}\n"
  , only "syntax/block-must-end-with-expression" 3 1 "fn f(xs) {\n  let ys = for (let x in xs) { yield x }\n}\n"
  , only "syntax/misplaced-assignment" 3 12 "fn f(x) {\n  var a = 1\n  g(if (x) a = 2 else a)\n}\n"
  , only "syntax/outer-variable" 3 12 "fn f(x) {\n  var a = 1\n  g(y => { a = 2; a })\n  a\n}\n"
  , only "syntax/outer-variable" 3 19 "fn f(x) {\n  var a = 1\n  forM_(x) { y => a = 2; y }\n  a\n}\n"
  , only "syntax/missing-let" 2 3 "fn f(x) {\n  y = 2\n  y\n}\n"
  , only "syntax/missing-let" 2 8 "fn f(x) {\n  for (y <- x) { g(y) }\n}\n"
  , only "syntax/missing-let" 2 8 "fn f(x) {\n  for (y in x) { g(y) }\n}\n"
  , only "syntax/variable-shadowed" 3 7 "fn f(x) {\n  var a = 1\n  let a = 2\n  a\n}\n"
  , only "syntax/variable-shadowed" 3 5 "fn f(x) {\n  var a = 1\n  g(a => a)\n  a\n}\n"
  , only "syntax/variable-pattern" 2 7 "fn f(x) {\n  var (a, b) = x\n  a\n}\n"
  , only "syntax/used-before-definition" 2 11 "fn f(x) {\n  let y = a + 1\n  var a = 2\n  y + a\n}\n"
  , only "syntax/used-before-definition" 2 11 "fn f(x) {\n  let y = a + 1\n  let Just(a) = x else { return 1 }\n  y + a\n}\n"
  , only "syntax/used-before-definition" 2 11 "fn f(x) {\n  let y = x + 1\n  let x = 10\n  y + x\n}\n"
  , only "syntax/used-before-definition" 2 11 "fn f(x) {\n  let y = a + 1\n  let (a, b) = x\n  y + a\n}\n"
  , only "syntax/used-before-definition" 3 21 "fn f(w) {\n  let a = s(w)\n  fn s(x) = x + 1 * b\n  let b = 2\n  a\n}\n"
  , only "syntax/guard-is-pattern" 1 27 "let v = match (x) { Red | Green -> 1; _ -> 2 }\n"
  , only "syntax/guard-is-pattern" 1 27 "let v = match (x) { Red | M.Green | Blue -> 1; _ -> 2 }\n"
  , only "syntax/guard-is-pattern" 1 28 "let v = match (x) { A(n) | B(n) -> n; _ -> 2 }\n"
  , only "syntax/guard-is-pattern" 1 25 "let v = match (x) { 0 | 1 | 2 -> 1; _ -> 2 }\n"
  , only "syntax/pattern-as-name" 2 6 "import M { pattern X }\nfn f(pattern) = X\n"
  , only "syntax/declaration-in-block" 2 3 "fn f(x) {\n  pattern P = 1\n  x\n}\n"
  , only "syntax/single-quotes" 1 11 "let a = f('hello big world')\n"
  , only "syntax/used-before-definition" 2 28 "fn f(x) {\n  let y = match (x) { A -> y; B -> return 1 }\n  y\n}\n"
  , only "syntax/irrefutable-let-else" 2 7 "fn f(x) {\n  let y = x else { return 1 }\n  y\n}\n"
  , only "syntax/else-must-leave" 2 26 "fn f(x) {\n  let Just(y) = x else { g(x) }\n  y\n}\n"
  , only "syntax/unit" 1 11 "let x: IO<()> = y\n"
  , only "syntax/unit" 1 11 "let x = f(())\n"
  , only "syntax/unit" 1 21 "let x = match (y) { () -> 1 }\n"
  , only "syntax/unit" 1 10 "let f = (()) => 1\n"
  , only "syntax/unit" 1 9 "let x: (()) -> A = y\n"
  , only "syntax/unit-name" 1 6 "data Unit { A }\n"
  , only "syntax/unit-name" 1 6 "type Unit = Int\n"
  , only "syntax/unit-name" 1 10 "data X { Unit(Int), B }\n"
  , only "syntax/unit-name" 1 12 "import M { Unit }\n"
  , only "syntax/unit-name" 1 14 "import M { T(Unit) }\n"
  , only "syntax/unit-argument" 1 9 "let x = Unit(1)\n"
  , only "syntax/unit-argument" 1 21 "let x = match (y) { Unit(b) -> b }\n"
  , only "syntax/unit-argument" 1 8 "let x: Unit<Int> = y\n"
  , only "syntax/no-parameters" 1 5 "fn f() = 1\n"
  , only "syntax/no-parameters" 1 8 "fn main(): IO<Unit> { g }\n"
  , only "syntax/no-parameters" 1 8 "fn main() = do { g }\n"
  , only "syntax/no-parameters" 1 20 "class C<a> { fn one(): a }\n"
  , only "syntax/no-parameters" 1 11 "let f = g(() => 1)\n"
  , only "syntax/no-parameters" 2 7 "fn f(x) {\n  fn g() { x }\n  g\n}\n"
  , only "syntax/empty-arguments" 1 10 "let v = f()\n"
  , only "syntax/empty-arguments" 1 13 "let v = f(x)()\n"
  , only "syntax/empty-arguments" 1 19 "let v = \"a ${b + f()}\"\n"
  , only "syntax/empty-arguments" 1 33 "fn f(x: a): IO<Unit> = g(x, pure())\n"
  , only "syntax/bind-arrow" 2 9 "fn f(x) {\n  let y <- g(x)\n  y\n}\n"
  , only "syntax/bind-arrow" 2 15 "fn f(x) {\n  let Just(y) <- if (x) { return h } else { g }\n  y\n}\n"
  , only "syntax/block-value" 1 9 "let v = { a; b }\n"
  , only "syntax/block-value" 1 13 "fn f(x) = g({ x })\n"
  , only "syntax/block-value" 2 11 "fn f(x) {\n  return ({ x })\n}\n"
  , among "syntax/bind-else" 2 20 "fn f(x) {\n  let Just(y) <- x else { return 1 }\n  y\n}\n"
  , only "syntax/action-in-let" 2 36 "fn f(x) {\n  let y = match (x) { A -> { g(x); 1 }; B -> return 2 }\n  y\n}\n"
  , only "syntax/if-without-else" 2 5 "fn f(x) {\n  g(if (x) 1)\n}\n"
  , only "syntax/if-without-else" 2 11 "fn f(x) {\n  let y = if (x) { return 1 }\n  y\n}\n"
  , only "syntax/for-generator" 2 8 "fn f(x) {\n  for (let y = x, let z in y) { g(z) }\n}\n"
  , only "syntax/condition-needs-parens" 2 9 "fn f(x) {\n  while x { g(x) }\n}\n"
  , only "syntax/block-must-end-with-expression" 3 3 "fn f(x) {\n  var a = 1\n  a = 2\n}\n"
  , only "syntax/block-must-end-with-expression" 3 1 "fn f(x) {\n  var a = 1\n}\n"
  , only "syntax/pipe-mix" 1 16 "let y = x |> f >>= g\n"
  , only "syntax/overlapping-update" 1 24 "let y = { ...p, a = 1, a.b = 2 }\n"
  , only "syntax/overlapping-update" 1 26 "let y = { ...p, a.b = 1, a.b = 2 }\n"
  , only "syntax/unexpected-token" 1 21 "let y = { ...p, a.b }\n"
  , only "syntax/alternative-variables" 1 27 "let y = match (x) { A(b), B(c) -> b }\n"
  , only "syntax/foreign-body" 1 41 "@foreign(\"sin\") fn s(x: Double): Double = x\n"
  , only "syntax/misplaced-attribute" 1 14 "let g = do { @foreign(\"sin\") let s = 1; s }\n"
  , only "syntax/operator-name" 1 12 "import A { `+` }\n"
  , only "syntax/expected-pattern" 1 21 "let y = match (x) { \"a${b}\" -> 1 }\n"
  , only "syntax/expected-pattern" 1 21 "let y = match (x) { \"a#{b}\" -> 1 }\n"
  , only "syntax/parallel-comprehension" 1 26 "let x = [a | let a in xs | let b in ys]\n"
  , among "syntax/spread-first" 1 10 "let x = [...xs, ...ys]\n"
  , only "syntax/spread-first" 1 10 "let x = [...xs]\n"
  , only "syntax/quotation" 1 22 "let x = [| f(x) |] + [d| let y = 1 |]\n"
  , among "syntax/splice-form" 1 9 "let x = $y\n"
  , only "syntax/bare-splice" 1 1 "makeLenses(''T)\n"
  , only "syntax/name-quote" 1 9 "let x = ' f\n"
  , only "syntax/haskell-syntax" 1 9 "let f = \\x -> x\n"
  , only "syntax/haskell-syntax" 1 11 "fn f(x) = case x of { 1 -> 2 }\n"
  , only "syntax/haskell-syntax" 1 9 "let v = do g(1)\n"
  , only "syntax/do-block" 1 11 "fn f(x) = do { pure(x) }\n"
  , only "syntax/do-block" 1 14 "let f = x => do { pure(x) }\n"
  , only "syntax/do-block" 1 18 "fn f(c) { if (c) do { g } else { h } }\n"
  , only "syntax/do-block" 1 36 "fn f(c) { if (c) { return g } else do { h } }\n"
  , only "syntax/do-block" 1 34 "fn f(m) = match (m) { Just(_) -> do { g }; _ -> h }\n"
  , only "syntax/bind-mark-operand" 1 37 "let f = do { let x = do { return g }?; pure(x) }\n"
  , only "syntax/bind-mark-pure" 1 37 "let f: Int -> Int = x => { let y = g?; y }\n"
  , only "syntax/bind-mark-pure" 1 55 "fn f(c: Bool): Int { let v = (if (c) { g } else { h })?; v }\n"
  , only "syntax/operator-binding" 1 19 "let f = do { let (<+>) = g?; pure(1) }\n"
  , only "syntax/let-constraint" 1 23 "let f = do { let x: a where Num<a> = g?; pure(x) }\n"
  , only "syntax/let-constraint" 1 20 "let (a, b): (c, c) where Num<c> = (1, 2)\n"
  , only "syntax/foreign-body" 2 28 "@foreign(\"math.h sin\")\nlet csin: Double -> Double = g\n"
  , only "syntax/expected-type" 2 9 "@foreign(\"math.h sin\")\nlet csin\n"
  , only "syntax/lazy-pattern" 1 6 "fn f(~x) = x\n"
  , only "syntax/type-pattern" 1 6 "fn f(@a) = x\n"
  , only "syntax/view-pattern" 1 9 "fn f((g -> x)) = x\n"
  , only "syntax/n-plus-k-pattern" 1 8 "fn f(n + 1) = n\n"
  , only "syntax/operator-constructor-prefix" 1 7 "fn f((:+)(a, b)) = a\n"
  , only "syntax/operator-in-pattern" 1 8 "fn f(a ++ b) = a\n"
  , only "syntax/infix-definition" 1 8 "fn f(a `C` b) = a\n"
  , only "syntax/infix-definition" 1 6 "fn a <+> b = a + b\n"
  , only "syntax/operator-binding" 1 7 "fn f((<+>)) = 1\n"
  , only "syntax/arrow-chain" 1 10 "let x: A -> B -> C = 1\n"
  , only "syntax/unit-function-type" 1 8 "let x: () -> A = 1\n"
  , only "syntax/forall" 1 15 "let x: forall a. a = 1\n"
  , only "syntax/promotion-tick" 1 8 "let x: 'True = 1\n"
  , only "syntax/spread-not-last" 1 15 "let x: '[...as, a] = 1\n"
  , only "lex/reserved-identifier" 1 5 "let curly'x = 1\n"
  , only "lex/reserved-identifier" 1 9 "let x = Curly.f(1)\n"
  , only "lex/reserved-identifier" 1 6 "data Curly'T { A }\n"
  , only "lex/reserved-identifier" 1 9 "let x = Curly'A\n"
  , only "syntax/angle-in-expression" 1 10 "let x = f<Int(y)\n"
  , only "syntax/angle-in-expression" 1 10 "let x = a<b\nlet y = 1\n"
  , only "syntax/block-lambda" 2 3 "let x = do {\n  x => a\n  b\n}\n"
  , only "syntax/equals-in-alt" 1 27 "let z = match (e) { p | c = 1 }\n"
  , only "syntax/equals-in-alt" 1 44 "let z = match (e) { p | c -> 1 | f(x) == 1 = 2 }\n"
  , among "syntax/missing-let" 1 33 "let z = match (e) { p | Just(x) = m -> x }\n"
  , only "syntax/export-import-conflict" 2 1 "export import A\nimport A { x }\n"
  , only "syntax/export-module" 1 10 "export { module A }\n"
  , only "syntax/promoted-list" 1 8 "let x: [A, B] = 1\n"
  , only "syntax/self-reference" 1 35 "let x = [a | let a in xs, let b = b + 1]\n"
  , only "syntax/self-reference" 1 27 "let z = if (let Just(x) = x) a else b\n"
  , only "syntax/split-type-args" 1 14 "let x: Map<k><v> = 1\n"
  , only "syntax/thin-arrow-lambda" 1 12 "let x = (a -> b, 1)\n"
  , only "syntax/type-application" 1 9 "let x = @inline y\n"
  , only "syntax/expected-expression" 1 13 "let x = a.b.\n"
  , only "syntax/record-colon" 1 10 "fn f(P { x: p }) = p\n"
  , only "syntax/record-wildcard" 1 10 "fn f(P { .. }) = 1\n"
  , only "syntax/spread-not-last" 1 12 "fn f([...xs, x]) = x\n"
  , among "lex/unmatched-bracket" 1 29 "let x = do { let y = 1; y } }\n"
  , only "syntax/result-arrow" 1 14 "fn f(x: Int) -> Int = x\n"
  , only "syntax/ternary" 1 16 "let x = c == 1 ? 2 : 3\n"
  , only "syntax/ternary" 1 11 "let x = m ? 0\n"
  , only "syntax/ternary" 1 11 "let x = c ?a :b\n"
  , only "syntax/compound-assignment" 3 5 "fn f(n) {\n  var x = n\n  x += 1\n  x\n}\n"
  , only "syntax/compound-assignment" 3 5 "fn f(n) {\n  var x = n\n  x -= 1; x\n}\n"
  , only "syntax/compound-assignment" 1 11 "let y = x *= 2\n"
  , only "syntax/compound-assignment" 1 11 "let y = a &&= b\n"
  , only "syntax/compound-assignment" 1 11 "let y = a ||= b\n"
  , only "syntax/compound-assignment" 1 11 "let y = a ??= b\n"
  , only "syntax/compound-assignment" 1 11 "let y = a ++= b\n"
  , only "syntax/reserved-operator" 1 5 "fn (+=)(a, b) = a + b\n"
  , only "syntax/reserved-operator" 1 5 "fn (?)(a, b) = a\n"
  , only "syntax/reserved-operator" 1 10 "infixl 6 -=\n"
  , only "syntax/reserved-operator" 1 15 "infixr 1 <+>, ?\n"
  , only "syntax/reserved-operator" 1 18 "class C<a> { fn (*=)(x: a, y: a): a }\n"
  , only "syntax/reserved-operator" 1 6 "let (-=) = 3\n"
  , only "syntax/reserved-operator" 1 6 "let (?) = (a, b) => a\n"
  , only "syntax/expected-expression" 3 6 "fn f(n: Int): Int {\n  var i = n\n  i++\n  i\n}\n"
  , only "syntax/expected-expression" 3 8 "fn f(xs) {\n  forM_(xs) { i =>\n    i++\n    print(i)\n  }\n}\n"
  , only "syntax/expected-expression" 3 6 "fn f(n: Int): Int {\n  var i = n\n  i++;\n  i\n}\n"
  , only "syntax/block-must-end-with-expression" 1 31 "fn f(c: Bool): Int = if (c) { } else 1\n"
  , only "syntax/block-must-end-with-expression" 2 20 "fn f(c) {\n  let v = if (c) { } else 1\n  v\n}\n"
  , only "syntax/block-must-end-with-expression" 2 12 "fn f(c: Bool): IO<Unit> {\n  if (c) { } else { g(c) }\n}\n"
  , only "syntax/block-must-end-with-expression" 1 49 "fn f(c: Bool): IO<Unit> = match (c) { True -> { }; False -> g(c) }\n"
  , only "syntax/block-must-end-with-expression" 1 24 "let f: IO<Unit> = do { }\n"
  , only "syntax/block-must-end-with-expression" 1 16 "let f = x => { }\n"
  , only "syntax/block-must-end-with-expression" 1 22 "let v = when(True) { }\n"
  , only "syntax/block-must-end-with-expression" 2 23 "fn f(xs) {\n  for (let x in xs) { }\n  xs\n}\n"
  , only "syntax/block-must-end-with-expression" 3 19 "fn f(n) {\n  var i = n\n  while (i > 0) { }\n  i\n}\n"
  , only "syntax/else-must-leave" 2 24 "fn f(m) {\n  let Just(x) = m else { }\n  x\n}\n"
  , only "syntax/misplaced-return" 1 32 "fn f(x) = 1 + match (x) { A -> return 1; B -> 2 }\n"
  , only "syntax/misplaced-return" 1 37 "let f = x => 1 + match (x) { A -> { return 1 }; B -> 2 }\n"
  , only "syntax/misplaced-return" 1 28 "let v = match (x) { A -> { return 1 }; B -> 2 }\n"
  , only "syntax/if-without-else" 1 11 "fn f(c) = if (c) g(c)\n"
  , only "syntax/break-outside-loop" 1 31 "fn f(xs) = match (xs) { [] -> break; _ -> 3 }\n"
  , only "syntax/type-variable-case" 1 6 "fn f<T>(x: T): T = x\n"
  , among "syntax/where-block" 2 3 "fn f(x) = g(x)\n  where g(y) = y\n"
  , only "syntax/juxtaposition" 1 11 "let v = xs[0]\n"
  , only "syntax/unexpected-token" 1 27 "let v = match (x) { A -> 1, B -> 2 }\n"
  , only "lex/slash-operator" 1 29 "import Data.Array { Array, (//) }\n\nlet g = 1\n"
  , only "lex/slash-operator" 1 16 "let g = foldl((//), a, xs)\n"
  , only "lex/string-gap" 2 7 "let s = \"\"\"\n  one \\\n  two\n  \"\"\"\nlet t = 2\n"
  , among "lex/unterminated-string" 1 9 "let s = \"one \\\n  two\"\n"
  , only "syntax/variable-bind" 2 9 "let f: IO<Int> = do {\n  var x <- pure(1)\n  x = x + 1\n  pure(x)\n}\n"
  , only "syntax/for-generator" 3 17 "fn f(n: Int): Int {\n  var t = 0\n  for (let i = 0; i < n; i++) {\n    t = t + i\n  }\n  t\n}\n"
  , only "syntax/missing-let" 3 7 "fn f(xs: [Int]): Int {\n  var t = 0\n  for x in xs {\n    t = t + x\n  }\n  t\n}\n"
  , only "syntax/missing-let" 2 7 "fn f(x: Int): Int {\n  for let i in [1 .. x] {\n    return i\n  }\n  0\n}\n"
  , only "syntax/hash-comment" 1 1 "# a header\nfn f(x: Int): Int = x\n"
  , only "syntax/hash-comment" 3 3 "fn f(x: Int): Int {\n  let y = x\n  # add one\n  y + 1\n}\n"
  , only "syntax/hash-comment" 2 14 "fn f(x: Int): Int {\n  let y = x  # add one\n  y + 1\n}\n"
  , only "syntax/haskell-syntax" 1 1 "{- a header -}\nfn f(x: Int): Int = x\n"
  , only "syntax/haskell-syntax" 1 23 "fn f(x: Int): Int = x {- end -}\n"
  , among "syntax/haskell-syntax" 3 3 "fn f(x: Int): Int {\n  let y = x\n  {- add\n     one -}\n  y + 1\n}\n"
  , only "syntax/bind-mark-branch" 2 17 "fn f(c) {\n  print(if (c) g? else 0)\n}\n"
  , only "syntax/bind-mark-branch" 2 24 "fn f(c) {\n  print(if (c) 0 else g?)\n}\n"
  , only "syntax/bind-mark-branch" 2 30 "fn f(c) {\n  print(match (c) { True -> g?; False -> 0 })\n}\n"
  , only "syntax/bind-mark-branch" 2 21 "fn f(c) {\n  let v = h(if (c) g? else 0)?\n  print(v)\n}\n"
  , only "syntax/bind-mark-short-circuit" 2 13 "fn f(a) {\n  if (a && g?) { h }\n}\n"
  , only "syntax/bind-mark-short-circuit" 2 18 "fn f(a) {\n  let v = a || (g?)\n  print(v)\n}\n"
  , only "syntax/bind-mark-short-circuit" 2 20 "fn f(a) {\n  print(a && b || g? && c)\n}\n"
  , only "syntax/bind-mark-short-circuit" 2 17 "fn f(a) {\n  print(a P.&& g?)\n}\n"
  , only "syntax/bind-mark-condition" 2 11 "fn f(a) {\n  if (a, g?) { h }\n}\n"
  , only "syntax/bind-mark-condition" 2 42 "fn f(a) {\n  if (let Just(x) = a, let Just(y) = g(x)?) { h(y) }\n}\n"
  , only "syntax/bind-mark-condition" 2 14 "fn f(a) {\n  while (a, g?) { h }\n}\n"
  , only "syntax/bind-mark-condition" 3 13 "fn f(x) {\n  match (x) {\n    n | g(n)? -> h\n    _ -> pure(Unit)\n  }\n}\n"
  , only "syntax/bind-mark-condition" 2 17 "fn f(x) {\n  print(if (x, g?) 1 else 2)\n}\n"
  , only "syntax/bind-mark-comprehension" 2 14 "fn f(xs) {\n  print([g(x)? | let x in xs])\n}\n"
  , only "syntax/bind-mark-comprehension" 2 24 "fn f(xs) {\n  print([x | let x in g?])\n}\n"
  -- a `?` in a function whose declared result is no action
  , only "syntax/bind-mark-pure" 2 17 "fn f(x: Int): Int {\n  let a = val(x)? + 1\n  a\n}\n"
  , only "syntax/bind-mark-pure" 3 16 "fn f(x: Int): Int {\n  var n = 0\n  while (val(n)? < x) {\n    n = n + 1\n  }\n  n\n}\n"
  , only "syntax/bind-mark-pure" 2 13 "fn f(x: Int): Bool {\n  if (val(x)? > 0) {\n    return True\n  }\n  False\n}\n"
  , only "syntax/bind-mark-pure" 4 19 "fn f(xs: [Int]): Integer {\n  var n = 0\n  for (let i in xs) {\n    n = n + val(i)?\n  }\n  n\n}\n"
  -- a comma behind the last condition
  , only "syntax/trailing-comma" 2 11 "fn f(c) {\n  if (c, d,) { g }\n}\n"
  , only "syntax/trailing-comma" 2 11 "fn f(c) {\n  while (c,) { g }\n}\n"
  , only "syntax/trailing-comma" 2 26 "fn f(xs) {\n  for (let x in xs, x > 0,) { g(x) }\n}\n"
  , only "syntax/trailing-comma" 1 33 "let ys = [x | let x in xs, x > 1,]\n"
  , only "syntax/trailing-comma" 1 32 "fn f(x) = match (x) { n | n > 0, -> 1; _ -> 2 }\n"
  , only "syntax/trailing-comma" 1 21 "let v = if (a, b > 1,) 1 else 2\n"
  -- the lists of types that take no comma behind their last item
  , only "syntax/expected-type" 1 19 "let p: (Int, Bool,) = q\n"
  , only "syntax/unexpected-token" 2 1 "data T deriving Show,\nlet x = 1\n"
  -- `:=` where a definition or an assignment was meant
  , only "syntax/walrus" 1 7 "let x := 3\n"
  , only "syntax/walrus" 2 9 "let f = do {\n  let x := g()\n  x\n}\n"
  , only "syntax/walrus" 2 14 "let f = do {\n  let x: Int := 3\n  x\n}\n"
  , only "syntax/walrus" 2 9 "let f = do {\n  var n := 0\n  n\n}\n"
  , only "syntax/walrus" 3 5 "let f = do {\n  var n = 0\n  n := 1\n  n\n}\n"
  , only "syntax/walrus" 3 25 "fn f(xs) {\n  var n = 0\n  for (let x in xs) { n := n + x }\n  n\n}\n"
  -- `let _ <- e` ends a block only where the value of the block is not used
  , only "syntax/block-must-end-with-expression" 3 1 "let f: IO<Unit> = do {\n  let _ = g?\n}\n"
  , only "syntax/block-must-end-with-expression" 3 1 "let f: IO<Unit> = do {\n  let _ = g?\n}\n"
  , only "syntax/block-must-end-with-expression" 2 23 "fn f(c: Bool): IO<Unit> {\n  if (c) { let _ = g? }\n}\n"
  , only "syntax/block-must-end-with-expression" 2 32 "fn f(c) {\n  let v = (if (c) { let _ = g? } else { h })?\n  pure(v)\n}\n"
  , only "syntax/block-must-end-with-expression" 1 30 "let k = x => { let _ = g(x)? }\n"
  , only "syntax/block-must-end-with-expression" 2 34 "fn f(xs) {\n  forM_(xs) { x => let _ = g(x)? }\n}\n"
  , only "syntax/block-must-end-with-expression" 2 29 "let f = do {\n  let v = (try { let _ = g? } catch (e: T) { h })?\n  pure(v)\n}\n"
  , only "syntax/block-must-end-with-expression" 4 3 "fn f(xs) {\n  for (let x in xs) {\n    let y = g(x)?\n  }\n}\n"
  , only "syntax/block-must-end-with-expression" 2 23 "fn f(c) {\n  if (c) { let y = g? }\n  h\n}\n"
  -- the type of a part of a tuple, written inside the tuple
  , only "syntax/annotation-needs-parens" 1 12 "let (a: Int, b: Bool) = p\n"
  , only "syntax/annotation-needs-parens" 1 10 "let (a, b: Bool) = p\n"
  , only "syntax/annotation-needs-parens" 1 17 "let p = (1 : Int, \"a\")\n"
  , only "syntax/bind-mark-pure" 1 27 "fn f(x: Int): Int = val(x)? + 1\n"
  , only "syntax/bind-mark-pure" 1 26 "fn f(x: Int): Unit = g(x)?\n"
  , only "syntax/bind-mark-pure" 1 27 "fn f(x: Int): Double = h(g?, x)\n"
  , only "syntax/bind-mark-pure" 3 25 "fn f(xs: [Int]): Char {\n  var n = 'a'\n  for (let x in xs, g(x)?) { n = x }\n  n\n}\n"
  , only "syntax/bind-mark-pure" 3 21 "instance C<T> {\n  fn m(x: T): Ordering {\n    return compare(g?, x)\n  }\n}\n"
  , only "syntax/bind-mark-whole" 2 4 "let f = do {\n  g?\n}\n"
  , only "syntax/bind-mark-whole" 2 4 "let f = do {\n  g?\n  h\n}\n"
  , only "syntax/bind-mark-whole" 2 11 "let f = do {\n  return g?\n}\n"
  , only "syntax/bind-mark-whole" 1 15 "let f = do { g? }\n"
  , only "syntax/bind-mark-whole" 1 18 "let f = x => g(x)?\n"
  , only "syntax/bind-mark-whole" 2 21 "let f = do {\n  let v = if (c) { g? } else { 0 }\n  print(v)\n}\n"
  , only "syntax/bind-mark-whole" 2 11 "fn f(c) {\n  if (c) g? else h\n}\n"
  , only "syntax/bind-mark-outside-block" 1 10 "let v = g?\n"
  , only "syntax/bind-mark-outside-block" 1 12 "let v = h(g?) + 1\n"
  , only "syntax/bind-mark-outside-block" 2 14 "instance Default<T> {\n  let def = g?\n}\n"
  , only "syntax/bind-mark-outside-block" 2 15 "let f = do {\n  let q = [| g? |]\n  print(q)\n}\n"
  , only "syntax/bind-mark-outside-block" 2 12 "let f = do {\n  print($(g?))\n}\n"
  , only "syntax/bind-mark-operand" 2 22 "fn f(x) {\n  print(when(x) { y }?)\n}\n"
  , only "syntax/bind-mark-operand" 2 22 "fn f(x) {\n  print(Con { a = x }?)\n}\n"
  , only "syntax/bind-mark-operand" 2 38 "fn f(xs) {\n  print(for (let x in xs) { yield x }?)\n}\n"
  , only "syntax/bind-mark-whole" 2 19 "fn f(c) {\n  let v = if (c) g? else 0\n  print(v)\n}\n"
  , only "syntax/action-in-let" 2 23 "fn f(c) {\n  let v = if (c) { h(g?) } else { 0 }\n  print(v)\n}\n"
  , only "syntax/ternary" 2 12 "fn f(c) {\n  let x = c? 1 : 2\n  x\n}\n"
  , only "syntax/ternary" 2 12 "fn f(c) {\n  let x = g? h\n  x\n}\n"
  , only "syntax/ternary" 2 11 "let f = do {\n  print(f ?)\n}\n"
  , only "syntax/expected-declaration" 1 1 "struct P { x: Int }\n"
  , only "syntax/expected-declaration" 1 1 "impl T for Int { }\n"
  ]

-- What a message has to say about a slip that is common among people who
-- come from another language: (source, rule, a part of the message).
wording :: [(Text, Text, Text)]
wording =
  [ ("fn main(): IO<Unit> { g }\n", "syntax/no-parameters", "defined with `let`: `let main: IO<Unit> = do { … }`")
  , ("fn f(x) {\n  let y <- g()\n  y\n}\n", "syntax/bind-arrow", "`let y = g?`")
  , ("fn f(x) {\n  let y <- try { g } finally { h }\n  y\n}\n", "syntax/bind-arrow", "`let y = (try …)?`")
  , ("let v = getLine()\n", "syntax/empty-arguments", "`getLine?` is the result of the action")
  , ("let v = pure()\n", "syntax/empty-arguments", "`pure(Unit)`")
  , ("let f = do {\n  var x = 0\n  try { x = 1 } catch (e: T) { h }\n  x\n}\n", "syntax/outer-variable", "an exception would leave it with the value it had before the block")
  , ("let f = do {\n  var x = 0\n  try { g } finally { x = 1 }\n  pure(x)\n}\n", "syntax/outer-variable", "a `finally` block also runs when an exception passes through")
  , ("fn f(xs) {\n  let ys = (for (let x in xs) {\n    try { yield x } catch (e: T) { h }\n  })?\n  ys\n}\n", "syntax/yield-in-try", "an exception would take back what the block has added to the list")
  , ("let f = do {\n  try { g } finally { return 1 }\n}\n", "syntax/finally-leaves", "`return` cannot stand in a `finally` block")
  , ("fn f(xs) {\n  for (let x in xs) {\n    try { g } finally { break }\n  }\n}\n", "syntax/finally-leaves", "`break` cannot stand in a `finally` block")
  , ("fn f(xs) {\n  let ys = (for (let x in xs) {\n    try { g } finally { yield x }\n  })?\n  ys\n}\n", "syntax/finally-leaves", "`yield` cannot stand in a `finally` block")
  , ("let f = do {\n  try { g } catch (e) { h }\n}\n", "syntax/catch-type", "every exception is `catch (e: SomeException)`")
  , ("let f = do {\n  try { g }\n  catch (e: T) { h }\n}\n", "syntax/clause-on-new-line", "write `} catch (e: T) {`")
  , ("let f = do {\n  try { g } catch (e: T) { h }\n  finally { h }\n}\n", "syntax/clause-on-new-line", "a `finally` belongs to the `try` only on the line of its `}`: write `} finally {`")
  , ("let f = do {\n  try { g } finally { h } catch (e: T) { h }\n}\n", "syntax/try-clause-order", "the `catch` clauses come before `finally`")
  , ("let f = do {\n  try { g } finally { h } finally { h }\n}\n", "syntax/try-clause-order", "a `try` has one `finally` block")
  , ("let f = do {\n  let x = try { g } catch (e: T) { h }\n  x\n}\n", "syntax/action-in-let", "write `let x = (try …)?`")
  , ("let f = do {\n  var x = 0\n  x = try { g } catch (e: T) { h }\n  pure(x)\n}\n", "syntax/action-in-let", "assign `x = v`")
  , ("let f = do {\n  var x = try { g } catch (e: T) { h }\n  pure(x)\n}\n", "syntax/variable-bind", "take the result of the `try` with a `let` first")
  , ("let f = do {\n  try { } catch (e: T) { h }\n}\n", "syntax/block-must-end-with-expression", "the block of a `try` cannot be empty")
  , ("let f = do {\n  try { g } catch (e: T) { h }.field\n}\n", "syntax/try-operand", "put the `try` in parentheses")
  , ("let f = do {\n  k(try { g } catch (e: T) { h }?)\n}\n", "syntax/bind-mark-operand", "a `?` cannot follow the block of a `try`")
  , ("let s = \"a #{} b\"\n", "syntax/empty-interpolation", "`#{}` needs an expression: `#{count}`; for the characters `#{` in a string write `\\#{`")
  , ("let s = \"a ${} b\"\n", "syntax/empty-interpolation", "`${}` needs an expression: `${name}`")
  , ("let s = \"a ${x:5.2f}\"\n", "syntax/interpolation-format", "an insertion takes no format: `#{e}` is `show(e)` and nothing else")
  , ("let s = \"a #{x: Int}\"\n", "syntax/interpolation-format", "an expression with its type is written `${(e : T)}`")
  , ("let y = match (x) { \"a#{b}\" -> 1 }\n", "syntax/expected-pattern", "a string with `${…}` or `#{…}` is not a pattern: match a name and compare")
  , ("let s = \"a #{b\n", "lex/unclosed-bracket", "a `#{` in this string has no matching `}`")
  , ("data Curly'T { A }\n", "lex/reserved-identifier", "names that start with `Curly'` are reserved")
  , ("fn f(x: Int) -> Int = x\n", "syntax/result-arrow", "follows a colon")
  , ("fn f(xs: [Int]): Int {\n  for (let x of xs) { return x }\n  0\n}\n", "syntax/for-generator", "follows `in`, not `of`")
  , ("fn f(xs: [Int]): Int {\n  for (let x <- xs) { return x }\n  0\n}\n", "syntax/for-generator", "follows `in`, not `<-`")
  , ("let z = if (x in y) a else b\n", "syntax/missing-let", "`elem(x, xs)`")
  , ("fn f(n: Int): Int {\n  var i = n\n  while (i > 0) { i-- }\n  i\n}\n", "lex/dash-operator", "`i = i - 1`")
  , ("let y = x--1\n", "lex/dash-operator", "`a - -x`")
  , ("let p = do { x = 1, y = 2 }\n", "syntax/object-literal", "the name of its constructor")
  , ("fn f(x: Int): Int {\n  const y = x\n  y\n}\n", "syntax/missing-let", "there is no `const`: a definition is written `let y = …`")
  , ("fn f(xs: [Int]): Int {\n  var t = 0\n  mapM_(x => { t = t + x }, xs)\n  t\n}\n", "syntax/outer-variable", "use `for` and `if`")
  , ("let x = c ? 2 : 3\n", "syntax/ternary", "`if (c) a else b`")
  , ("let x = m ? 0\n", "syntax/ternary", "`(?)(a, b)`")
  , ("fn f(n) {\n  var x = n\n  x += 1\n  x\n}\n", "syntax/compound-assignment", "`x = x + e`")
  , ("fn f(n) {\n  var x = n\n  x *= 2\n  x\n}\n", "syntax/compound-assignment", "`x = x * e`")
  , ("fn f(n) {\n  var x = n\n  x ??= 2\n  x\n}\n", "syntax/compound-assignment", "`x = fromMaybe(e, x)`")
  , ("let y = l += 1\n", "syntax/compound-assignment", "`(+=)(a, b)`")
  , ("fn (+=)(a, b) = a + b\n", "syntax/reserved-operator", "cannot be named `+=`")
  , ("let (-=) = 3\n", "syntax/reserved-operator", "cannot be named `-=`: compound assignments are not available")
  , ("let (-=) = 3\n", "syntax/reserved-operator", "defined with `fn`, as in `fn (<+>)(a, b) = …`")
  , ("fn f((<+>)) = 1\n", "syntax/operator-binding", "`fn (<+>)(a, b) = …`")
  , ("fn f<T>(x: T): T = x\n", "syntax/type-variable-case", "lower case")
  , ("fn f(x) = g(x)\n  where g(y) = y\n", "syntax/where-block", "into the body")
  , ("fn f(x) = x where x > 0\n", "syntax/where-block", "into the body")
  , ("let v = xs[0]\n", "syntax/juxtaposition", "`xs !! i`")
  , ("let v = match (x) { A -> 1, B -> 2 }\n", "syntax/unexpected-token", "line breaks or `;`")
  , ("let v = !a\n", "syntax/expected-expression", "`not(x)`")
  , ("let f: IO<Int> = do {\n  var x <- pure(1)\n  pure(x)\n}\n", "syntax/variable-bind", "`var x = act?`")
  , ("fn f(x) {\n  let Just(y) <- x else { return 1 }\n  y\n}\n", "syntax/bind-else", "`let P = act? else { … }`")
  , ("let x = c ? 2 : 3\n", "syntax/ternary", "`?` touches it: `f(x)?`")
  , ("fn f(c) {\n  let x = c? 1 : 2\n  x\n}\n", "syntax/ternary", "`if (c) a else b`")
  , ("fn f(c) {\n  print(if (c) g? else 0)\n}\n", "syntax/bind-mark-branch", "would run before the choice is made")
  , ("fn f(c) {\n  print(match (c) { True -> g?; False -> 0 })\n}\n", "syntax/bind-mark-branch", "Make the `match` a statement")
  , ("fn f(a) {\n  let v = a || (g?)\n  print(v)\n}\n", "syntax/bind-mark-short-circuit", "`?` after `||`")
  , ("fn f(a) {\n  if (a, g?) { h }\n}\n", "syntax/bind-mark-condition", "Nest a second `if`")
  , ("fn f(x) {\n  match (x) {\n    n | g(n)? -> h\n    _ -> pure(Unit)\n  }\n}\n", "syntax/bind-mark-condition", "take the result before the `match`")
  , ("fn f(xs) {\n  print([g(x)? | let x in xs])\n}\n", "syntax/bind-mark-comprehension", "`let ys = (for (\8230) { yield \8230 })?`")
  , ("let f = do {\n  g?\n  h\n}\n", "syntax/bind-mark-whole", "a statement runs its action as it is, remove the `?`")
  , ("let f = do {\n  return g?\n}\n", "syntax/bind-mark-whole", "write `return e`")
  , ("let f = do { g? }\n", "syntax/bind-mark-whole", "the result here is the action itself")
  , ("fn f(c) {\n  let v = if (c) g? else 0\n  print(v)\n}\n", "syntax/bind-mark-whole", "put the right side in parentheses, `let x = (…)?`, and remove")
  , ("let v = g?\n", "syntax/bind-mark-outside-block", "this definition is not in one")
  , ("let f = do {\n  let q = [| g? |]\n  print(q)\n}\n", "syntax/bind-mark-outside-block", "a quotation or a splice")
  , ("fn f(x) {\n  print(when(x) { y }?)\n}\n", "syntax/bind-mark-operand", "`(f(a) { \8230 })?`")
  , ("fn f(c) {\n  let v = if (c) { h(g?) } else { 0 }\n  print(v)\n}\n", "syntax/action-in-let", "takes the result of an action with `?`")
  , ("fn f(n: Int): Int {\n  for (let i = 0; i < n; i++) { return i }\n  0\n}\n", "syntax/for-generator", "`for (let i in [0 .. n - 1]) { … }`")
  , ("fn f(xs: [Int]): Int {\n  for x in xs { return x }\n  0\n}\n", "syntax/missing-let", "`for (let x in xs) { … }`, with parentheses")
  , ("# a header\nlet x = 1\n", "syntax/hash-comment", "a comment starts with `//`")
  , ("let x = 1 {- one -}\n", "syntax/haskell-syntax", "a comment is written `/* … */`")
  , ("struct P { x: Int }\n", "syntax/expected-declaration", "there is no `struct`: a type with named fields is declared with `data`")
  , ("enum Color { Red, Green }\n", "syntax/expected-declaration", "`data Color { Red, Green }`")
  , ("interface Shape { }\n", "syntax/expected-declaration", "declared in a class")
  , ("function f(x) { x }\n", "syntax/expected-declaration", "declared with `fn`")
  , ("fn f(xs: [Int]): IO<Unit> {\n  for (let x in xs) { g(x) }\n  let _ = pure(xs)?\n}\n", "syntax/block-must-end-with-expression", "after `let _ = …?` that is `pure(Unit)`")
  , ("fn f(c) {\n  if (c, d,) { g }\n}\n", "syntax/trailing-comma", "no comma after the last condition")
  , ("fn f(x) = match (x) { n | n > 0, -> 1; _ -> 2 }\n", "syntax/trailing-comma", "no comma after the last guard")
  , ("let x := 3\n", "syntax/walrus", "a definition is written with `=`: `let x = 3`")
  , ("let f = do {\n  var n := 0\n  n\n}\n", "syntax/walrus", "a variable is written with `=`: `var n = 0`")
  , ("let f = do {\n  var n = 0\n  n := 1\n  n\n}\n", "syntax/walrus", "an assignment is written with `=`: `n = …`")
  , ("let (a: Int, b: Bool) = p\n", "syntax/annotation-needs-parens", "write the type of the tuple behind it, `let (a, b): (Int, Bool) = …`")
  , ("let p = (1 : Int, \"a\")\n", "syntax/annotation-needs-parens", "give the part parentheses of its own, `((1 : Int), \"a\")`")
  , ("fn f(n) {\n  var i = 0\n  while (i < n) { i++ }\n  i\n}\n", "syntax/expected-expression", "`i = i + 1`")
  , ("fn f(n) {\n  var i = n\n  i++\n  i\n}\n", "syntax/expected-expression", "found line break (the statement ends here): `++` joins two lists; to add one to a variable write `i = i + 1`")
  , ("fn f(x) {\n  break\n}\n", "syntax/break-outside-loop", "there is no loop around it")
  , ("fn f(xs) {\n  var d = 0\n  for (let x in xs) {\n    d = if (x) continue else x\n  }\n  d\n}\n", "syntax/misplaced-jump", "`continue` is a statement and gives no value: it cannot stand inside an expression. A branch can leave where its `match` or `if` is a statement of the loop, with blocks that assign, or the whole right side of a `let`: `let v = match (x) { 0 -> continue; _ -> … }`")
  , ("fn f(xs) {\n  var d = 0\n  for (let x in xs) {\n    d = if (x == 9) break else x\n  }\n  d\n}\n", "syntax/misplaced-jump", "the function `break` of the Prelude is applied, `break(p, xs)`")
  , ("fn f(x) {\n  for (let y in x) { mapM_(z => break, y) }\n}\n", "syntax/break-outside-loop", "another function")
  , ("fn f(x: Int): Int {\n  let a = val(x)? + 1\n  a\n}\n", "syntax/bind-mark-pure", "this function gives `Int`, which is no action: a function that is not an action cannot run one. Give it the type of an action, `IO<Int>`")
  , ("fn f(x: Int): Unit = g(x)?\n", "syntax/bind-mark-pure", "this function gives `Unit`")
  , ("fn f(xs) {\n  let ys = for (let x in xs) { yield - 1 }\n  ys\n}\n", "syntax/yield-operator", "the operator `-` follows it, which makes `yield` a name that nothing defines: write `yield -x` or `yield (-x)`")
  , ("fn f(xs) {\n  let ys = for (let x in xs) { yield + 1 }\n  ys\n}\n", "syntax/yield-operator", "write `yield e`, with the whole value behind it")
  , ("let f = do {\n  try\n  {\n    g\n  } catch (e: T) { h() }\n}\n", "syntax/brace-on-new-line", "the block of a `try` begins on the line of the `try`: write `try {`")
  , ("let f = try\n{\n  g()\n} catch (e: T) { h() }\n", "syntax/brace-on-new-line", "the block of a `try` begins on the line of the `try`")
  , ("let f = do {\n  k(try\n  {\n    g()\n  } catch (e: T) { h() })\n}\n", "syntax/brace-on-new-line", "the block of a `try` begins on the line of the `try`")
  , ("fn f(x) {\n  for (let y in x) { g(do { continue }) }\n  y\n}\n", "syntax/break-outside-loop", "another function")
  , ("fn f(x) {\n  while (True) { g(x) }\n  g(x)\n}\n", "syntax/unreachable", "no `break`")
  , ("fn f(x) {\n  return x\n  g(x)\n}\n", "syntax/unreachable", "every path")
  , ("fn f(x) = g(match (x) {\n  A -> { return 1 }\n  B -> 2\n})\n", "syntax/misplaced-return", "the whole body of a function")
  , ("data E<a> { P<b>(b): E<a> }\n", "syntax/constructor-result", "need no declaration")
  , ("fn f(x) {\n  if (x) { } else { g(x) }\n}\n", "syntax/block-must-end-with-expression", "cannot be empty")
  , ("fn f(xs) {\n  for (let x in xs) { }\n  xs\n}\n", "syntax/block-must-end-with-expression", "body of a loop")
  , ("fn f(xs) {\n  for (let x in xs) { yield x }\n}\n", "syntax/yield-outside-loop", "this loop is a statement whose value is not used: give the loop a name, `let ys = for (…) { … }`; a function called `yield` is called with `` `yield`(x) ``")
  , ("fn f(xs) {\n  yield xs\n}\n", "syntax/yield-outside-loop", "there is no loop around it")
  , ("fn f(xs) = match (xs) {\n  [] -> for (let x in xs) { yield x }\n  _ -> pure(Unit)\n}\n", "syntax/yield-outside-loop", "put the loop in parentheses")
  , ("fn f(xs) {\n  let ys = for (let x in xs) { forM_(xs) { y => yield y } }\n  ys\n}\n", "syntax/yield-in-function", "`yield` belongs to the loop, and this is another function: use `for` and `if` in the place of `forM_` and `when`")
  , ("fn f(xs) {\n  let ys = for (let x in xs) {\n    let z = do { yield x; 1 }\n    yield z\n  }\n  ys\n}\n", "syntax/yield-in-function", "a block of its own")
  , ("fn f(xs) {\n  let ys = for (let x in xs) { yield() }\n  ys\n}\n", "syntax/yield-unit", "`yield()` yields nothing: the unit value is `yield Unit`, the function is `` `yield` ``")
  , ("fn f(xs) {\n  let ys = for (let x in xs) { print(x); yield x }\n  ys\n}\n", "syntax/action-in-let", "this loop runs actions, so its list comes out of an action: write `let ys = (for (…) { … })?`")
  , ("fn f(xs) {\n  var ys = for (let x in xs) { print(x); yield x }\n  ys\n}\n", "syntax/action-in-let", "take the list first, `let ys = (for (…) { … })?`")
  , ("fn f(xs) {\n  let ys = (for (let x in xs) { yield x })?\n  pure(ys)\n}\n", "syntax/pure-loop-bind", "this loop runs no action and its value is the list itself: write `let ys = for (…) { … }`")
  , ("fn f(xs) = g(for (let x in xs) { if (x) { return 1 }; yield x })\n", "syntax/misplaced-return", "`return` is a statement of a block")
  , ("fn f(xs) {\n  return for (let x in xs) { if (x) { return [] }; yield x }\n}\n", "syntax/misplaced-return", "this loop is part of an expression, and `return` leaves a function")
  , ("fn f(xs) {\n  var n = 0\n  g(for (let x in xs) { n = n + 1; yield x }, n)\n}\n", "syntax/outer-variable", "only the list gets out of a loop that is part of an expression")
  , ("fn f(xs) {\n  for (let x in xs) { g(x) } + 1\n}\n", "syntax/misplaced-loop", "a loop that is a statement has no value, and no operator can follow it")
  , ("fn f(xs) {\n  let ys = for (let x in xs) { yield x } ++ xs\n  ys\n}\n", "syntax/misplaced-loop", "put the loop in parentheses, `(for (…) { … }) ++ …`")
  ]

-- Inputs that look like the cases above and are accepted.
accepted :: [(String, Text)]
accepted =
  [ ("the last expression of a lambda can leave it, as that of a function"
    , "let f = x => match (x) { A -> { return 1 }; B -> 2 }\nlet g = (x) => if (x) return 1 else 2\n")
  , ("`return` without a value", "fn f(x: Bool): IO<Unit> {\n  if (x) return\n  if (g(x)) return else h\n  g(x)\n}\n")
  , ("a `do` is a value of its own, in parentheses also where a block stands"
    , "let a = do { g; return h }\nfn f(x) = (do { return g(x) })\nfn k(x) { l(do { g(x) }, [do { return 1 }]) }\n")
  , ("a statement in parentheses with a `?` is one of the block around it"
    , "fn f(xs) {\n  var n = 0\n  for (let x in xs) {\n    let y = (if (x) { n = n + 1; continue } else g(x))?\n    let z = (match (y) { A -> { return h(n) }; _ -> pure(1) })?\n    n = n + z\n  }\n  h(n)\n}\n")
  , ("a `let` with constraints, an operator and an import"
    , "let z: a where Num<a>, Show<a> = 0\nlet (<+>): (Int, Int) -> Int = (a, b) => a + b\n@foreign(\"math.h sin\")\nlet csin: Double -> Double\n")
  ] ++
  [ ("`break` as the function of the Prelude in a loop: applied, passed on, and in a file that has the name"
    , "fn f(ls) {\n  var out = []\n  for (let l in ls) {\n    let (a, b) = break(isSpace, l)\n    let h = uncurry(break)\n    let k = break<Char>(isSpace)\n    out = out ++ [a, snd(h((isSpace, b))), fst(k(l))]\n  }\n  out\n}\nfn g(break, xs) {\n  var d = 0\n  for (let x in xs) { d = if (x) break else x }\n  d\n}\n")
  , ("`continue` as a name of the file in a loop"
    , "import Brick { continue }\nfn f(xs) {\n  var d = 0\n  for (let x in xs) { d = g(continue, x) }\n  d\n}\n")
  , ("both words in an expression where no loop is around", "fn f(xs) = map(continue, xs)\nlet g = if (c) break else span\n")
  , ("a branch that leaves, where the `match` or the `if` is the whole right side of a `let`"
    , "fn f(xs) {\n  var d = 0\n  for (let x in xs) {\n    let e = match (x) {\n      0 -> continue\n      9 -> break\n      _ -> x * 2\n    }\n    let g = if (x == 3) break else x\n    d = d + e + g\n  }\n  d\n}\n")
  , ("a `?` in a function whose result can be an action: a list, a string, a pair, a function, an applied type, a type of the program, no type"
    , "fn a(xs: [Int]): [Int] {\n  let x = xs?\n  pure(x + 1)\n}\nfn b(s: String): String = [toUpper(s?)]\nfn c(x: Int): (String, Int) = pure(snd(g(x)?))\nfn d(x: Int): Int -> Int = h(x)? + 1\nfn e(x: Int): Maybe<Int> = Just(g(x)? + 1)\nfn i(x: Int): Parser = p(x)? + 1\nfn j(x) = p(x)? + 1\n")
  , ("a `?` in a block, a lambda and a loop of their own inside a function that is no action"
    , "fn f(x: Int): Int {\n  let g = y => h(y)? + 1\n  let m = runIdentity(do { let v = k(x)?; pure(v) })\n  let n = forM_(xs) { y => print(h(y)?) }\n  length(for (let y in ys, p(y)?) { yield q(y)? })\n}\n")
  , ("a `?` in a function that gives `Int`, where the file has a type of that name, imports it by name, or imports the Prelude itself"
    , "type Int = IO<Integer>\nfn f(x: Integer): Int = pure(g(x)? + 1)\n")
  , ("the same with an import", "import M { Int }\nfn f(x: Integer): Int = pure(g(x)? + 1)\n")
  , ("the same with the Prelude imported", "import Prelude\nimport M\nfn f(x: Integer): Int = pure(g(x)? + 1)\n")
  , ("`yield` with an operator behind it, in a file that has the name", "fn f(yield, xs) {\n  let ys = (for (let x in xs) { yield - x })?\n  pure(ys)\n}\n")
  , ("`yield -x` and `yield (-x)`", "fn f(xs) = for (let x in xs) { yield -x; yield (-x) }\n")
  ] ++
  [ ("statements that run no action in a loop that is the right side of `=`: a loop with a `break`, an `if` with a variable of its own, a `match`, a `while`"
    , "fn f(n) {\n  let ys = for (let i in [1 .. n]) {\n    for (let j in [1 .. 3]) {\n      if (j == 2) { break }\n    }\n    if (i > 1) {\n      var t = i\n      t = t + 1\n    }\n    match (i) {\n      1 -> { continue }\n      _ -> { var u = i; u = u + 1 }\n    }\n    while (c) { if (i) { break } }\n    yield i\n  }\n  ys\n}\n")
  , ("the same statements in a branch that gives the value of a `let`", "fn f(c, xs) {\n  let v = if (c) {\n    for (let x in xs) { if (x) { break } }\n    1\n  } else {\n    2\n  }\n  v\n}\n")
  , ("a clause that ends with `throwIO`, and statements behind the `try`", "fn f(act) {\n  try {\n    act\n  } catch (e: T) {\n    g(e)\n    throwIO(e)\n  }\n  h\n}\n")
  , ("a `yield` and then a `return`", "fn f(xs) {\n  let ys = for (let x in xs) {\n    if (x) {\n      yield x\n      return Left(x)\n    }\n    yield x\n  }\n  Right(ys)\n}\n")
  ] ++
  [ ("a `try` as a statement, with several clauses and `finally`", "let f = do {\n  try {\n    g\n  } catch (e: T) {\n    h(e)\n  } catch (Con(x)) {\n    h(x)\n  } catch (_: M.U<Int>) {\n    k\n  } finally {\n    k\n  }\n}\n")
  , ("a `try` with `finally` alone, and one whose clause is empty", "let f = do {\n  try { g } finally { h }\n  try { g } catch (_: T) { }\n  h\n}\n")
  , ("the value of a `try`: bound, the value of a function, an argument, in parentheses with a mark", "let f = do {\n  let x = (try { g } catch (e: T) { h })?\n  k(try { g } catch (e: T) { h }, x)\n  k((try { g } finally { h })?)\n}\nlet v = do { try { g } catch (e: T) { h } }\n")
  , ("leaving a `try` that is a statement: `return`, `break`, `continue` in the block and in a clause", "fn f(xs) {\n  for (let x in xs) {\n    try {\n      if (x) { break }\n      g\n    } catch (e: T) {\n      if (e) { return 1 }\n      continue\n    } finally {\n      h\n    }\n  }\n  pure(0)\n}\n")
  , ("a variable in a `try`: read everywhere, assigned to in a clause, its own in the block", "let f = do {\n  var n = 0\n  try {\n    var m = n\n    m = m + 1\n    g(m)\n  } catch (e: T) {\n    n = n + 1\n  } finally {\n    var k = 0\n    k = k + 1\n    h(k)\n  }\n  pure(n)\n}\n")
  , ("`yield` in a clause and behind the `try`, a mark in the block and in a clause", "fn f(xs) {\n  let ys = (for (let x in xs) {\n    let v = (try { pure(g(x)?) } catch (e: T) { yield 0; continue })?\n    yield v + h?\n  })?\n  ys\n}\n")
  , ("a loop of its own in a `finally` block, and a function with a `return`", "fn f(xs) {\n  try { g } finally {\n    for (let x in xs) { if (x) { break } }\n    forM_(xs) { x => return x }\n  }\n}\n")
  , ("`try`, `catch` and `finally` as functions", "let f = do {\n  let r = try(g)?\n  let s = try<IOException>(g)?\n  let t = (try { g })?\n  try { g }\n  catch(g) { e => h(e) }\n  catch(g, h)\n  finally(g) { h }\n  finally(g, h)\n  g.catch { e => h(e) }\n  E.try(g) |> finally(h)\n}\n")
  , ("`try`, `catch` and `finally` as names", "import M { try, catch, finally }\nlet try = 1\nlet catch = try + 1\nfn finally(catch) = x => try\nfn g(c) = if (c) try else catch\n")
  , ("both insertions, and a hash that opens none", "fn f(x, n) = \"a ${x} b #{n + 1} \\#{n} # #1 ##{n}\"\n")
  , ("an expression with its type in an insertion", "fn f(x, xs) = \"${(x : String)} #{(xs : [Int])} #{[y + 1 | let y in xs]}\"\n")
  , ("a show insertion with a block, a match, a string and a lambda in it", "fn f(x) = \"#{if (x) 1 else 2} #{match (x) { True -> 1; _ -> 2 }} #{length(\"a #{x}\")} #{map(y => y, [x])}\"\n")
  , ("a mark in a show insertion", "fn f(p) {\n  putStrLn(\"n = #{count(p)?} of #{total?}\")\n}\n")
  , ("a show insertion in three quotes", "let s = \"\"\"\n  a #{b}\n    \\#{c} ${d}\n  \"\"\"\n")
  , ("a mark in arguments, operands, pipes and literals", "fn f(p) {\n  print(g(h?, k(p)?) + m? |> n(o?))\n  print([a?, b?], (c?, d?), [e? .. 9], (i? : Int), (j?))\n  print(P { x = a? }, { ...p, x = b? }, \"${c?} and ${d?}\")\n}\n")
  , ("a mark on a name, a field, a call of a result and a mark", "fn f(x) {\n  print(x? + x.y? + g?.z + g?(1) + (g?)?)\n  print(g?\n    .z)\n}\n")
  , ("a mark before the first `&&` or `||`", "fn f(a) {\n  print(g? && a || a)\n}\n")
  , ("a mark in the condition of a statement `if` and the scrutinee of a statement `match`", "let f = do {\n  if (g?) { h }\n  match (k?) {\n    0 -> h\n    _ -> pure(Unit)\n  }\n}\n")
  , ("a mark in a branch that is a statement, and in `else if`", "let f = do {\n  if (g?) h(k?) else if (m?) h(n?) else h(0)\n  match (k?) {\n    0 -> h(n?)\n    _ -> pure(Unit)\n  }\n}\n")
  , ("a mark in the condition of an `if` and the scrutinee of a `match` inside an expression", "let f = do {\n  print(if (g?) 1 else 2)\n  print(match (k?) { 0 -> 1; _ -> 2 })\n}\n")
  , ("a mark in a branch that is a block", "fn f(c) {\n  let v = (if (c) { pure(g? + 1) } else { pure(0) })?\n  print(v)\n}\n")
  , ("a mark in the first condition of `if` and `while`", "let f = do {\n  if (let Just(x) = m?, x > 0) { h(x) }\n  while (g?, k) { h(1) }\n}\n")
  , ("marks in the generators and conditions of `for`", "let f = do {\n  for (let x in g?, k(x)?, let y = m(x)?, let z in n(y)?) { h(z) }\n}\n")
  , ("a mark on the right side of a definition, a variable and an assignment", "fn f(m) {\n  let (a, b) = g?\n  let c = h(k?)?\n  var x = g?\n  x = h(g?)?\n  let Just(n) = m? else { return pure(0) }\n  return pure(a + b + c + x + n)\n}\n")
  , ("a mark under `return` and `yield`", "fn f(xs) {\n  let ys = (for (let x in xs) { yield g(h(x)?) })?\n  return k(m?, ys)\n}\n")
  , ("a mark in the body of a function, of a lambda and of a method", "fn f(x) = g(h(x)?)\nlet k = x => g(h(x)?)\nlet m = (x, y) => { g(h(x)?, y) }\nclass C<a> { fn c(x: a): IO<Int> = g(h(x)?) }\ninstance C<Int> { fn c(x) = g(k(x)?) }\n")
  , ("marks in the arms of a function that is a `match`", "fn f(x) = match (x) {\n  0 -> g(h?)\n  _ -> g(k?)\n}\n")
  , ("a mark in the block of a list comprehension's lambda", "fn f(xs) {\n  print([x | let x in xs, x > 0])\n  forM_(xs) { x => print(g(x)?) }\n}\n")
  , ("`?` in operators", "let a = p?.Name\nlet b = p ?. x\nlet c = a ?? b\nlet d = o .:? \"k\"\nlet e = xs ^? l\nlet g = o ?~ 1\nlet h = (?)\nlet i = a M.? b\n")
  , ("`const` is a function of the Prelude", "let k = const(1, 2)\nlet c = const\nfn f(const) = const\n")
  , ("a Unicode operator", "fn (\8853)(a, b) = a + b\nlet y = 1 \8853 2\n")
  , ("a prefix operator in a declaration head", "data (:*:)<a, b> { a :*: b }\ntype (<~)<a, b> = (b) -> a\nclass (<:)<a, b> { fn up(x: a): b }\n")
  , ("negative literals in patterns", "fn h((-1, [-2, -3])) = 1\nfn g((-1)) = 1\n")
  , ("a comparison with blanks", "let x = a < b && c > d\n")
  , ("a lambda as the block of a call", "let x = f(y) { x => a(x); b }\n")
  , ("the same name in two groups of a block", "let f = do {\n  let x = 1\n  g(x)\n  let x = 2\n  x\n}\n")
  , ("a shadowing bind", "fn f(x) {\n  let x = g(x)?\n  pure(x)\n}\n")
  , ("a list type of one element", "let x: [A] = 1\nlet y: Proxy<'[A, B]> = 1\n")
  , ("a re-export and a qualified import of the same module", "module M\nexport import A { y }\nimport A as B { x }\n")
  , ("names that contain a reserved prefix", "let curly = 1\nlet __arg1 = Curl.f\n")
  , ("a parenthesised function result", "let x: A -> (B -> C) = 1\nlet y: Unit -> A = 1\n")
  , ("a branch that does nothing, where no value is asked for",
     "fn f(c, n) {\n  var x = n\n  if (c) { x = 1 } else { }\n  if (c) { }\n  match (n) { 0 -> { }; _ -> { x = 2 } }\n  x\n}\n")
  , ("a branch that does nothing in an action",
     "fn f(c) {\n  if (c) { } else { g(c) }\n  match (c) { True -> g(c); False -> { } }\n  for (let x in h(c)) { if (x) { } else { g(x) } }\n  g(c)\n}\n")
  , ("`return` in the branches of a body that is a `match` or an `if`",
     "fn f(x) = match (x) {\n  A -> { return 1 }\n  B -> return 2\n  C -> match (x) { A -> return 3; _ -> 4 }\n  _ -> 5\n}\nfn g(c) = if (c) { return 1 } else { for (let x in c) { if (x) { return 2 } }; 3 }\n")
  , ("`++` at the end of a line, behind more than a name that starts a statement",
     "fn f(xs, ys) {\n  let zs = xs ++\n    ys\n  let g = as =>\n    as++\n    ys\n  print(zs)++\n    g(xs)\n  xs.ys++\n    zs\n  xs ++\n    zs\n}\nlet h = (xs++\n  ys)\n")
  , ("loops whose list is used: the right side of `let`, `let <-` and `var`, the body of a function, an argument, an operand, in parentheses",
     "fn a(xs) {\n  let ys = for (let x in xs) { yield x }\n  let zs = (for (let x in xs) { print(x); yield x })?\n  var ws = while (c) { yield 1; break }\n  g(for (let x in ys) { yield x }, 1 + for (let z in zs) { yield z })\n  (for (let w in ws) { yield w }).length\n}\nfn b(xs) = for (let x in xs, x > 0) { yield x * x }\nfn c(n) = while (True) { yield n }\nlet top = for (let x in xs) { yield x }\n")
  , ("`yield` through loops that are statements and through branches",
     "fn f(xs) {\n  let ys = for (let x in xs) {\n    for (let y in x) { yield y }\n    while (c) { if (x) { yield 1 } else { yield 2 } }\n    match (x) { 1 -> yield 3; _ -> { yield 4 } }\n    if (x) yield 5 else yield 6\n    let Just(z) = x else { yield 7; continue }\n    yield z\n  }\n  ys\n}\n")
  , ("the forms of `yield` that are the keyword in such a loop",
     "fn f(xs) {\n  let ys = for (let x in xs) {\n    yield x\n    yield(x)\n    yield (x, 1)\n    yield -1\n    yield [1]\n    yield \"a\"\n    yield if (x) 1 else 2\n    yield match (x) { _ -> 1 }\n    yield y => y\n    yield Unit\n    yield x\n      + 1\n  }\n  ys\n}\n")
  , ("`yield` as a name in such a loop: a binding, the escaped and the qualified name",
     "fn f(xs) {\n  let ys = (for (let x in xs) {\n    let yield = g\n    yield(x)\n    `yield`(x)\n    C.yield(x)\n    yield - 1\n    yield.field\n    yield\n    let yield = h(x)?\n    yield\n  })?\n  ys\n}\nfn g(xs) {\n  var yield = 0\n  let ys = for (let x in xs) { yield = 3; yield yield }\n  ys\n}\n")
  , ("`yield` is an ordinary name where no loop gives a list",
     "import Conduit { yield }\nfn yield(x) = x\nfn f(xs) {\n  for (let x in xs) { yield(x); yield (x, 1); yield { x }; yield(2) }\n  yield(xs)\n  let yield = 1\n  yield - 1\n}\nfn g(xs) = for (let x in xs) { forM_(xs) { y => yield(y) }; `yield` }\n")
  , ("`return`, `break`, `continue` and a variable of the block in a loop that is the right side of a `let`",
     "fn f(xs) {\n  var n = 0\n  let ys = for (let x in xs) { n = n + 1; if (x) { continue }; if (n) { break }; if (n > 3) { return [] }; yield x }\n  ys\n}\nfn g(xs) = for (let x in xs) { if (x) { return [] }; yield x }\n")
  , ("jumps and variables of its own in a loop that is an argument",
     "fn f(xs) = g(for (let x in xs) { var n = 0; n = n + x; if (x) { continue }; if (n) { break }; yield n })\nfn h(xs) {\n  for (let y in xs) {\n    g(for (let x in xs) { if (x) { break }; yield x })\n  }\n}\n")
  , ("loops whose list is used inside each other, and as the branches of a `match` in parentheses or in a block",
     "fn f(n) = for (let i in [1 .. n]) {\n  let row = for (let j in [1 .. i]) { yield i * j }\n  yield row\n}\nfn g(xs) = match (xs) {\n  [] -> { let ys = for (let x in xs) { yield x }; ys }\n  _ -> (for (let x in xs) { yield x })\n}\n")
  , ("a loop that is a statement, also as a branch and as the last statement",
     "fn f(xs) = match (xs) {\n  [] -> for (let x in xs) { g(x) }\n  _ -> { while (c) { h } }\n}\nfn g(xs) {\n  if (xs) for (let x in xs) { g(x) } else while (c) { h }\n  for (let x in xs) { g(x) }\n}\n")
  , ("`let _ <- e` and `let _ = e?` as the last statement of a block whose value is not used: the body of a loop, a branch of an `if` or a `match` that is a statement, the blocks of a `try` that is one"
    , "fn f(c, xs) {\n  for (let x in xs) {\n    let _ = g(x)?\n  }\n  while (c) { h; let _ = g(c)? }\n  if (c) { let _ = g(c)? }\n  if (c) { h; let _: Int = g(c)? } else { let _ = g(xs)? }\n  match (xs) {\n    [] -> { let _ = g(c)? }\n    _ -> h\n  }\n  try { let _ = g(c)? } catch (e: T) { let _ = g(e)? } finally { let _ = g(xs)? }\n  if (c) { if (xs) { let _ = g(c)? } }\n  h\n}\n")
  , ("a comma behind the last type parameter, type argument, class of a `deriving` and constraint of a `where`"
    , "data P<a, b,> deriving Eq, Show, { P(a, b) }\nnewtype N<a,>(a) deriving Show, deriving newtype Num,\n")
  , ("the same in a function, a class, an instance and a type application"
    , "fn f<a, b,>(x: Map<a, b,>): Int where Eq<a>, Show<b>, = g<Int,>(x)\nfn h<a,>(x: a): a where Eq<a>, { x }\nclass C<a,> where Show<a>, { fn c(x: a): Int where Eq<a>,; }\ninstance C<P<a, b,>> where Show<a>, Show<b>, { fn c(x) = 1 }\ninstance deriving Ord<P<a, b,>> where Ord<a>, Ord<b>,;\n")
  , ("`:=` as the constructor of a library: in an expression, a pattern, a definition that takes one apart, and a statement whose left side is no variable"
    , "data S { String := Int }\nlet s = \"a\" := 1\nlet k := v = s\nfn f(x) = match (x) { n := m -> g(n, m) }\nfn h(x) {\n  var n = 0\n  let y := z = x\n  x := n\n  n = z\n  y := n\n}\n")
  , ("a type for a part of a tuple, in parentheses of its own", "let ((a: Int), b) = p\nlet q = ((1 : Int), \"a\")\nlet (c, d): (Int, Bool) = p\n")
  , ("the operators `?` and `+=` of a library, by name",
     "import L { (+=), (?) }\nimport M as M\nlet a = (+=)(x, 1)\nlet b = (?)(m, 0)\nlet c = foldr((+=), z, xs)\nlet d = x M.+= 1\nlet e = m M.? 0\nlet f = m ?? 0\nexport { (+=) }\ninstance C<T> { fn (+=)(a, b) = a }\n")
  ]

-- The statements of a loop body, each with whether its `yield` is the
-- keyword: in a loop whose list is used, and in a loop that is a statement.
yieldForms :: [(Text, Bool, Bool)]
yieldForms =
  [ ("yield x", True, False)
  , ("yield(x)", True, False)
  , ("yield (a, b)", True, False)
  , ("yield -1", True, False)
  , ("yield [1]", True, False)
  , ("yield { x }", True, False)
  , ("yield if (x) 1 else 2", True, False)
  , ("yield - 1", False, False)
  , ("yield.field", False, False)
  , ("yield = 3", False, False)
  , ("let yield <- g(x)", False, False)
  , ("yield", False, False)
  , ("yield\n    x", False, False)
  , ("let yield = g\n    yield(x)", True, False)
  , ("`yield`(x)", False, False)
  , ("C.yield(x)", False, False)
  , ("yield()", True, False)
  , ("if (x) { yield x }", True, False)
  , ("while (x) { yield x }", True, False)
  , ("g(y => { yield(y) })", False, False)
  , ("g(x) { yield(x) }", False, False)
  , ("let z = do { yield(x) }", False, False)
  ]

-- The kinds of the nodes of a tree, from the root down.
kindsOf :: Node -> [NodeKind]
kindsOf n = nodeKind n : concatMap kindsOf (childNodes n)

-- Loops, each with the number of them whose list is used.
loopPlaces :: [(Text, Int)]
loopPlaces =
  [ ("fn f(xs) {\n  let ys = for (let x in xs) { g(x) }\n  ys\n}\n", 1)
  , ("fn f(xs) {\n  let ys = (while (c) { g(x) })?\n  ys\n}\n", 1)
  , ("fn f(xs) {\n  var ys = for (let x in xs) { g(x) }\n  ys\n}\n", 1)
  , ("fn f(xs) = for (let x in xs) { g(x) }\n", 1)
  , ("fn f(xs) = g(for (let x in xs) { g(x) })\n", 1)
  , ("fn f(xs) = xs ++ for (let x in xs) { g(x) }\n", 1)
  , ("fn f(xs) = (while (c) { g(x) })\n", 1)
  , ("fn f(xs) = [for (let x in xs) { g(x) }]\n", 1)
  , ("fn f(xs) = x => for (let x in xs) { g(x) }\n", 1)
  , ("fn f(xs) = for (let x in xs) { for (let y in x) { g(y) } }\n", 1)
  , ("fn f(xs) = for (let x in xs) { let y = for (let y in x) { g(y) }; g(y) }\n", 2)
  -- statements
  , ("fn f(xs) {\n  for (let x in xs) { g(x) }\n  while (c) { g(x) }\n}\n", 0)
  , ("fn f(xs) {\n  if (xs) for (let x in xs) { g(x) } else { while (c) { g(x) } }\n  match (xs) { [] -> for (let x in xs) { g(x) }; _ -> { while (c) { g(x) } } }\n}\n", 0)
  , ("fn f(xs) = match (xs) {\n  [] -> for (let x in xs) { g(x) }\n  _ -> while (c) { g(x) }\n}\n", 0)
  , ("fn f(xs) = if (xs) for (let x in xs) { g(x) } else while (c) { g(x) }\n", 0)
  , ("fn f(xs) {\n  let v = (match (xs) { [] -> for (let x in xs) { g(x) }; _ -> g(xs) })?\n  g(xs) { for (let x in xs) { g(x) } }\n}\n", 0)
  ]

-- Lines with `try`, each with the number of `try` statements and
-- expressions in them: elsewhere the word is the name of a function.
tryPlaces :: [(Text, Int)]
tryPlaces =
  [ ("let f = do {\n  try(g)\n}\n", 0)
  , ("let f = do {\n  try<IOException>(g)\n}\n", 0)
  , ("let f = do {\n  try { g }\n}\n", 0)
  , ("let f = do {\n  let r = (try { g })?\n  r\n}\n", 0)
  , ("let f = do {\n  try { g }\n  catch (e) { h }\n}\n", 0)
  , ("let f = do {\n  try { g }\n  catch (Con(x)) { h }\n}\n", 0)
  , ("let f = do {\n  try { g }\n  finally { h }\n}\n", 0)
  , ("let f = do {\n  try { g }; finally { h }\n}\n", 0)
  , ("let f = do {\n  catch(g) { e => h(e) }\n  finally(g) { h }\n}\n", 0)
  , ("let f = do {\n  try { g } catch (e: T) { h }\n}\n", 1)
  , ("let f = do {\n  try { g } finally { h }\n}\n", 1)
  , ("let f = do {\n  try { g } catch (Con(x)) { h }\n}\n", 1)
  , ("let f = do {\n  try {\n    g\n  } catch (e: T) {\n    h\n  } finally {\n    h\n  }\n}\n", 1)
  , ("let f = do {\n  let x = (try { g } catch (e: T) { h })?\n  x\n}\n", 1)
  , ("let f = do { try { g } catch (e: T) { h } }\n", 1)
  , ("let f = k(try { g } catch (e: T) { h }, 1)\n", 1)
  , ("let f = k((try { g } finally { h }), [try { g } finally { h }])\n", 2)
  , ("let f = do {\n  try { try { g } finally { h } } catch (e: T) { try { g } catch (_: U) { h } }\n}\n", 3)
  -- a comment between the block and the clause
  , ("let f = do {\n  try { g } /* why */ catch (e: T) { h }\n}\n", 1)
  ]

-- Rules of the lexer and the parser, read from the source: a message without
-- a case above is a message nobody has seen.
ruleNames :: IO [Text]
ruleNames = S.toList . S.fromList . concat <$> mapM rulesOf ["src/Curly/Lexer.hs", "src/Curly/Parser.hs", "src/Curly/Control.hs"]
  where
    rulesOf f = do
      text <- TE.decodeUtf8 <$> BS.readFile f
      pure [ q | q <- T.splitOn "\"" text, any (`T.isPrefixOf` q) ["lex/", "syntax/"]
               , T.all (\c -> c `elem` ['a' .. 'z'] || c `elem` ("/-" :: String)) q ]

negativeTests :: TestTree
negativeTests = testGroup "targeted diagnostics"
  [ testGroup "rule and position"
      [ testCase (show i ++ " " ++ T.unpack (cRule c) ++ ": " ++ show (cSrc c)) $ do
          let got = diagAt (cSrc c)
              want = (cRule c, cLine c, cCol c)
          if cOnly c then got @?= [want]
          else assertBool ("expected " ++ show want ++ " among " ++ show got) (want `elem` got)
          assertLossless (cSrc c)
      | (i, c) <- zip [1 :: Int ..] cases ]
  , testCase "every rule of the lexer and the parser has a case" $ do
      names <- ruleNames
      assertBool "no rules found" (length names > 100)
      [r | r <- names, r `notElem` map cRule cases] @?= []
  , testGroup "wording"
      [ testCase (T.unpack rule ++ ": " ++ show src) $
          case [diagMessage d | d <- parseDiagnostics (parseModule src), diagRule d == rule] of
            [] -> assertFailure ("no " ++ T.unpack rule)
            ms -> assertBool (show ms) (any (part `T.isInfixOf`) ms)
      | (src, rule, part) <- wording ]
  , testGroup "accepted"
      [ testCase name (diagAt src @?= []) | (name, src) <- accepted ]
  , testGroup "`yield`: the keyword or a name"
      [ testCase (show form ++ (if collecting then " in a loop whose list is used" else " in a loop that is a statement")) $ do
          let src = (if collecting then "fn f(xs) {\n  let ys = (for (let x in xs) {)?\n    " <> form <> "\n  }\n  ys\n}\n"
                     else "fn f(xs) {\n  for (let x in xs) {\n    " <> form <> "\n  }\n}\n")
          (KSYield `elem` kindsOf (parseTree (parseModule src))) @?= want
          assertLossless src
      | (form, inLoop, inStatement) <- yieldForms, (collecting, want) <- [(True, inLoop), (False, inStatement)] ]
  , testGroup "`try`: the statement or the name of a function"
      [ testCase (show src) $ do
          length (filter (== KETry) (kindsOf (parseTree (parseModule src)))) @?= n
          diagAt src @?= []
          assertLossless src
      | (src, n) <- tryPlaces ]
  , testGroup "the loops whose list is used"
      [ testCase (show src) $ do
          length (filter (== KECollect) (kindsOf (parseTree (parseModule src)))) @?= n
          assertLossless src
      | (src, n) <- loopPlaces ]
  , testGroup "recovery: several errors in one run"
      [ testCase "one error per broken declaration, the rest is parsed" $
          diagAt "let a = f x\nlet b = 1\nlet c: Map k = 1\nfn g(y) = if (y) 1\nlet d = 2\n"
            @?= [("syntax/juxtaposition", 1, 11), ("syntax/type-juxtaposition", 3, 12), ("syntax/if-without-else", 4, 11)]
      , testCase "errors in separate statements of one block" $
          diagAt "let f = do {\n  g x\n  let a = 1\n  k y\n  z\n}\n"
            @?= [("syntax/juxtaposition", 2, 5), ("syntax/juxtaposition", 4, 5)]
      , testCase "one error per statement: later errors of the same statement are not reported" $
          diagAt "let a = [f x, g(1 2), 3]\nlet b = h y\n"
            @?= [("syntax/juxtaposition", 1, 12), ("syntax/juxtaposition", 2, 11)]
      , testCase "one mistake, one diagnostic" $ do
          -- a loop over `of` or `in`: nothing more about the generator
          diagAt "fn f(xs: [Int]): Int {\n  var total = 0\n  for (let x of xs) { total = total + x }\n  total\n}\n"
            @?= [("syntax/for-generator", 3, 14)]
          diagAt "fn f(xs: [Int]): Int {\n  for (let x of xs) { return x }\n  0\n}\n" @?= [("syntax/for-generator", 2, 14)]
          -- Haskell's layout: the lines below belong to the declaration
          diagAt "fn f(m: Maybe<Int>): Int = case m of\n  Just x -> x\n  Nothing -> 0\nlet b = g y\n"
            @?= [("syntax/haskell-syntax", 1, 28), ("syntax/juxtaposition", 4, 11)]
          diagAt "fn f(x) = y\n  where\n    y = x\n    z = y\nfn g(x) = x\n" @?= [("syntax/where-block", 2, 3)]
          -- a signature: the parser says it, the lexer's `::` is not repeated
          diagAt "f :: Int -> Int\nfn f(x) = x\n" @?= [("syntax/signature", 1, 1)]
          diagAt "fn f(x) {\n  y :: Int\n  let y = x\n  y\n}\n" @?= [("syntax/signature", 2, 3)]
          diagAt "let x = (a :: Int)\n" @?= [("lex/double-colon", 1, 12)]
          -- `i--` and `i++`
          diagAt "fn f(n: Int): Int {\n  var i = n\n  while (i > 0) { i-- }\n  i\n}\n" @?= [("lex/dash-operator", 3, 20)]
          diagAt "fn f(n: Int): Int {\n  var i = 0\n  while (i < n) { i++ }\n  i\n}\n" @?= [("syntax/expected-expression", 3, 23)]
          -- `i++` on a line of its own: the next line is a statement of its own and is not skipped
          diagAt "fn f(n: Int): Int {\n  var i = n\n  i++\n  g x\n  i\n}\n" @?= [("syntax/expected-expression", 3, 6), ("syntax/juxtaposition", 4, 5)]
          -- an assignment in a lambda, as the last statement of its block
          diagAt "fn f(xs: [Int]): Int {\n  var t = 0\n  mapM_(x => { t = t + x }, xs)\n  t\n}\n" @?= [("syntax/outer-variable", 3, 16)]
          diagAt "fn f(xs: [Int]): Int {\n  var t = 0\n  let g = x => { t = 1 }\n  t\n}\n" @?= [("syntax/outer-variable", 3, 18)]
          -- an assignment that is the last statement and nothing else is wrong with it
          diagAt "let f: Int = do {\n  var t = 0\n  t = 1\n}\n" @?= [("syntax/block-must-end-with-expression", 3, 3)]
      , testCase "lines that are not indented further are declarations of their own" $
          diagAt "let a = f x\nlet b = g y\n  + 1\nlet c = h z\n"
            @?= [("syntax/juxtaposition", 1, 11), ("syntax/juxtaposition", 2, 11), ("syntax/juxtaposition", 4, 11)]
      , testCase "an unclosed bracket ends at the closing brace of the block" $
          diagAt "let f = do {\n  h(1\n}\nlet b = g y\n"
            @?= [("lex/unclosed-bracket", 2, 4), ("syntax/juxtaposition", 4, 11)]
      ]
  ]
