-- |
-- Negative tests: for every targeted message of the lexer and the parser
-- (targeted messages, post-parse checks, unsupported constructs)
-- at least one input, with the rule identifier and the position
-- of the diagnostic.
module NegativeTests (negativeTests) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import TestUtil

-- (rule, line, column, source).  The diagnostic must be present; with
-- 'only', it must be the only one.
data Case = Case { cOnly :: Bool, cRule :: Text, cLine :: Int, cCol :: Int, cSrc :: Text }

only, among :: Text -> Int -> Int -> Text -> Case
only = Case True
among = Case False

cases :: [Case]
cases =
  [ -- lexer
    only "lex/dash-comment" 1 11 "let x = 1 -- c\n"
  , only "lex/dash-operator" 1 10 "let y = x--1\n"
  , only "lex/slash-operator" 1 11 "let r = a //~ 2\n"
  , only "lex/unterminated-comment" 2 1 "let x = 1\n/* abc\n"
  , only "lex/unterminated-string" 1 9 "let s = \"abc\n"
  , only "lex/unterminated-pragma" 1 1 "{-# INLINE f\n"
  , only "lex/unterminated-raw" 1 1 "[hs| foo\n"
  , among "lex/bad-backtick" 1 11 "let x = a ` b\n"
  , among "lex/unexpected-character" 1 11 "let x = 1 \SOH\n"
  , only "lex/reserved-identifier" 1 5 "let __arg1 = 1\n"
  , only "lex/unclosed-bracket" 1 10 "let x = f(1\n"
  , among "lex/unmatched-bracket" 1 10 "let x = 1)\n"
  , among "lex/gt-operator-in-type-args" 1 9 "x : F<a >= b>\n"
  , among "lex/char-in-type-args" 1 7 "x : T<'A','B'>\n"
  , only "lex/tab" 1 8 "let x =\t1\n"
    -- targeted messages
  , only "syntax/juxtaposition" 1 11 "let x = f y\n"
  , only "syntax/juxtaposition" 2 10 "fn f(x) {\n  return x\n}\n"
  , only "syntax/angle-in-expression" 1 10 "let x = f<Int>(y)\n"
  , only "syntax/angle-in-expression" 1 10 "let x = a<b\nlet y = 1\n"
  , only "syntax/if-without-else" 1 17 "let x = if (c) a\n"
  , only "syntax/record-update-haskell-style" 1 17 "let q = p { age = 2 }\n"
  , only "syntax/missing-let" 1 1 "x = 1\n"
  , only "syntax/missing-let" 2 5 "fn f() {\n  y = 2\n  y\n}\n"
  , only "syntax/record-colon" 1 18 "let p = Person { name: \"a\" }\n"
  , only "syntax/record-colon" 1 17 "let q = { ...p, age: 2 }\n"
  , only "syntax/object-literal" 1 20 "let p = { name: \"a\", age: 1 }\n"
  , only "syntax/object-literal" 1 9 "let p = { name: String }\n"
  , only "syntax/spread-with-constructor" 1 18 "let q = Person { ...p, age = 2 }\n"
  , only "syntax/spread-not-first" 1 13 "let q = { a = 1, ...p }\n"
  , only "syntax/spread-not-first" 1 17 "let q = { ...a, ...b }\n"
  , only "syntax/empty-record-update" 1 9 "let q = { ...p }\n"
  , only "syntax/empty-record-update" 1 9 "let q = { ... }\n"
  , only "syntax/spread-constructor-source" 1 14 "let q = { ...Config, port = 80 }\n"
  , only "syntax/trailing-spread" 1 14 "let q = f(k) { ...s, n = 1 }\n"
  , only "syntax/body-spread" 1 9 "fn f(s) { ...s, n = 1 }\n"
  , only "syntax/trailing-block-not-last" 1 19 "let q = f(a) { x }.y\n"
  , only "syntax/trailing-block-not-last" 1 20 "let q = f(a) { x } { y }\n"
  , only "syntax/suffix-after-record" 1 20 "let q = C { x = 1 }.x\n"
  , only "syntax/placeholder-trailing-block" 1 11 "let q = f(_, x) { y }\n"
  , only "syntax/trailing-mdo" 1 17 "let q = forever mdo { a }\n"
  , only "syntax/brace-on-new-line" 2 1 "fn f(x)\n{\n  x\n}\n"
  , only "syntax/brace-on-new-line" 3 3 "fn f(x) {\n  when(c)\n  {\n    x\n  }\n}\n"
  , only "syntax/brace-on-new-line" 2 1 "class C<a>\n{\n}\n"
  , only "syntax/missing-comma-or-operator" 3 3 "let x = [\n  a\n  b\n]\n"
  , only "syntax/missing-comma-or-operator" 3 3 "let x = f(\n  a\n  (b)\n)\n"
  , only "syntax/else-without-if" 3 3 "fn f(c) {\n  when(c) { a }\n  else { b }\n}\n"
  , only "syntax/block-after-constructor" 1 16 "let x = Just { a; b }\n"
  , only "syntax/empty-data-shorthand" 1 8 "data T {}\n"
  , only "syntax/gadt-old-syntax" 1 10 "data T { Con : Int }\n"
  , only "syntax/prefix-minus-after-operand" 1 11 "let x = a -b\n"
  , only "syntax/prefix-minus-after-operand" 3 3 "let x = (a\n  + c\n  -b)\n"
  , only "syntax/loose-minus-operand" 1 9 "let x = - y\n"
  , only "syntax/tight-minus-operand" 1 15 "let x = if (c)-1 else 1\n"
  , only "syntax/stray-bind-arrow" 1 11 "let x = a <-1\n"
  , only "syntax/operator-spacing" 1 11 "let x = a !b\n"
  , only "syntax/operator-spacing" 1 7 "x : a ~Int\n"
  , only "syntax/operator-spacing" 1 11 "let x = f .g\n"
  , only "syntax/reserved-type-variable" 1 5 "f : family -> Int\n"
  , only "syntax/star-kind" 1 10 "x : Proxy<*>\n"
  , only "syntax/unclosed-type-args" 1 8 "x : Map<k, v\nlet y = 1\n"
  , only "syntax/fat-arrow-in-alt" 1 23 "let x = match (e) { p => 1 }\n"
  , only "syntax/thin-arrow-lambda" 1 12 "let f = (x -> x)\n"
  , only "syntax/thin-arrow-lambda" 1 11 "let f = x -> x\n"
  , only "syntax/partial-annotation" 1 14 "fn f(x: Int, y): Int = x\n"
  , only "syntax/partial-annotation" 1 4 "fn f(x: Int) = x\n"
  , only "syntax/newline-before-context-keyword" 2 3 "import Data.Map\n  as M\n"
  , only "syntax/newline-before-context-keyword" 2 3 "import Data.Map\n  hiding (x)\n"
  , only "syntax/newline-before-context-keyword" 2 3 "import Data.Map\n  (lookup)\n"
  , only "syntax/newline-before-context-keyword" 2 3 "module M\n  (x)\nlet x = 1\n"
  , only "syntax/newline-before-context-keyword" 2 3 "newtype T = T(Int) deriving (Show)\n  via Int\n"
  , only "syntax/newline-before-context-keyword" 1 17 "import qualified\n  Data.Map\n"
  , among "syntax/newline-before-context-keyword" 1 13 "f : forall a\n  b. a\n"
  , only "syntax/standalone-deriving" 1 1 "deriving instance Show<T>\n"
  , only "syntax/duplicate-let" 3 7 "fn f() {\n  let x = 1\n  let x = x + 1\n  x\n}\n"
  , only "syntax/duplicate-let" 2 5 "let a = 1\nlet a = 2\n"
  , only "syntax/duplicate-let" 2 10 "let (a, b) = p\nlet Just(a) = q\n"
  , only "syntax/block-must-end-with-expression" 3 1 "fn f() {\n  let x = 1\n}\n"
  , only "syntax/block-must-end-with-expression" 1 10 "let x = {}\n"
    -- post-parse checks and plain syntax errors
  , only "syntax/expected-expression" 1 8 "let x =\n"
  , only "syntax/expected-pattern" 1 5 "let = 1\n"
  , only "syntax/expected-type" 1 4 "x :\n"
  , only "syntax/expected-declaration" 1 1 "+ 1\n"
  , only "syntax/expected-field-name" 1 10 "let x = a.1\n"
  , only "syntax/expected-constructor" 1 10 "data T = a\n"
  , only "syntax/unexpected-token" 1 12 "let x = (1 = 2)\n"
  , only "syntax/glued-operator" 1 7 "let x =-1\n"
  , only "syntax/annotation-needs-parens" 1 11 "let x = y : Int\n"
  , only "syntax/lambda-params" 1 20 "let f = (x, y) + 1 => x\n"
  , only "syntax/condition-needs-parens" 1 15 "let x = match e { p -> a }\n"
  , only "syntax/condition-needs-parens" 1 12 "let x = if c a else b\n"
  , only "syntax/type-juxtaposition" 1 9 "x : Map k v\n"
  , only "syntax/pattern-juxtaposition" 1 11 "fn f(Just x) = x\n"
  , only "syntax/pattern-type-application" 1 21 "let v = match (e) { C@Int -> 1 }\n"
  , only "syntax/constructor-juxtaposition" 1 15 "data T = Node Int Int\n"
  , only "syntax/fn-constructor-name" 1 4 "fn Foo(x) = x\n"
  , only "syntax/newtype-shorthand-fields" 1 11 "newtype T { a: Int, b: Int }\n"
  , only "syntax/shorthand-infix-head" 1 6 "data a :+: b { l: a }\n"
  , only "syntax/declaration-head" 1 8 "data T<Int> = A\n"
  , only "syntax/where-constraints-without-return-type" 1 9 "fn f(x) where Show<a> = x\n"
  , only "syntax/import-after-declaration" 2 1 "let x = 1\nimport Data.Map\n"
  , only "syntax/misplaced-module-header" 2 1 "let x = 1\nmodule M\n"
  , only "syntax/no-lexical-negation" 1 1 "{-# LANGUAGE NoLexicalNegation #-}\nlet x = 1\n"
  , only "syntax/bind-outside-block" 1 7 "let x <- e\n"
  , only "syntax/declaration-in-block" 2 3 "fn f() {\n  data T = A\n  x\n}\n"
  , only "syntax/update-wildcard" 1 17 "let q = { ...p, .. }\n"
  , only "syntax/equals-in-alt" 1 27 "let x = match (e) { p | c = 1 }\n"
  , only "syntax/kind-signature-body" 1 15 "data T : Type = A\n"
  , only "syntax/kind-signature-body" 1 15 "data T : Type { x: Int }\n"
  , only "syntax/kind-signature-body" 1 18 "newtype T : Type = A(Int)\n"
  , only "syntax/kind-signature-head" 1 6 "type T<a> : Type\n"
  , only "syntax/newtype-constructors" 1 17 "newtype N where { A : Int -> N; B : Int -> N }\n"
  , only "syntax/newtype-constructors" 1 17 "newtype N where { A, B : Int -> N }\n"
  , only "syntax/newtype-constructors" 1 17 "newtype N where { }\n"
  , only "syntax/newtype-constructors" 1 31 "newtype instance F<Int> where { A : Int -> F<Int>; B : Int -> F<Int> }\n"
  , only "syntax/expected-gadt-constructor" 1 16 "data T where { fn f() = 1 }\n"
  , only "syntax/expected-gadt-constructor" 2 3 "data T where {\n  x : Int\n}\n"
  , only "syntax/instance-shorthand" 1 22 "data instance T<Int> { x: Int }\n"
  , only "syntax/instance-shorthand" 2 15 "instance C<Int> {\n  data D<Int> { x: Int }\n}\n"
  , only "syntax/declaration-head" 1 15 "type family F<Int>\n"
  , only "syntax/declaration-head" 1 15 "data family F<[a]> : Type\n"
  , only "syntax/role-name" 1 13 "type role T nominl\n"
  , only "syntax/deriving-with-body" 1 27 "instance deriving Show<T> { }\n"
  , only "syntax/pattern-juxtaposition" 1 11 "pattern P x = x\n"
  , only "syntax/pattern-where" 1 18 "pattern P(x) = x where { fn P(x) = x }\n"
  , only "syntax/pattern-where" 1 27 "pattern P(x) <- x where { let y = 1 }\n"
  , only "syntax/pattern-builder-annotation" 1 27 "pattern P(x) <- x where { fn P(x: Int): Int = x }\n"
  , only "syntax/fn-constructor-name" 1 4 "fn P(x) = x\n"
  , only "syntax/default-signature" 2 3 "class C<a> {\n  default (Int)\n}\n"
  , only "syntax/declaration-in-block" 2 3 "fn f() {\n  pattern P = 1\n  2\n}\n"
  , only "syntax/declaration-in-block" 2 3 "fn f() {\n  foreign import ccall \"sin\" s : Double -> Double\n  2\n}\n"
  , only "syntax/declaration-in-block" 2 3 "fn f() {\n  default (Int)\n  2\n}\n"
    -- constructs of an extension that the file does not switch on
  , only "syntax/extension-off" 1 9 "let x = 'f\n"
  , only "syntax/extension-off" 1 9 "let x = $(mk)\n"
  , only "syntax/extension-off" 1 1 "$(deriveAll)\n"
  , only "syntax/extension-off" 1 9 "let x = [| f(x) |]\n"
  , only "syntax/extension-off" 1 9 "let x = [sql|select 1|]\n"
  , only "syntax/extension-off" 1 9 "let x = [t|Int|]\n"
  , only "syntax/expected-type" 1 5 "x : ''Maybe\n"
  , only "syntax/expected-type" 1 11 "x : Proxy<''Maybe>\n"
  , only "syntax/extension-off" 1 9 "let x = ?y + 1\n"
  , only "syntax/extension-off" 1 6 "f : (?x : Int) => Int\n"
  , only "syntax/extension-off" 2 7 "fn f() {\n  let ?x = 1\n  g()\n}\n"
  , only "syntax/extension-off" 1 11 "let x = f(#name)\n"
    -- the same constructs with the extension on, used wrongly
  , only "lex/tight-label" 2 10 "{-# LANGUAGE OverloadedLabels #-}\nlet x = a#b\n"
  , only "syntax/prefix-after-operand" 2 11 "{-# LANGUAGE OverloadedLabels #-}\nlet x = a #b\n"
  , only "lex/tight-implicit-param" 2 10 "{-# LANGUAGE ImplicitParams #-}\nlet x = a?b\n"
  , only "syntax/prefix-after-operand" 2 11 "{-# LANGUAGE ImplicitParams #-}\nlet x = a ?b\n"
  , only "syntax/implicit-param-binding" 2 5 "{-# LANGUAGE ImplicitParams #-}\nlet ?x = 1\n"
  , only "syntax/prefix-after-operand" 2 11 "{-# LANGUAGE TemplateHaskell #-}\nlet x = f $y\n"
  , only "syntax/splice-form" 2 10 "{-# LANGUAGE TemplateHaskell #-}\nlet x = $[y]\n"
  , only "syntax/bare-splice" 2 1 "{-# LANGUAGE TemplateHaskell #-}\nmakeLenses(''T)\n"
  , only "syntax/name-quote" 2 9 "{-# LANGUAGE TemplateHaskell #-}\nlet x = ' f\n"
  , only "syntax/extension-off" 2 9 "{-# LANGUAGE TemplateHaskellQuotes #-}\nlet x = $(y)\n"
  , only "syntax/extension-off" 2 22 "{-# LANGUAGE TemplateHaskellQuotes #-}\nlet x = [| $(y) |] + $z\n"
  , only "syntax/juxtaposition" 2 14 "{-# LANGUAGE TemplateHaskell #-}\nlet x = [| f y |]\n"
  , only "syntax/missing-let" 2 13 "{-# LANGUAGE TemplateHaskell #-}\nlet x = [d| f = 1 |]\n"
  , only "lex/unclosed-bracket" 2 9 "{-# LANGUAGE TemplateHaskell #-}\nlet x = [| f(y)\n"
  , among "lex/unmatched-bracket" 2 11 "{-# LANGUAGE TemplateHaskell #-}\nlet x = y |]\n"
  , only "lex/unterminated-quasi-quote" 2 9 "{-# LANGUAGE QuasiQuotes #-}\nlet x = [sql|select 1\n"
  , only "lex/after-magic-hash" 2 11 "{-# LANGUAGE MagicHash #-}\nlet x = y#-1\n"
  , only "lex/after-magic-hash" 2 11 "{-# LANGUAGE MagicHash #-}\nlet x = p#.f\n"
  , among "lex/unclosed-bracket" 2 9 "{-# LANGUAGE UnboxedTuples #-}\nlet x = (# a, b)\n"
  , only "syntax/operator-spacing" 2 11 "{-# LANGUAGE LinearTypes #-}\nlet x = 1 %2\n"
  , only "syntax/unexpected-token" 2 10 "{-# LANGUAGE LinearTypes #-}\nf : a %1 b\n"
  , only "lex/extension-keyword" 2 9 "{-# LANGUAGE Arrows #-}\nlet x = proc\n"
  , only "lex/extension-keyword" 2 11 "{-# LANGUAGE Arrows #-}\nlet x = f -< y\n"
  , only "lex/extension-keyword" 2 5 "{-# LANGUAGE StaticPointers #-}\nlet static = 1\n"
  , only "lex/extension-keyword" 2 9 "{-# LANGUAGE TransformListComp #-}\nlet x = by\n"
  , only "cpp/directive-position" 3 1 "{-# LANGUAGE CPP #-}\nlet x = (1 +\n#if X\n  2)\n"
  , only "lex/unterminated-string" 2 9 "{-# LANGUAGE MultilineStrings #-}\nlet x = \"\"\"abc\n"
    -- Haskell notation that curly leaves out, each with a message of its own
  , only "syntax/import-qualified-post" 1 18 "import Data.List qualified as L\n"
  , only "syntax/import-qualified-post" 1 18 "import Data.List qualified\n"
    -- `import M as N` is qualified, so a list after it would be ambiguous
  , only "syntax/import-alias-list" 1 22 "import Data.Map as M (lookup)\n"
  , only "syntax/import-alias-list" 1 22 "import Data.Map as M hiding (lookup)\n"
  , only "syntax/infix-definition" 1 6 "fn a <+> b = a + b\n"
  , only "syntax/infix-definition" 1 6 "fn a `plus` b = a + b\n"
  , only "syntax/infix-definition" 1 3 "a <+> b = a + b\n"
  , only "syntax/infix-definition" 1 29 "fn f(x) = x <+> x where { a <+> b = a + b }\n"
  , only "syntax/infix-definition" 1 16 "fn f() { let x `plus` y = x + y; 1 `plus` 2 }\n"
  , only "syntax/infix-definition" 1 8 "fn f(a `plus` b) = a\n"
  , only "syntax/operator-in-pattern" 1 16 "fn f() { let x <+> y = x + y; 1 <+> 2 }\n"
  , only "syntax/operator-binding" 1 6 "let (<+>) = (+)\n"
  , only "syntax/n-plus-k-pattern" 1 8 "fn f(n + 1) = n\n"
  , only "syntax/or-pattern" 1 25 "fn f(x) = match (x) { (1; 2) -> 0; _ -> 1 }\n"
  , only "syntax/operator-constructor-prefix" 1 7 "fn f((:%) { l = a }) = a\n"
  , only "syntax/operator-constructor-prefix" 1 7 "fn f((:%)(a, b)) = a\n"
  , among "syntax/operator-constructor-record" 1 10 "let x = (:+:) { l = 1 }\n"
  , only "syntax/datatype-context" 1 12 "data Eq<a> => T<a> = T(a)\n"
  , only "syntax/datatype-context" 1 15 "newtype Eq<a> => T<a> = T(a)\n"
  , only "syntax/declaration-head-pragma" 1 6 "data {-# CTYPE \"foo\" #-} T = T\n"
  , only "syntax/type-data" 1 6 "type data U = A | B\n"
  , only "syntax/pattern-infix-head" 1 9 "pattern x :> y = (x, y)\n"
  , only "syntax/named-default" 1 9 "default Num (Int)\n"
  , only "syntax/module-where" 1 10 "module M where\nlet x = 1\n"
  , only "syntax/body-where" 1 12 "class C<a> where { f : a }\n"
  , only "syntax/body-where" 1 17 "instance C<Int> where { let f = 1 }\n"
  , only "syntax/qualified-mdo" 1 10 "fn f() = M.mdo { pure(1) }\n"
  , only "syntax/nested-field-update" 1 20 "fn u(a) = { ...a, b.n = 2 }\n"
  , only "syntax/quoted-label" 2 9 "{-# LANGUAGE OverloadedLabels #-}\nlet x = #\"a b\"\n"
  , only "syntax/linear-let" 2 15 "{-# LANGUAGE LinearTypes #-}\nfn f(y) { let %1 x = y; x }\n"
  , only "syntax/type-application-spacing" 1 11 "let x = f @Int\n"
  , only "syntax/haskell-syntax" 1 9 "let f = \\x -> x\n"
  , only "syntax/haskell-syntax" 1 9 "let f = \\case { 1 -> 2 }\n"
  , only "syntax/haskell-syntax" 1 11 "fn f(x) = case x of { 1 -> 2 }\n"
  , only "syntax/haskell-syntax" 1 10 "fn f() = do { pure(1) }\n"
  , only "syntax/haskell-syntax" 1 9 "let x = let y = 1 in y\n"
  , only "syntax/haskell-syntax" 1 12 "fn f() = g(type Int)\n"
  , only "syntax/haskell-syntax" 2 27 "{-# LANGUAGE TransformListComp #-}\nlet x = [a | let a <- xs, then reverse]\n"
  , among "lex/unicode-syntax" 2 14 "{-# LANGUAGE UnicodeSyntax #-}\nf : Int -> a \8594 a\n"
  , among "lex/unicode-syntax" 2 5 "{-# LANGUAGE UnicodeSyntax #-}\nf : \8704 a. a -> a\n"
  , only "syntax/star-kind" 1 21 "type T = Proxy<(a : *)>\n"
  , only "syntax/star-kind" 1 13 "p : Proxy<3 * 4>\n"
  ]

-- Inputs that look like the cases above and are accepted.
accepted :: [(String, Text)]
accepted =
  [ ("a Unicode operator without UnicodeSyntax", "fn (\8853)(a, b) = a + b\nlet y = 1 \8853 2\n")
  , ("an arrow-shaped operator without UnicodeSyntax", "let y = a \8594 b\n")
  , ("a Unicode operator with UnicodeSyntax", "{-# LANGUAGE UnicodeSyntax #-}\nlet y = 1 \8853 2\n")
  , ("the type operator * under NoStarIsType", "{-# LANGUAGE NoStarIsType #-}\np : Proxy<3 * 4>\n")
  , ("a prefix operator in a declaration head", "data (:*:)<a, b> = a :*: b\ntype (<~)<a, b> = b -> a\nclass (<:)<a, b> { up : a -> b }\n")
  , ("a constructor in backticks between patterns", "fn f(a `Cons` b) = a\n")
  , ("a negative literal at the start of a parenthesised pattern", "fn h((-1, [-2, -3])) = 1\nfn g((-1)) = 1\n")
  , ("a qualified name that ends in mdo", "let x = M.mdo(1)\n")
  , ("a where clause after a class body is not confused with a body", "fn f(x) = y where { let y = x }\n")
  ]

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
  , testGroup "accepted"
      [ testCase name (diagAt src @?= []) | (name, src) <- accepted ]
  , testGroup "recovery: several errors in one run"
      [ testCase "one error per broken declaration, the rest is parsed" $
          diagAt "let a = f x\nlet b = 1\nx : Map k\nfn g(y) = if (y) 1\nlet c = 2\n"
            @?= [("syntax/juxtaposition", 1, 11), ("syntax/type-juxtaposition", 3, 9), ("syntax/if-without-else", 4, 19)]
      , testCase "errors in separate statements of one block" $
          diagAt "fn f() {\n  g x\n  let a = 1\n  k y\n  z\n}\n"
            @?= [("syntax/juxtaposition", 2, 5), ("syntax/juxtaposition", 4, 5)]
      , testCase "one error per statement: later errors of the same statement are not reported" $
          diagAt "let a = [f x, g(1 2), 3]\nlet b = h y\n"
            @?= [("syntax/juxtaposition", 1, 12), ("syntax/juxtaposition", 2, 11)]
      , testCase "an unclosed bracket ends at the closing brace of the block" $
          diagAt "fn f() {\n  h(1\n}\nlet b = g y\n"
            @?= [("lex/unclosed-bracket", 2, 4), ("syntax/juxtaposition", 4, 11)]
      ]
  ]
