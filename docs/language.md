# The curly language

curly is a small language with braces that compiles to GHC Haskell. A
`.curly` file is translated, one file at a time and without type information,
to a Haskell module; everything after that (name resolution, operator fixity,
type checking, code generation) is GHC's work. The semantics are Haskell's:
evaluation is lazy, functions are pure, effects are in the types. There is no
runtime library.

This guide describes the whole language. It assumes that you can read a
little Haskell, and shows the Haskell that a construct becomes where that
helps; the [tutorial](tutorial/en.md) is the place to start without it. The
command line tools, the build integration, the editor support and the
diagnostics are described in [tooling.md](tooling.md).

A block marked `curly` is a complete source file. The Haskell block after it
shows the translation as `curly-tools to-hs --pretty` prints it, without the
file header and the [helper functions](#control-flow).

## At a glance

| curly | Haskell |
|---|---|
| `f(a, b)` | `f a b` |
| `x => x + 1`, `(x, y) => x + y` | `\x -> x + 1`, `\x y -> x + y` |
| `fn add(x: Int, y: Int): Int = x + y` | `add :: Int -> Int -> Int; add x y = x + y` |
| `(Int, String) -> Bool` | `Int -> String -> Bool` |
| `Map<k, [v]>` | `Map k [v]` |
| `do { s1; s2; e }`, `fn f(x) { s1; s2; e }` | `do { s1; s2; e }`, `f x = do { s1; s2; e }` |
| `let x = e?`, `let x = e` (statements) | `x <- e`, `let { x = e }` |
| `f(g?)` (a statement) | `do { x <- g; f x }` |
| `match (e) { p -> a }` | `case e of { p -> a }` |
| `if (c) a else b` | `if c then a else b` |
| `data T deriving Show { A(Int), B }` | `data T = A Int \| B deriving stock (Show)` |
| `{ ...p, age = 2 }` | `p { age = 2 }` |
| `[x, ...xs]` | `x : xs` |
| `xs \|> map(f) \|> sum` | `sum (map f xs)` |
| `"hi ${name}"` | `"hi " <> name` |
| `"n = #{n}"` | `"n = " <> show n` |
| `a != b` | `a /= b` |
| `return`, `for`, `while`, `break`, `continue`, `var` | expressions, see [Control flow](#control-flow) |
| `let ys = for (let x in xs) { if (p(x)) { yield f(x) } }` | `ys = [f x \| x <- xs, p x]`, written as a fold, see [Loops that give a list](#loops-that-give-a-list) |
| `try { a } catch (e: T) { b } finally { c }` (in `IO`) | `` (a `catch` \(e :: T) -> b) `finally` c ``, see [`try`](#try) |

## One dialect

Every curly file is compiled with the same language extensions. There are no
`LANGUAGE` pragmas (`syntax/language-pragma`), and the `default-extensions`
of a package do not reach curly files. The header of a generated file says
which ones they are: `GHC2021` with `LambdaCase`, `GADTs`, `TypeFamilies`,
`DataKinds`, `DerivingStrategies`, `DerivingVia`, `OverloadedRecordDot`,
`DuplicateRecordFields` and a few more. GHC 9.4 or newer is needed.

A project has one choice, in the file `curly.toml` next to its sources or in
a directory above them:

```toml
overloaded-strings = true
```

A string literal is a `String` without it. With it a literal has the type
`IsString a => a`, so it can be a `Text`, and `Text` is among the types GHC
picks where nothing else decides. A string whose insertions are all `#{…}`
takes its type from its place in the same way; one with a `${…}` has the
type of what is inserted as well.

A file can start with `{-# OPTIONS_GHC ... #-}` pragmas. They are the only
pragmas of the language; what Haskell writes as a pragma on a declaration is
an [attribute](#attributes).

Haskell that curly has no notation for goes into an ordinary `.hs` module of
the same package. The two kinds of modules import each other freely.

## Modules

```curly
module Data.Queue

import Data.List { sortBy, nub }
import Data.Map.Strict as Map { Map }
import Data.Set as Set
import Prelude hiding { lookup }

export data Queue<a> { front: [a], back: [a] }
```

- The header is `module M`. A file without one is the module `Main`. The
  rest of the file is the module; there is no `where`.
- `import M` brings all names of `M` into scope, `import M { a, T(..) }` only
  those listed, and `import M hiding { a }` all but those.
- `import M as N` makes the names available as `N.x` and in no other way.
  A list after the alias adds names that can also be used without it:
  `import Data.Map.Strict as Map { Map }` gives `Map` and `Map.insert`.
  That line is two imports in Haskell, `import Data.Map.Strict (Map)` and
  `import qualified Data.Map.Strict as Map`. If nothing in the file uses the
  alias, GHC's `-Wunused-imports` reports the second of them, at the import:
  `The qualified import of ‘Data.Map.Strict’ is redundant`. The import is
  then written without `as Map`.
- Imports come before the other declarations.
- An operator is written in parentheses in a list: `import Data.Function { (&) }`.
  An operator of types has `type` in front:
  `import GHC.TypeLits { type (+) }`.

### Exports

A declaration is visible to other modules if `export` stands in front of it:

```curly
module Shapes

import Data.Char { toUpper }
export import Data.List.NonEmpty { NonEmpty(..) }

/// A shape with its constructors.
export data Shape { Circle(Double), Square(Double) }

/// Only the name of the type is visible.
export opaque data Token { Token(Int) }

export fn token(n: Int): Token = Token(n)

fn shout(s: String): String = map(toUpper, s)

let version = "1"

export { version }
```

```haskell
module Shapes (Data.List.NonEmpty.NonEmpty (..), Shapes.Shape (..), Shapes.Token, Shapes.token, version) where

import Data.Char (toUpper)
import Data.List.NonEmpty (NonEmpty (..))

-- | A shape with its constructors.
data Shape = Circle Double | Square Double

-- | Only the name of the type is visible.
data Token = Token Int

token :: Int -> Token
token n = Token n

shout :: String -> String
shout s = map toUpper s

version = "1"
```

| | |
|---|---|
| `export fn`, `export let` | the function or the names |
| `export data`, `export newtype` | the type with all its constructors and fields |
| `export opaque data`, `export opaque newtype` | the type without its constructors |
| `export class`, `export type` | the class with its methods, the type |
| `export import M`, `export import M { a }` | what the import brings into scope |
| `export { a, T(..) }` | names that are declared or imported elsewhere in the file |
| `export module M` (as the header) | every declaration of the file |

A module in which nothing is exported gets the lint warning `no-exports`,
except `Main`. Instances are always exported.

## Comments

| curly | Haskell | |
|---|---|---|
| `// text`, `/* text */` | (dropped) | comments; `/* */` nests |
| `/// text` | `-- \| text` | documentation of the declaration that follows; consecutive lines form one comment |

Documentation comments are copied to the generated file, so Haddock works.
They can stand in front of a declaration, a constructor, a field, a member of
a class and a parameter of a function. `/// * Title` between two declarations
is a section heading of the export list.

- A run of two or more `/` starts a comment, and exactly `///` is
  documentation. A symbol sequence such as `//=` is an error
  (`lex/slash-operator`): leave a space after `//`.
- `//` in the middle of an operator does not count: `<//>` is an operator.
- An operator of a library that is named `//`, such as the one of
  `Data.Array`, is written between backticks, `` arr `//` updates ``, also in
  parentheses and in an import list, `` import Data.Array { (`//`) } ``; or
  with the name of its module, `arr A.// updates`. A bare `arr // updates`
  is `arr` and a comment, and `(//)` is an error that says so
  (`lex/slash-operator`).
- There are no other comment forms: `{- … -}` (`syntax/haskell-syntax`) and
  `# text` at the start of a line or behind a statement
  (`syntax/hash-comment`) are errors that name `//`.
- `--` is not a comment but an error (`lex/dash-comment`), because GHC would
  read it as one. Write `a - -b`.

## Names and literals

Variables, functions and type variables start with a lower case letter or
`_`; constructors, types, classes and modules with an upper case letter. `x'`
is a name. `M.x` is a qualified name.

The keywords are

```text
case class data default deriving do else fn foreign forall if import in infix infixl infixr
instance let match module newtype of return then type where while
```

Some of them (`case`, `of`, `then`) have no use in curly and are
reserved because Haskell reserves them. `as`, `break`, `catch`, `continue`,
`export`, `family`, `finally`, `for`, `hiding`, `opaque`, `pattern`, `stock`, `try`,
`var`, `via`, `yield` and the like are special only in their own places and
are ordinary names elsewhere: `for` in front of `(let … in …)`, `yield` in
front of a value in the body of a loop whose list is used, `try` in front of
a block that a `catch` or a `finally` follows on the line of its `}`. A
function called `for`, `yield` or `try` is called like any other,
`for(xs, f)`, `yield(x)`, `try(action)`.

A Haskell name that is a keyword of curly but not of Haskell goes between
backticks: `` `match`(re, s) ``, `` import Text.Regex { `match` } ``.
Names that start with `curly'` or `Curly'`, and the module alias `Curly`,
belong to the translator (`lex/reserved-identifier`).

Numbers and characters are Haskell's: `42`, `0xff`, `0b101`, `1_000_000`,
`1.5e3`, `'a'`, `'\n'`.

### Strings

A string is written between double quotes, with Haskell's escapes. `${e}`
inserts a string, and `#{e}` shows a value:

```curly
import Data.Text as T

fn greet(name: String, n: Int): String =
  "hello ${name}, you are number #{n + 1}"

let price = "it costs \${price}, or $5"

let tag = "\#{id} is number #1"

fn usage(prog: String): String = """
  usage: ${prog} [--verbose] FILE
    the file is "read" once
  """
```

```haskell
import qualified Data.Text as T

greet :: String -> Int -> String
greet name n =
  ("hello " Curly.<> name Curly.<> ", you are number " Curly.<> curly'show (n + 1))

price = "it costs ${price}, or $5"

tag = "#{id} is number #1"

usage :: String -> String
usage prog = ("usage: " Curly.<>
    prog Curly.<> " [--verbose] FILE\n  the file is \"read\" once")
```

- `${e}` puts the expression into the string as it is. It is joined with
  `<>` and has to have the type of the string; there is no conversion.
- `#{e}` puts the text `show(e)` into the string. `curly'show(e)` is
  `fromString(show(e))`: the string can be a `String` and, with
  `overloaded-strings`, a `Text`, a `ByteString`, a `Builder` or another
  type of strings. A `ByteString` keeps the low 8 bits of every character;
  what a derived `Show` writes is ASCII.
  An expression with a field access in it is named first,
  `(let { curly'sh1 = p.name } in curly'show curly'sh1)`, so that GHC knows
  the type of the field when it looks at the `show`.
- `#{e}` is `show(e)` and nothing else. The `Double` 0.01 is shown as
  `1.0e-2` and `0.1 + 0.2` as `0.30000000000000004`, a record as
  `Order {item = "tea"}`, and a string inside a structure with its quotes:
  `#{Just(name)}` is `Just "Ada"`.
- A string or a `Char` in `#{…}`, and with `overloaded-strings` a `Text`, is
  an error, and its message names `${…}`: `show` would put quotes around
  it. That is nearly always a slip for `${…}`, or a value that was an `Int`
  when `"user #{id}"` was written and is a `String` now, and without the
  error the quotes would turn up in the output unnoticed. If the quotes are
  wanted write `${show(name)}`. GHC reports this,
  from the type the value has where the string stands, and one such place
  of a file at a time. A value whose type is a type variable there, as `x`
  in `fn label<a>(x: a): String where Show<a> = "<#{x}>"`, is shown
  whatever it is, with the quotes if it is a string; so is a lazy `Text`,
  a `ByteString` and a `newtype` around a string. `curly check` warns about
  the places it can see without the types (`lint/show-insert-string`).
- A value whose type nothing gives, as in `#{[]}` or `#{Nothing}`, is
  ambiguous for GHC: write the type, `#{(xs : [Int])}`.
- There are no formats: `${x:5.2f}` and `#{x:5.2f}` are errors
  (`syntax/interpolation-format`). Format the value with a function,
  `${showFFloat(Just(2), x, "")}` from `Numeric` or
  `${printf("%5.2f", x)}` from `Text.Printf`; `printf` checks its format
  when the program runs, not when it is compiled. An expression with its
  type needs its parentheses here too, `${(e : T)}`.
- `$` and `#` alone are ordinary characters. `\$` and `\#` are the two
  characters as well and are needed only in front of a `{`.
- A string between `"""` goes over several lines. The line break after the
  opening quotes and the one before the closing quotes do not belong to it,
  and neither does the indentation that all lines have in common. These are
  the rules of GHC's `MultilineStrings`. A `\` at the end of a line starts
  a gap, as in Haskell: the line break and the spaces up to the next `\`
  are left out, and without that second `\` it is an error
  (`lex/string-gap`). A backslash itself is `\\`.
- A string with `${}` or `#{}` is not a pattern.

## Functions

```curly
fn add(x: Int, y: Int): Int = x + y

fn greet(name: String): IO<Unit> {
  putStrLn("hi " ++ name)
  putStrLn("bye")
}

fn lookupOr<k, v>(def: v, key: k, entries: [(k, v)]): v where Eq<k> =
  match (lookup(key, entries)) {
    Just(v) -> v
    Nothing -> def
  }

let main: IO<Unit> = greet("ann")

let tau: Double = 6.283185307179586
let (one, two) = (1, 2)
```

```haskell
add :: Int -> Int -> Int
add x y = x + y

greet :: String -> IO ()
greet name = do
  putStrLn ("hi " ++ name)
  putStrLn "bye"

lookupOr :: forall k v. Eq k => v -> k -> [(k, v)] -> v
lookupOr def key entries =
  case (lookup key entries) of
    Just v -> v
    Nothing -> def

main :: IO ()
main = greet "ann"

tau :: Double
tau = 6.283185307179586
(one, two) = (1, 2)
```

- The body is `= expression` or a [block](#blocks). A function is defined
  once; cases are told apart with `match` in its body. The order of the
  definitions in a file does not matter.
- `fn` defines a function and has at least one parameter
  (`syntax/no-parameters`). Everything else is a value and is defined with
  `let`, an action too: `let main: IO<Unit> = do { … }`, with a
  [block as a value](#a-block-as-a-value) where it has several statements.
- Types are optional. A function with a result type is annotated completely:
  all parameters and the result (`syntax/partial-annotation`). Without a
  result type, some of the parameters can be annotated.
- `<a, b>` after the name binds type variables; an entry is `a` or
  `a: kind`. They are in scope in the body. Without the list, type variables
  are bound implicitly.
- Constraints follow the result type: `where C1, C2`.
- `let` defines a value, or takes one apart with a pattern. `let !x = e`
  evaluates it first. The value can be a lambda:
  `let twice: Int -> Int = x => x * 2` is the function
  `fn twice(x: Int): Int = x * 2`, and constraints stand behind its type in
  the same way, `let zero: a where Num<a> = 0`.
- A tuple of names takes the type of the tuple behind it,
  `let (lo, hi): (Int, Bool) = bounds`, and not a type for each part inside
  it. At the top level each name then has a signature of its own, `lo :: Int`
  and `hi :: Bool`, which is what GHC's `-Wmissing-signatures` asks for.

An operator is a function with its name in parentheses. Its precedence is a
fixity declaration, as in Haskell:

```curly
infixl 6 <+>

fn (<+>)(a: (Int, Int), b: (Int, Int)): (Int, Int) =
  (fst(a) + fst(b), snd(a) + snd(b))
```

### Calls

Functions are Haskell's curried functions. `f(a, b)` applies `f` to two
arguments, and giving fewer arguments than a function has parameters yields a
function of the rest.

| curly | Haskell | |
|---|---|---|
| `f(a, b)` | `f a b` | |
| `map(f)` | `map f` | partial application |
| `f((a, b))` | `f (a, b)` | one argument that is a pair |
| `f(g(x))` | `f (g x)` | |
| `f(Unit)` | `f ()` | the argument is the [unit value](#the-unit-type) |
| `read<Int>(s)`, `maxBound<Word>` | `read @Int s`, `maxBound @Word` | type arguments |

- `f x` is an error (`syntax/juxtaposition`).
- A call has at least one argument: `f()` is an error
  (`syntax/empty-arguments`), and so is a lambda `() => e`. A name alone is
  the value, `getLine` the action that reads a line. It does not run by being
  named: an action runs when it is a statement of a block or has a `?` behind
  it, as in `let x = getLine?`.
- The `(` of a call has to be on the line of the function. The `<` of type
  arguments follows the name directly; a comparison has a space in front of
  it: `a < b`.
- A trailing comma is allowed in the lists of values and declarations: the
  arguments of a call, the parameters of a `fn` or a lambda, a list `[a, b,]`,
  the fields of a record or an update, the constructors of a `data`, an
  import or export list; and in the lists of a head: type parameters and
  type arguments in `<…>`, as in `fn f<a, b,>` and `Map<K, V,>`, the classes
  after `deriving`, `deriving Show, Eq,`, and the constraints after `where`,
  `where Eq<a>, Show<a>,`. It is not allowed in a tuple, where `(a, b,)`
  would read as a tuple with a missing part (`syntax/tuple-section`), nor in
  a tuple type, `(Int, Bool,)`; nor after the last condition of an `if`, a
  `while`, a `for`, a guard or a list comprehension (`syntax/trailing-comma`):
  there a comma joins conditions that all have to hold, and one more is
  expected behind it.

### Lambdas

```curly
let inc = x => x + 1
let add = (x, y) => x + y
let first = ((a, b)) => a
let typed = (x: Int) => x * 2
let total = xs => {
  let squares = map(x => x * x, xs)
  sum(squares)
}
```

```haskell
inc = \x -> x + 1
add = \x y -> x + y
first = \(a, b) -> a
typed = \(x :: Int) -> x * 2
total = \xs ->
  (let squares = map (\x -> x * x) xs
  in
    sum squares
  )
```

The parameters are patterns: `(a, b) =>` takes two arguments, `((a, b)) =>`
takes one pair. The body extends as far to the right as possible.

### Trailing blocks

A block directly after a call is one more argument. If it starts with
parameters and `=>`, it is a function:

```curly
import Control.Concurrent.STM { atomically, readTVar, writeTVar }
import Control.Monad { forM_, when }

fn run(counter, names) {
  when(null(names)) {
    putStrLn("nothing to do")
  }
  forM_(names) { name =>
    putStrLn(name)
    putStrLn("done")
  }
  atomically {
    let n = readTVar(counter)?
    writeTVar(counter, n + 1)
  }
}
```

```haskell
import Control.Concurrent.STM (atomically, readTVar, writeTVar)
import Control.Monad (forM_, when)

run counter names = do
  when (null names) (do
      putStrLn "nothing to do")
  forM_ names (\name -> do
      putStrLn name
      putStrLn "done")
  atomically (do
      n <- readTVar counter
      writeTVar counter (n + 1))
```

`{ (k, v) => ... }` takes two arguments; a function of a pair is
`{ ((k, v)) => ... }`. Nothing may follow a trailing block, and a constructor
does not take one: `Just({ ... })`.

`try { ... }` alone is such a call, of the function `try` of
`Control.Exception`, which gives an `Either`. With a `catch (` or a
`finally {` on the line of its `}` it is the [`try` statement](#try).

## Blocks

`{ s1; s2; e }` is Haskell's `do`. The statements are separated by line
breaks or `;`, and the last one is an expression, whose value is that of the
block.

```curly
let greet: IO<Unit> = do {
  let name = getLine?
  let message = "hi, " ++ name
  putStrLn(message)
}

fn area(w: Double, h: Double): Double {
  let factor = 2
  let a = scale(w)
  fn scale(x: Double): Double = x * factor
  a * scale(h)
}
```

```haskell
greet :: IO ()
greet = do
  name <- getLine
  let message = "hi, " ++ name
  putStrLn message

area :: Double -> Double -> Double
area w h =
  (let factor = 2
       a = scale w
       scale :: Double -> Double
       scale x = x * factor
  in
    a * scale h
  )
```

| Statement | |
|---|---|
| `let p = e?` | run the action `e` and take its result apart |
| a statement with `e?` in it | run the action `e` first and use its result in the statement, see [below](#results-inside-an-expression) |
| `let p = e`, `fn f(x) = e` | local definitions |
| `let p = e else { ... }`, `var x = e`, `x = e` | see [Control flow](#control-flow) |
| `return e`, `break`, `continue`, `for`, `while`, `if` without `else`, `yield e` | see [Control flow](#control-flow) |
| `try { ... } catch (p: T) { ... } finally { ... }` | run the block, with clauses for exceptions, see [`try`](#try) |
| `e` | run the action `e` |

A block is read from top to bottom: a `let` is visible below its definition,
and using its name further up, also in the body of a `fn`, is an error
(`syntax/used-before-definition`). Only a `fn` can be used above its
definition, by the definitions next to it, so local functions can call each
other. `let x = x + 1` defines `x` in terms of itself and is not an
assignment; the lint rule `shadowing-let` reports it.

A block of nothing but definitions and a last expression, like `area`, needs
no monad.

### A block as a value

`do { … }` is a block that is a value: it can be named, passed to a function
or put in a list.

```curly
import System.Directory { doesFileExist }

let greet: IO<Unit> = do {
  let name = getLine?
  if (null(name)) return
  putStrLn("hello, " ++ name)
}

fn both(path: String): IO<Unit> {
  let check = do {
    if (not(doesFileExist(path)?)) { return }
    putStrLn("found")
  }
  sequence_([greet, check])
}
```

```haskell
greet :: IO ()
greet = do
  name <- getLine
  if null name then pure () else
    putStrLn ("hello, " ++ name)

both :: String -> IO ()
both path = do
  let check = do
        t <- doesFileExist path
        if not t then pure () else
          putStrLn "found"
  sequence_ [greet, check]
```

It stands for itself, as a function does: a `return` in
it ends this block, and a `?` runs when the block does. The block of a
function, a lambda, a branch or a loop is a part of what it belongs to and
has no `do` (`syntax/do-block`), and a `{` anywhere else begins only a record
update (`syntax/block-value`). Where a branch is meant to be a block of its
own the `do` goes in parentheses, `if (c) (do { … }) else e`, and so it does
in front of a `?`, `(do { … })?`.

### Results inside an expression

`e?` is the result of the action `e` inside a larger expression. The action
runs before the statement that the `?` is in: `s[e?]` means `let t = e?;
s[t]`, with a name `t` that nothing else sees.

```curly
import System.Directory { doesFileExist }
import System.IO { Handle, hGetLine, hIsEOF }

data Config { log: String }

fn load(path: String): IO<Config> = pure(Config { log = path ++ ".log" })

fn report(path: String): IO<Unit> {
  print(length(lines(readFile(path)?)))
  let n = length(getLine?) + 1
  if (doesFileExist(load(path)?.log)?) { putStrLn("a log, and #{n}") }
}

fn count(h: Handle): IO<Int> {
  var n = 0
  while (not(hIsEOF(h)?)) { n = n + length(hGetLine(h)?) }
  pure(n)
}

fn sizes(paths: [String]): IO<[Int]> {
  let found = (for (let p in paths, doesFileExist(p)?) {
    yield length(lines(readFile(p)?))
  })?
  pure(found)
}
```

```haskell
report :: String -> IO ()
report path = do
  t1 <- readFile path
  print (length (lines t1))
  t2 <- getLine
  let n = length t2 + 1
  t3 <- load path
  t4 <- doesFileExist t3.log
  if t4 then putStrLn ("a log, and " <> show n) else pure ()

count :: Handle -> IO Int
count h = go 0
  where
    go n = do
      t5 <- hIsEOF h
      if not t5
        then do
          t6 <- hGetLine h
          go (n + length t6)
        else pure n

sizes :: [String] -> IO [Int]
sizes paths = do
  found <- go [] paths
  pure found
  where
    go acc [] = pure (reverse acc)
    go acc (p : rest) = do
      t7 <- doesFileExist p
      if t7
        then do
          t8 <- readFile p
          go (length (lines t8) : acc) rest
        else go acc rest
```

- The `?` touches what is in front of it, a name, a literal or a closing
  bracket, and no other symbol follows it. It binds tighter than every
  operator and than a prefix `-`. `e?.name` is a field of the result,
  `e?(x)` the result applied to `x`, and `(e?)?` runs the action that the
  first action gives. After a trailing block, a record construction or a loop
  the expression goes in parentheses first, `(f(x) { … })?`
  (`syntax/bind-mark-operand`).
- The actions of one statement run from left to right, an inner one before
  the one around it, and all of them before the statement does anything
  else, as the arguments of a call do in a strict language. That holds for
  the operands of every operator: curly knows `&&` and `||` and nothing about
  an operator of a library that looks at its right side only sometimes, such
  as `<|>`.
- A `?` belongs to the nearest statement around it. That is a statement of a
  block, a branch of an `if` or a `match` that is a statement, the right side
  of a `let`, or the body of `fn f(x) = e` and of a lambda `x => e`, which
  count as blocks of one statement. A block, a trailing block, a lambda and a
  local `fn` start anew: a `?` in them runs when they run.
- A type on the `let` is the type of the result, not of the action:
  `let n: Int = readLn?`. That is the way to say it where the action can give
  results of several types and nothing else decides. Where there is no `let`,
  the type goes to the function, `readLn<Int>?`, or to the action,
  `(readLn : IO<Int>)?`.
- The function has to be one that can run the action: a `?` makes its block a
  `do` block of the kind of the action. In a function that is not an action
  GHC reports the type, and `curly diag` says which `?` it is about. Where
  the declared result of a `fn` says so by itself, curly reports the `?`
  before GHC sees the file (`syntax/bind-mark-pure`): the result is `Unit` or
  one of `Int`, `Integer`, `Word`, `Double`, `Float`, `Bool`, `Char` and
  `Ordering`, written as that one word, and the file neither defines or
  imports a type of that name nor imports `Prelude`. Every other result
  type, a synonym such as `type Parser = StateT<…>` among them, can be an
  action and is left to GHC, and so is a function without a declared
  result. The rule looks at the statements of the function itself: a block
  of its own, a lambda and a local `fn` in it start anew.

| Where the `?` stands | Its action runs |
|---|---|
| an argument, an operand, a side of a pipe, an element of a list, a tuple or a range, a field of a record, `"${…}"`, `"#{…}"`, `(e : T)` | before the statement |
| the condition of an `if` or the value of a `match`, also inside an expression | before the statement |
| a branch of a statement `if` or `match`; `else if (c?)` | in that branch |
| the first condition of a `while` | before every turn |
| the collection of the first generator of a `for` | once, before the loop |
| the other conditions, definitions and generators of a `for` | for every element that gets that far |
| `let p = e?`, `var x = e?`, `x = e?`, `let p = e? else { … }`, `return f(e?)`, `yield f(e?)` | before the statement |

Where the action would have to run only sometimes, or where there is no
statement to run it before, a `?` is an error and never moves silently:

| | |
|---|---|
| behind `&&` or `\|\|` in the same sequence of operators | `syntax/bind-mark-short-circuit` |
| in a branch, not a block, of an `if` or a `match` that is part of an expression | `syntax/bind-mark-branch` |
| in the second or a later condition of an `if` or a `while`; in a guard of a `match` | `syntax/bind-mark-condition` |
| in a list comprehension | `syntax/bind-mark-comprehension` |
| in a `let` at the top of a file or in an instance, in a quotation or a splice | `syntax/bind-mark-outside-block` |
| `e?` as a whole statement, after `return`, or as a whole body: the action itself is what is wanted there | `syntax/bind-mark-whole` |

A branch that is a block is a place of its own, so `let v = (if (c) {
pure(f(g?)) } else { pure(0) })?` is fine; without the `?` at the end it is an
error, since the branch runs an action (`syntax/action-in-let`). A loop
whose list is used is an action as soon as a statement of its body has a
`?`.

`let p = e?` as a statement takes every pattern: the action runs, and its
result is taken apart there. An arrow, `let p <- e`, is an error
(`syntax/bind-arrow`), and `in` is for the elements of a collection, in a `for`
and a list comprehension. Where a pattern that can fail does
not match, as in `let Just(x) = find(k)?`, the block fails, and with
`let Just(x) = find(k)? else { … }` it goes on in the `else`.

An `if`, a `match`, a loop or a `try` goes in parentheses in front of the
`?`: `let t = (if (c) return pure(0) else readFile(p))?`. As the whole right
side of a `let` it is a part of the statements around it, so its blocks can
leave the function or the loop and assign to variables.

Two things a `?` is not. It is not the `?` of Rust: it takes the result of an
action of the kind of its block and knows nothing about errors. In a block of
`Maybe` or `Either` that ends the function at the first `Nothing` or `Left`,
because that is what such a block does; in an `IO` block, `parseInt(s)?` for
an `Either` is a type error, and the value is taken apart with `match`. And
`m?.name` is not optional chaining: it is the field `name` of the result of
the action `m`.

## Control flow

The statements of this section are translated to expressions: the rest of the
block moves into a branch, a loop becomes a fold or a local recursive
function. They work in every function, pure or in a monad, and do not change
its type. The one exception is [`try`](#try), which runs `IO` actions and
stands in an `IO` block.

The Haskell in this section is simplified. The translator writes the same
thing with small helper functions, which it puts at the end of the file:
`curly'for` is a right fold, `curly'while` a local recursion, `curly'join`
gives the rest of a block a name, `curly'set(x, y)` is `y`,
`curly'var(x, f)` is `f`, with a parameter of the type of `x`,
`curly'yield(ys, y)` is `y : ys`, and `curly'collect` is `reverse`.
`curly'catch` adds a clause to the block of a `try`, and `curly'try` runs
what the clause that caught an exception decided on. The `curly'show` of a
[string](#strings) with `#{…}` stands there too, with the class that refuses
strings.

### `if` and `return`

`if (c) a else b` is an expression. As a statement of a block, `if` can do
without `else`. `return e` ends the function with the value `e`.

```curly
fn classify(n: Int): String =
  if (n < 0) "negative" else if (n == 0) "zero" else "positive"

fn fee(age: Int, member: Bool): Int {
  if (age < 6) { return 0 }
  let base = if (member) 5 else 8
  if (age < 18) { return base - 2 }
  base
}

fn report(path: String, verbose: Bool): IO<Int> {
  if (verbose) { putStrLn("reading " ++ path) }
  let text = readFile(path)?
  if (null(text)) { return pure(0) }
  pure(length(lines(text)))
}

fn describe(m: Maybe<Int>): String = match (m) {
  Nothing -> "nothing"
  Just(n) -> {
    if (n < 0) { return "negative" }
    show(n)
  }
}
```

```haskell
fee :: Int -> Bool -> Int
fee age member =
  if age < 6 then 0 else
  let base = if member then 5 else 8
  in if age < 18 then base - 2 else base

report :: String -> Bool -> IO Int
report path verbose = do
  if verbose then putStrLn ("reading " ++ path) else pure ()
  text <- readFile path
  if null text then pure 0 else
    pure (length (lines text))

describe :: Maybe Int -> String
describe m = case m of
  Nothing -> "nothing"
  Just n -> if n < 0 then "negative" else show n
```

- `return e` gives the result of the function as it is. In a function of type
  `IO<Int>` the result is an action: `return pure(0)`, where Haskell has
  `return 0`. A function of type `IO<Unit>` leaves early with
  `return`, which is `return pure(Unit)`.
- A function whose result is no action has no `return` without a value
  (`syntax/return-value`). The value starts on the line of the `return`.
- Statements that can never run are an error (`syntax/unreachable`).
- An `if` without `else` whose branch does not leave is an action, and needs
  a block that is one: it is Haskell's `when`.
- `return` in a trailing block or the body of a lambda ends that block. In
  `when(c) { return ... }` that is never what is meant, so it is an error
  there; use `if`. In the block of another call it can be meant, and is
  accepted: `forM_(xs) { x => if (skip(x)) { return pure(Unit) }; print(x) }`
  ends the turn for one element, and a block passed to `forM`, `atomically`
  or `bracket` gives its result early that way. It never leaves the function
  around the call. `forM_(xs) { x => if (x > 3) { return pure(x) } }` is
  therefore not a search: the `if` is `if (x > 3) pure(x) else pure(Unit)`,
  which GHC rejects, and `curly diag` says why (`hint/trailing-return`).
  Leaving the function from a loop is what `for` is for.
- `return`, `break` and `continue` are statements of a block, or a branch of
  an `if` or `match` that is a statement or the right side of a `let`. They
  give no value, so `continue` anywhere else in the body of a loop, as a
  branch of an `if` inside a call or on the right side of an assignment, is
  an error (`syntax/misplaced-jump`). `break` is also a function of the
  Prelude, `break(p, xs)`, and stays that function wherever it is applied or
  passed on, inside a loop too; alone as a branch that is a value, as the
  right side of an assignment or a `var`, as the value of a `yield` or as
  the body of a lambda it is reported like `continue`. A file that defines
  or imports a name `continue` or `break` uses that name. Outside of a loop
  both words are ordinary names.
- A branch that leaves and a branch that goes on can end with actions of
  different types where statements follow the `if` or `match`: the value of
  a branch that goes on is dropped. GHC's `-Wunused-do-bind` asks for
  `let _ = e?` where such a branch ends with an action that gives something
  other than `Unit`. A branch that ends with a call of a function that never
  comes back needs none: `throwIO`, `throw`, `throwM`, `throwError`,
  `throwSTM`, `throwE`, `ioError`, `error`, `errorWithoutStackTrace`,
  `exitWith`, `exitFailure`, `exitSuccess`, `die` and `fail`, under any
  qualifier, so `if (ok) { return pure(v) } else { throwIO(e) }` in front of
  other statements compiles without a warning.
- `let _ = e?` can be the last statement of a block whose value is not used:
  the body of a `for` or a `while`, and a branch of an `if` or a `match` that
  is a statement with other statements behind it. So
  `if (c) { let _ = forkIO(work)? }` runs the action and goes on, where
  `if (c) { forkIO(work) }` is a type error: without an `else` the other
  branch gives `Unit`. Only `_` can stand there. Where the value of the block is used, in the body of a function,
  a lambda or a trailing block and in a branch that gives a value, the block
  ends with an expression as always
  (`syntax/block-must-end-with-expression`).
- A `match`, or an `if` with its `else`, that is the whole body of a function
  is a statement as well, as `describe` shows: `fn f(x) = match (x) { … }` is
  the same function as `fn f(x) { match (x) { … } }`, and its branches can
  leave with `return`. This holds for a `fn`; the body of a lambda that is to
  use `return` is a block, `x => { match (x) { … } }`.
- A branch of an `if` or a `match` that is a statement can be empty, `{ }`:
  nothing happens there, and the block goes on behind the statement. This
  works in a function that is not an action too, as `apply` shows
  [below](#var-and-while). Where the value of the branch is used, `{ }` is an
  error (`syntax/block-must-end-with-expression`): in the last statement of a
  block that has a value, on the right side of a `let`, and in every `if` or
  `match` inside an expression. There the action that does nothing is
  `pure(Unit)`. The body of a loop cannot be empty.

### `let ... else`

`let p = e else { ... }` takes a value apart and leaves the function if it
does not match. The `else` block has to leave, with `return`, `break` or
`continue`:

```curly
fn parse(line: String): Either<String, (String, Int)> {
  let [key, value] = words(line) else { return Left("two words expected") }
  let [(n, "")] = reads(value) else { return Left("not a number: " ++ value) }
  Right((key, n))
}

fn size(shape: Maybe<(Int, Int)>): Int {
  let scale = match (shape) {
    Just((w, _)) -> w
    Nothing -> return 0
  }
  scale * 2
}
```

```haskell
parse :: String -> Either String (String, Int)
parse line =
  case words line of
    [key, value] ->
      case reads value of
        [(n, "")] -> Right (key, n)
        _ -> Left ("not a number: " ++ value)
    _ -> Left "two words expected"

size :: Maybe (Int, Int) -> Int
size shape =
  let k scale = scale * 2
  in case shape of
       Just (w, _) -> k w
       Nothing -> 0
```

As `size` shows, the branch of a `match` or `if` on the right of a `let` can
leave too. Without `else`, a pattern that can fail is checked when its names
are used, as in Haskell; GHC warns about it.

### `for`

```curly
fn firstLong(items: [String], n: Int): Maybe<String> {
  for (let w in items) {
    if (length(w) > n) { return Just(w) }
  }
  Nothing
}

fn printAll(entries: [(String, Maybe<Int>)]): IO<Unit> {
  for (let (name, value) in entries, let Just(n) = value, n > 0) {
    if (name == "stop") { break }
    if (name == "skip") { continue }
    putStrLn("${name} #{n}")
  }
  putStrLn("end")
}
```

```haskell
firstLong :: [String] -> Int -> Maybe String
firstLong items n =
  foldr (\w next -> if length w > n then Just w else next) Nothing items

printAll :: [(String, Maybe Int)] -> IO ()
printAll entries = do
  foldr
    (\(name, value) next -> case value of
      Just n | n > 0 ->
        if name == "stop" then pure () else
        if name == "skip" then next else do
          putStrLn (name <> " " <> show n)
          next
      _ -> next)
    (pure ())
    entries
  putStrLn "end"
```

- The first part is a generator, `let pattern in collection`, where the
  collection is anything `Foldable`: a list, a `Maybe`, a `Set`, the values
  of a `Map`. Elements that do not match the pattern are skipped.
- The other parts are conditions as in a [guard](#conditions): an element for
  which one fails is skipped. A second generator is a second, inner `for`.
- `break` ends the loop, `continue` the current turn, `return` the function.
  With a second generator the loop is still one loop: `break` ends all of
  it, not only the turns of the inner generator, and `continue` goes on with
  the next element of the inner one. Write two `for`, one inside the other,
  where `break` should leave the inner one only.
- In a function that is not an action, the statements of the body are
  definitions, assignments, jumps and, in a loop whose list is used,
  [`yield`](#loops-that-give-a-list): there is nothing else a pure function
  could do.
- A loop over a list or a range is as fast as a recursive function written by
  hand. One over a `Map` costs about one and a half times as much; where that
  matters use the library's own folds.

### `var` and `while`

`var x = e` defines a variable and `x = e` assigns to it:

```curly
fn collatz(start: Int): Int {
  var n = start
  var steps = 0
  while (n != 1) {
    n = if (even(n)) div(n, 2) else 3 * n + 1
    steps = steps + 1
  }
  steps
}

fn summary(xs: [Int]): String {
  var total = 0
  var largest = 0
  for (let x in xs) {
    if (x < 0) { continue }
    total = total + x
    if (x > largest) { largest = x }
  }
  "#{total} #{largest}"
}

data Op { Add(Int), Skip, Reset }

fn apply(op: Op, n: Int): Int {
  var x = n
  match (op) {
    Add(k) -> { x = x + k }
    Skip -> { }
    Reset -> { x = 0 }
  }
  x
}
```

```haskell
collatz :: Int -> Int
collatz start = go start 0
  where
    go !n !steps
      | n /= 1 = go (if even n then div n 2 else 3 * n + 1) (steps + 1)
      | otherwise = steps

summary :: [Int] -> String
summary xs =
  foldr
    (\x next !largest !total ->
      if x < 0 then next largest total else
      next (if x > largest then x else largest) (total + x))
    (\largest total -> show total <> " " <> show largest)
    xs 0 0

data Op = Add Int | Skip | Reset

apply :: Op -> Int -> Int
apply op n = case op of
  Add k -> n + k
  Skip -> n
  Reset -> 0
```

No memory is changed. An assignment is a new binding of the name for the rest
of the block, and the variables of a loop are the parameters of its function.
From this follow the rules:

- A variable belongs to the function it is defined in. A lambda, a local
  function or a trailing block can read it, and sees the value it has at that
  point; they cannot assign to it (`syntax/outer-variable`). Use `for` and
  `if` in the place of `forM_` and `when`, or an `IORef` if a callback really
  has to change something.
- Assignments are statements, not expressions, and there is no `+=`
  (`syntax/compound-assignment`): write `x = x + e`.
- A variable keeps its type and is evaluated at every assignment.
- The name cannot be defined again while the variable is in scope
  (`syntax/variable-shadowed`).
- `var` takes a name, optionally with a type: `var seen: [Int] = []`.
- The first value gives the variable its type, for all of the code that
  follows and for a loop that changes it. An assignment or a use with
  another type is reported where it stands. Where the first value leaves the
  type open (`var total = 0`, `var seen = []`), the first use that settles it
  counts, and GHC reports the uses that do not agree with that one; write the
  type to say which one is meant.
- The value of `var x = e` is computed before the variable exists, so an
  `x` in it is the one from outside: `var n = n + 1` in a function with a
  parameter `n` starts from the parameter.
- `while (True) { ... }` ends with `break` or `return`.

`break`, `continue` and `return` are as in `for`.

### `try`

`try` runs a block of `IO` actions. A `catch` clause takes over when the
block throws an exception of its type, and the `finally` block runs when the
`try` is left, whichever way:

```curly
import Control.Exception { ErrorCall(..), IOException }
import System.IO { Handle, hFlush, hPutStr }

fn summary(path: FilePath): IO<Int> {
  try {
    let text = readFile(path)?
    putStr(text)
    pure(length(lines(text)))
  } catch (e: IOException) {
    putStrLn("cannot read ${path}: #{e}")
    pure(0)
  } catch (ErrorCall(message)) {
    putStrLn(message)
    pure(0)
  } finally {
    putStrLn("done")
  }
}

fn copyAll(paths: [FilePath], out: Handle): IO<Int> {
  var copied = 0
  for (let p in paths) {
    let text = (try { readFile(p) } catch (_: IOException) { continue } finally { hFlush(out) })?
    hPutStr(out, text)
    copied = copied + 1
  }
  pure(copied)
}
```

```haskell
import Control.Exception (ErrorCall (..), IOException, catch, evaluate, finally)
import System.IO (Handle, hFlush, hPutStr)

summary :: FilePath -> IO Int
summary path =
  ( ( do
        text <- readFile path
        putStr text
        evaluate (length (lines text))
    )
      `catch` (\(e :: IOException) -> do
                 putStrLn ("cannot read " <> path <> ": " <> show e)
                 pure 0)
      `catch` (\(ErrorCall message) -> do
                 putStrLn message
                 pure 0)
  )
    `finally` putStrLn "done"

copyAll :: [FilePath] -> Handle -> IO Int
copyAll paths out = go paths 0
  where
    go [] !copied = pure copied
    go (p : rest) !copied = do
      next <-
        ( (do text <- readFile p >>= evaluate
              pure (do hPutStr out text
                       go rest (copied + 1)))
            `catch` (\(_ :: IOException) -> pure (go rest copied))
        )
          `finally` hFlush out
      next
```

The second translation shows how a `try` is left. Its block and its clauses
give, as their result, the action that goes on behind the `try`: the rest of
the loop body, the next round for `continue`, the end of the function for
`return`. That action runs when the `finally` block is over. In the
translator's output the clauses are added with `curly'catch`, which keeps an
exception that a clause throws away from the clauses next to it.

- The clauses are tried in the order they are written, and the first whose
  type is that of the exception and whose pattern fits takes it. An
  exception that no clause takes goes on to the caller, after the `finally`
  block.
- `catch (e: T)` and `catch (_: T)` name the type: any type with an
  instance of `Exception`, and `SomeException` for every exception. A
  pattern with a constructor needs no type, `catch (ErrorCall(message))`,
  and an exception of its type that the pattern does not fit is not caught.
  `catch (e)` alone is an error (`syntax/catch-type`): the type is what
  chooses the exceptions.
- A clause handles the exceptions of the block, not those of the other
  clauses or of the `finally` block.
- The `finally` block runs once on every way out: at the end of the block
  or of a clause, with `return`, `break` and `continue`, and with an
  exception, caught or not. Its value is dropped, and it cannot leave
  itself: `return`, `break`, `continue` and `yield` in it are errors
  (`syntax/finally-leaves`).
- `return e` in the block runs the action `e` there, inside the `try`, so a
  clause still catches what it throws; the result then leaves the function
  through the `finally` block.
- A `try` has a value where one is used: `let v = (try { ... } catch ...)?`, the
  last statement of a function, an argument. It is the value of the block or of
  the clause that ran, so they end with actions of one type; a clause that
  leaves, or throws, needs none. Where statements follow the `try`, its value
  is dropped, as that of the body of a loop is: the block and the clauses can
  end with actions of any type, `throwIO(e)` among them. The value of the block
  is evaluated before the block is left, so `try { pure(div(1, 0)) }` throws
  inside. Only its outermost constructor is: the elements of a list or the
  fields of a record are evaluated where they are used, and throw there.
- The block cannot assign to a variable of the code around the `try`
  (`syntax/outer-variable`), and no `yield` in it adds to a loop around the
  `try` (`syntax/yield-in-try`): an exception would take the change back,
  because an assignment is a new binding and not a change in memory. Let
  the `try` give the value, `let v = (try { ... } catch ...)?`, and assign or
  yield it behind the `try`; a clause may do both. What has to survive an
  exception in the middle of the block goes into an `IORef`. A variable
  that is declared inside the block is assigned to as anywhere else. A
  `finally` block assigns to nothing from outside, and does not read a
  variable that a clause assigns to (`syntax/finally-variable`).
- A clause begins on the line of the `}` in front of it, `} catch (e: T) {`
  and `} finally {`. At the start of a line the words are the functions of
  these names (`syntax/clause-on-new-line`, lint rule
  `clause-on-new-line`).
- Nothing follows the last block in an expression: for an operator, a field
  or a `?` behind it the `try` goes in parentheses,
  `(try { ... } catch (e: T) { ... })?` (`syntax/try-operand`).
- The statement is for `IO`. In another monad GHC reports the `try` as an
  `IO` action that does not fit; there the functions of a library that
  knows the monad do the work, or the `IO` part is run as one action,
  `lift(try { ... } catch (e: T) { ... })`. The functions `try`, `catch`,
  `handle`, `finally` and `bracket` of `Control.Exception` are what they
  were, and `bracket` is still the way to acquire something and release it.
- Asynchronous exceptions are masked as in `Control.Exception.finally`: in
  the `finally` block, and not in the block and the clauses.

### Loops that give a list

A `for` or a `while` whose value is used gives a list: the values of the
`yield e` statements of its body, in the order in which they ran.

```curly
fn positives(xs: [Int]): [Int] = for (let x in xs) {
  if (x <= 0) { continue }
  yield x * x
}

fn contents(paths: [String]): IO<[String]> {
  let texts = (for (let path in paths) {
    let text = readFile(path)?
    if (null(text)) { continue }
    yield text
  })?
  pure(texts)
}

fn runs(xs: [Int], limit: Int): Either<String, ([Int], Int)> {
  var count = 0
  let out = for (let x in xs) {
    if (x < 0) { return Left("negative") }
    if (count >= limit) { break }
    var n = x
    while (n > 0) {
      yield n
      n = n - 1
    }
    count = count + 1
  }
  Right((out, count))
}
```

```haskell
positives :: [Int] -> [Int]
positives xs =
  foldr
    (\x next !acc -> if x <= 0 then next acc else next (x * x : acc))
    reverse
    xs []

contents :: [String] -> IO [String]
contents paths = do
  texts <-
    foldr
      (\path next !acc -> do
        text <- readFile path
        if null text then next acc else next (text : acc))
      (\acc -> pure (reverse acc))
      paths []
  pure texts

runs :: [Int] -> Int -> Either String ([Int], Int)
runs xs limit =
  let k out count = Right (out, count)
  in foldr
       (\x next !acc !count ->
         if x < 0 then Left "negative" else
         if count >= limit then k (reverse acc) count else
         let go !acc !n
               | n > 0 = go (n : acc) (n - 1)
               | otherwise = next acc (count + 1)
         in go acc x)
       (\acc count -> k (reverse acc) count)
       xs [] 0
```

- The place decides. A loop gives its list where a value is expected: as the
  whole right side of `let p = …`, `let p = (…)?` or `var x = …`, as the whole
  body of a function behind `=`, and inside an expression: as an argument,
  `sum(for (…) { … })`, as the right operand of an operator, or in
  parentheses. A loop that is a statement gives none, and that includes the
  last statement of a block and a branch of an `if` or a `match` that is a
  statement, also where that `match` is the whole body of a function. To use
  the list of a loop in such a branch, put the loop in parentheses or give it
  a name with `let`. A function with a result that ends with a loop of
  either kind as a statement has no value to give: GHC reports the type at
  the `}` of the loop, or at a `break` in it, and `curly diag` says that the
  result goes behind the loop (`hint/loop-end`).
- `yield e` belongs to the nearest loop around it that gives a list. Between
  the two there can be loops that are statements, as the `while` of `runs`
  shows, and the branches of `if`, `match` and `let … else`. A lambda, a
  trailing block, a local function and a block that is a value of its own
  are not part of the loop: a `yield` in them is an error
  (`syntax/yield-in-function`). Use `for` and `if` in the place of `forM_`
  and `when`.
- A turn can yield no value, one, or several. A loop that never yields gives
  the empty list; the lint rule `loop-without-yield` reports a body without
  any `yield`.
- `yield` is the statement only in the body of such a loop, at the start of
  a statement, with its value behind it on the same line: `yield x`,
  `yield (a, b)`, `yield -1`, `yield [x]`, and `yield(x)` too. Everywhere
  else it is an ordinary name, so the `yield` of a library is called as
  before in a loop that is a statement. In a loop that gives a list such a
  function is called with backticks or its module, `` `yield`(x) ``,
  `C.yield(x)`. `yield e` where no loop takes the value is an error that says
  so (`syntax/yield-outside-loop`), and so is `yield()`, which has no value
  (`syntax/yield-unit`): the unit value is `yield Unit`.
- The value begins directly behind the word. `yield -x` yields the negated
  `x`, as `return -x` returns it; with a space on both sides, `yield - x`,
  the `-` is the operator between two names, as it is in `a - x`, and a file
  with a variable named `yield` can mean that. Where the file has no such
  name, an operator behind a `yield` that starts a statement of the loop is
  an error (`syntax/yield-operator`) that asks for `yield -x` or
  `yield (-x)`.
- Whether the loop is an action is read from its body. If a statement of the
  body is an expression or has a `?` in it, the loop runs these actions and is
  an action that gives the list: `let ys = (for … { … })?`, or a
  function of type `IO<[a]>`. If the body consists of definitions, assignments,
  jumps and `yield`, the value of the loop is the list itself: `let ys = for
  …`. A loop that is a statement of the body, an `if` and a `match` count as
  what the statements in them are, so a `for` with a `break` in it, or an `if`
  that assigns to a variable of its own block, runs no action. A missing `?`,
  and one too many, are errors (`syntax/action-in-let`,
  `syntax/pure-loop-bind`).
- On the right side of a `let` or a `var`, also in `(…)?`, and as the body of a
  function, the loop is part of the block around it: it can assign to the
  variables of that block, and `return` leaves the function. What was yielded
  up to then is dropped, and the lint rule `yield-before-return` reports a
  `yield` that only a `return` follows. `break` ends the loop, which gives
  what was yielded so far.
- Inside an expression the loop stands for itself. It has its own variables
  and can use `break` and `continue`; `return` and an assignment to a
  variable from outside are errors (`syntax/misplaced-return`,
  `syntax/outer-variable`).
- No operator can follow a loop (`syntax/misplaced-loop`): write
  `(for (…) { … }) ++ rest`, or give the list a name.
- The loop runs to its end and then gives the whole list, so it cannot give
  the beginning of an endless one. The values themselves are not evaluated by
  the loop.

A [list comprehension](#conditions) says the same as a loop over lists whose
body is one `yield`, `[x * x | let x in xs, x > 0]`, and is the better choice
there: it is shorter, and it gives its elements as they are asked for. It
takes its elements from lists only, while a `for` runs over any `Foldable`,
a `Set` or a `Maybe` as well, so the lint rule `loop-as-comprehension` says
so only where every source of the loop is a list by its looks: a list
literal, a range, a comprehension, a string, a value annotated with a list
type, or a name that the function declares with one, `xs: [Int]`. The loop
is for a body with statements: with several values in a turn, variables,
`break`, or actions.

## Pattern matching

```curly
data Shape { Circle(Double), Square(Double), Rect { width: Double, height: Double }, Dot }

fn area(shape: Shape): Double = match (shape) {
  Circle(r) -> 3.14 * r * r
  Square(a) | a > 1000 -> 1000
            | otherwise -> a * a
  Rect { width, height } -> width * height
  Dot -> 0
}

fn extent(shape: Shape): Double = match (shape) {
  Circle(a), Square(a) -> a
  Rect { width = w } -> w
  _ -> 0
}

fn merge(xs: [Int], ys: [Int]): [Int] = match (xs, ys) {
  ([], _) -> ys
  (_, []) -> xs
  ([x, ...xs'], [y, ..._]) | x <= y -> [x, ...merge(xs', ys)]
  (_, [y, ...ys']) -> [y, ...merge(xs, ys')]
}

let orZero = match { Just(x) -> x; Nothing -> 0 }
```

```haskell
data Shape = Circle Double | Square Double | Rect {width :: Double, height :: Double} | Dot

area :: Shape -> Double
area shape = case (shape) of
  Circle r -> 3.14 * r * r
  Square a | a > 1000 -> 1000 |
    otherwise -> a * a
  Rect {width, height} -> width * height
  Dot -> 0

extent :: Shape -> Double
extent shape = case (shape) of
  Circle a -> a
  Square a -> a
  Rect {width = w} -> w
  _ -> 0

merge :: [Int] -> [Int] -> [Int]
merge xs ys = case (xs, ys) of
  ([], _) -> ys
  (_, []) -> xs
  ((x : xs'), (y : _)) | x <= y -> (x : merge xs' ys)
  (_, (y : ys')) -> (y : merge xs ys')

orZero = \case
  Just x -> x
  Nothing -> 0
```

- The branches are separated by line breaks or `;` and tried in order.
- `A(x), B(x) -> e` is one branch for several patterns, which bind the same
  names (`syntax/alternative-variables`).
- `match (a, b) { ... }` matches several values at once.
- `match { ... }` without a value is a function.

| Pattern | |
|---|---|
| `x`, `_`, `42`, `-1`, `"s"`, `'c'` | a name, anything, literals |
| `Just(x)`, `Nothing`, `Node(l, v, r)` | constructors |
| `(a, b)`, `[a, b]` | tuples, lists of a length |
| `[x, ...xs]`, `[a, b, ..._]` | the beginning of a list and the rest |
| `a :\| as` | an infix constructor |
| `Person { name = n, age }` | fields; `age` is short for `age = age` |
| `whole@Just(x)` | the value and its parts; no spaces around `@` |
| `!x` | evaluate first |
| `(x : Int)` | with a type |

### Conditions

A branch of a `match` can have guards, each behind a `|`. If all guards of a
branch fail, the next branch is tried. A guard is a list of conditions, and a
condition is a boolean expression or a match, `let pattern = e`, which holds
if the pattern fits:

```curly
fn price(item: String, prices: [(String, Int)], discount: Int): Int =
  match (item) {
    "" -> 0
    name
      | let Just(p) = lookup(name, prices), p > discount -> p - discount
      | let Just(p) = lookup(name, prices) -> p
    _ -> -1
  }

fn label(m: Maybe<Int>): String =
  if (let Just(n) = m, n > 0) "positive" else "other"

let pairs = [(x, y) | let x in [1 .. 3], let y in "ab", odd(x)]
let sizes = [n | let m in [Just(1), Nothing], let Just(n) = m]
```

```haskell
price :: String -> [(String, Int)] -> Int -> Int
price item prices discount =
  case (item) of
    "" -> 0
    name |
      Just p <- lookup name prices, p > discount -> p - discount |
      Just p <- lookup name prices -> p
    _ -> -1

label :: Maybe Int -> String
label m = case () of
  _ |
    Just n <- m, n > 0 -> "positive"
  _ -> "other"

pairs = [(x, y) | x <- [1 .. 3], y <- "ab", odd x]
sizes = [n | m <- [Just 1, Nothing], Just n <- [m]]
```

`if`, `for` and list comprehensions take the same conditions. `let p in xs`
goes through a collection and is not a condition (`syntax/condition-arrow`);
whether a list has an element is `elem(x, xs)`.

## Operators

Operators are Haskell's, with the precedence the libraries give them:
arithmetic, `==`, `<=`, `&&`, `||`, `++`, `<>`, `.` for composition, `<$>`,
`<*>`, `>>=` and any sequence of symbols a library defines. These are the
differences:

| | |
|---|---|
| spelled differently | `!=` for `/=` |
| not there | `$`, sections like `(+ 1)`, a function between backticks like `` a `div` b `` |
| with another meaning | `:` stands in front of a type; a list with a first element is `[x, ...xs]` |
| curly's own | the [pipe](#pipes) `\|>`, which is not in Haskell's `Prelude` |
| syntax of curly, not operators | `e?` for the [result of an action](#results-inside-an-expression), `...` in lists and records, `=>` in lambdas |
| reserved | `?`, `+=`, `-=`, `*=`, `&&=`, `\|\|=`, `??=`, `++=` |

- "Not equal" is `!=`; `/=` is an error that says so. "Not" is the function
  `not(x)`.
- There is no `c ? a : b` (`syntax/ternary`): write `if (c) a else b`. There
  are no compound assignments (`syntax/compound-assignment`): `x += e` is
  written `x = x + e`, and there is no `i++` or `i--`: write `i = i + 1`. A `?`
  that touches the operand in front of it is not an operator: it takes the
  [result of an action](#results-inside-an-expression). The operators `?`,
  `+=`, `-=`, `*=`, `&&=`, `||=`, `??=` and `++=` are errors between two
  operands, and a file cannot define one of them, with `fn` or with `let`
  (`syntax/reserved-operator`). A library that has an operator of such a name
  is still in reach: the name in parentheses is the function, `(+=)(counter,
  1)`, which is also how an import list names it, and with the name of its
  module the operator stands between its operands, `counter L.+= 1`. An
  instance can define a member of its class that has such a name.
- A definition and an assignment are written with `=`, and `:=` is not
  another way to write them. It is an operator like any other, the name of a
  constructor that a library can define, `"width" := 80`. In the place of the
  `=` of a `let` or a `var`, and behind a variable at the start of a
  statement, it is an error that names the right form (`syntax/walrus`).
- An operator as a value is in parentheses: `foldr((+), 0, xs)`. There are no
  sections (`syntax/section`): write `x => x + 1`.
- A function is not used as an infix operator: `div(a, b)`, `elem(x, xs)`.
- There is no `$` (`syntax/dollar`): use parentheses, a trailing block or a
  pipe.
- `f . g` is the function that applies `g` and then `f`. A value that goes
  through several functions reads better as a pipe, `x |> g |> f`, and a
  function to pass on can be a lambda, `x => f(g(x))`. The dot is there for
  short compositions, `map(show . abs, xs)`, and for libraries that are built
  on it, such as the lenses in `s ^. a . b`.

### Pipes

`x |> f` is `f(x)`, and `x |> f(a)` is `f(a, x)`: the value on the left
becomes the last argument.

```curly
import Data.List { sortOn }

fn top(n: Int, scores: [(String, Int)]): [String] =
  scores
    |> filter(((_, s)) => s > 0)
    |> sortOn(((_, s)) => -s)
    |> take(n)
    |> map(fst)
```

```haskell
import Data.List (sortOn)

top :: Int -> [(String, Int)] -> [String]
top n scores =
  map fst (take n (sortOn (\(_, s) -> -s) (filter (\(_, s) -> s > 0) scores)))
```

`|>` binds weaker than every other operator, and what is on its right is a
function: `n |> div(2)` is `div(2, n)`, which the lint rule `piped-division`
points out. It cannot be mixed with `>>=` and its relatives without
parentheses (`syntax/pipe-mix`).

### Symbols and spaces

`-`, `!`, `@`, `.` and `?` mean different things depending on the space
around them:

| | |
|---|---|
| `-x`, `f(-1)`, `a * -b` | negation: no space behind, and not directly after an operand |
| `a - b`, `a-b` | subtraction |
| `!x` in a pattern or in front of a field type | evaluate first |
| `r.name` | field access, no spaces |
| `f . g` | composition, spaces on both sides |
| `xs@[x, ..._]` | as-pattern, no spaces |
| `f(x)?`, `x?`, `f(x)?.name` | the result of an action: no space in front, and behind it nothing or the dot of a field |
| `a ?? b`, `m ?. f`, `m?.Name`, `xs ^? l` | operators of a library |

What can be misread is an error: `a -b` (`syntax/prefix-minus-after-operand`),
`f .g` (`syntax/operator-spacing`), `-x ^ 2` (`syntax/negated-power`: write
`(-x) ^ 2` or `-(x ^ 2)`). Symbols next to each other form one operator, so
`x=>-x` needs a space behind the arrow, and `x?+1` has the operator `?+`:
write `x? + 1`. The lint rule `glued-operator` reports both. `a ? b` with
spaces is the `syntax/ternary` error, also in `c? a : b`.

## Data types

```curly
data Color deriving Show, Eq, Ord { Red, Green, Blue }

data Shape deriving Show {
  Circle(Double),
  Rect { width: Double, height: Double },
}

data Person deriving Show, Eq { name: String, age: !Int }

data Pair<a, b>(a, b)

data Tree<a> deriving Show, Functor {
  Leaf,
  Node(Tree<a>, a, Tree<a>),
}

data Void

newtype Age(Int) deriving Show, Eq deriving newtype Num
newtype Parser<a> { run: String -> Maybe<(a, String)> }

type Name = String
type Table<v> = [(Name, v)]
```

```haskell
data Color = Red | Green | Blue deriving stock (Show, Eq, Ord)

data Shape =
  Circle Double |
  Rect {width :: Double, height :: Double} deriving stock (Show)

data Person = Person {name :: String, age :: !Int} deriving stock (Show, Eq)

data Pair a b = Pair a b

data Tree a =
  Leaf |
  Node (Tree a) a (Tree a) deriving stock (Show, Functor)

data Void

newtype Age = Age Int deriving stock (Show, Eq) deriving newtype (Num)
newtype Parser a = Parser {run :: String -> Maybe (a, String)}

type Name = String
type Table v = [(Name, v)]
```

- The constructors are in braces, separated by commas. A constructor has
  fields in parentheses, fields with names in braces, or none. An operator
  constructor stands between its fields: `data E { Int :+: Int }`.
- `data Person { name: String }` is short for one constructor with the name
  of the type, and so is `data Pair<a, b>(a, b)`. With the `<a, b>` of the
  head a type has parameters; one can have a kind, `<f: Type -> Type>`.
- `newtype` is a type with exactly one constructor and one field, which costs
  nothing at run time. `type` is another name for a type.
- `!` in front of a type makes a field strict.

### Records

```curly
data City deriving Show { name: String, zip: Int }
data Person deriving Show { name: String, age: Int, city: City }

let ann = Person { name = "ann", age = 30, city = City { name = "Bern", zip = 3000 } }

fn make(name: String, age: Int, city: City): Person = Person { name, age, city }
fn birthday(p: Person): Person = { ...p, age = p.age + 1 }
fn move(p: Person, zip: Int): Person = { ...p, city.zip = zip, age = p.age }
fn greet(p: Person): String = p.name ++ " from " ++ p.city.name
let ages = map(p => p.age, [ann])
```

```haskell
data City = City {name :: String, zip :: Int} deriving stock (Show)
data Person = Person {name :: String, age :: Int, city :: City} deriving stock (Show)

ann = Person {name = "ann", age = 30, city = City {name = "Bern", zip = 3000}}

make :: String -> Int -> City -> Person
make name age city = Person {name, age, city}
birthday :: Person -> Person
birthday p = p {age = p.age + 1}
move :: Person -> Int -> Person
move p zip = p {city = p.city {zip = zip}, age = p.age}
greet :: Person -> String
greet p = p.name ++ " from " ++ p.city.name
ages = map (\p -> p.age) [ann]
```

- Types are given with `:`, values with `=`.
- `{ ...p, field = value }` is a copy of `p` with other values in some
  fields; a path such as `city.zip` reaches into a field. `name` alone is
  short for `name = name`.
- `p.name` reads a field. Different types can have fields of the same name,
  as `City` and `Person` above. There are no methods: `xs.map(f)` is the
  field `map` of `xs`.
- A field is also a function of its name, as in Haskell: `age(p)` is
  `p.age`. A module therefore cannot define a function or a value with the
  name of a field of one of its records (GHC: `Multiple declarations`), and
  a definition with the name of a field of an imported record clashes with
  it where the name is used (`Ambiguous occurrence`), unless the import
  leaves the field out.
- An update of a field whose name two record types share, such as
  `{ ...p, name = "bob" }` here, is a problem if both fields are in scope
  under that name, and for two types of one module they always are. Without
  a signature that gives the type of the record GHC rejects the update as
  ambiguous. With one it accepts the update and warns under `-Wall` that a
  future version will not (`-Wambiguous-fields`); no annotation takes the
  warning away, and `hint/ambiguous-field` explains it. Reading a field,
  building a record and matching one are not affected. The ways around it:
  - give the fields that are updated names of their own, `cityName` and
    `personName`;
  - define the two types in different modules, and where both are needed
    import one of the modules with `as` only, so that one field alone has
    the plain name (after `import Places as P`, `{ ...c, P.name = "Bern" }`
    updates the other one);
  - build the record anew: `City { name = "Bern", zip = c.zip }`.
- A function body that is an update needs the `=`: `fn f(p) = { ...p, a = 1 }`.
- There are no anonymous records (`syntax/object-literal`).

### Deriving

`deriving` is part of the head, in front of the braces. The classes are a list
without parentheses.

| | |
|---|---|
| `deriving Show, Eq` | the instances GHC can write |
| `deriving newtype Num` | those of the type inside a `newtype` |
| `deriving anyclass ToJSON` | an empty instance, for classes with defaults |
| `deriving (Semigroup, Monoid) via Sum<Int>` | those of another type with the same representation |
| `instance deriving Show<T<a>> where Show<a>` | as a declaration of its own |

### Constructors with their own types

A constructor can have type parameters and constraints of its own, or give
the result type (a GADT). One that gives its result type takes no list of
type parameters (`syntax/constructor-result`): the type variables of its
fields and of its result need no declaration, as `a` in `If` below.

```curly
data Expr<a> {
  IntE(Int): Expr<Int>,
  BoolE(Bool): Expr<Bool>,
  If(Expr<Bool>, Expr<a>, Expr<a>): Expr<a>,
}

data Printable { Printable<a>(a) where (Show<a>) }

fn eval<a>(e: Expr<a>): a = match (e) {
  IntE(n) -> n
  BoolE(b) -> b
  If(c, t, f) -> if (eval(c)) eval(t) else eval(f)
}
```

```haskell
data Expr a where
  IntE :: Int -> Expr Int
  BoolE :: Bool -> Expr Bool
  If :: Expr Bool -> Expr a -> Expr a -> Expr a

data Printable = forall a. Show a => Printable a

eval :: forall a. Expr a -> a
eval e = case (e) of
  IntE n -> n
  BoolE b -> b
  If c t f -> if (eval c) then eval t else eval f
```

## Types

| curly | Haskell | |
|---|---|---|
| `Int`, `[a]`, `(a, b)` | the same | |
| `Unit` | `()` | the unit type; its one value is `Unit` too |
| `Map<k, v>`, `m<a>` | `Map k v`, `m a` | |
| `a -> b` | `a -> b` | a function |
| `(a, b) -> c` | `a -> b -> c` | a function of two parameters |
| `((a, b)) -> c` | `(a, b) -> c` | a function of a pair |
| `a -> (b -> c)` | `a -> b -> c` | a function that returns one |
| `forall<a> a -> a` | `forall a. a -> a` | |
| `Show<a> => a -> String` | `Show a => a -> String` | inside of a type |
| `Proxy<True>`, `Vec<3, a>`, `'[Int, Bool]` | `Proxy True`, ... | types from values |
| `'[a, ...as]` | `a ': as` | a list of types with its rest |
| `a ~ b` | the same | equal types |
| `(e : T)` | `(e :: T)` | an expression with its type |

- `a -> b -> c` is an error (`syntax/arrow-chain`): write `(a, b) -> c`, or
  `a -> (b -> c)`. Both mean the same to GHC. `() -> c` is an error
  (`syntax/unit-function-type`): there is no function without parameters, and
  a function that takes the unit value is `Unit -> c`.
- A `<` directly after a name opens type arguments. In an expression that
  makes `a<b` an error; write `a < b`.
- Constraints of a function or an instance go in `where`.

### The unit type

`Unit` is the type with one value, and that value is written `Unit` too. It
is Haskell's `()`: `IO<Unit>` is `IO ()`, and `pure(Unit)` is `pure ()`. An
action without a result has the type `IO<Unit>`.

```curly
fn report(r: Either<String, Unit>): IO<Unit> = match (r) {
  Left(why) -> putStrLn(why)
  Right(Unit) -> pure(Unit)
}
```

- `()` is an error in all three places, a type, a value and a pattern
  (`syntax/unit`). Only the promoted value inside of a type is
  written `'()`.
- The name is reserved: a type, a class or a constructor cannot be called
  `Unit`, and it is not in an import or export list (`syntax/unit-name`). A
  `Unit` that a Haskell module defines is written with its module, `M.Unit`,
  or with backticks, `` `Unit` ``.
- The messages of GHC say `()`. `curly diag` and the language server show the
  types in them in curly notation, as `Unit`.

## Classes and instances

```curly
class Pretty<a> where Show<a> {
  fn pretty(x: a): String = show(x)
  fn prettyList(xs: [a]): String
  let separator: a
}

data Tree<a> deriving Show { Leaf, Node(Tree<a>, a, Tree<a>) }

instance Pretty<Int> {
  fn prettyList(xs) = concatMap(pretty, xs)
  let separator = 0
}

instance Show<Tree<a> -> Bool> where Show<a> {
  fn show(_) = "<function>"
}

class Marker<a>
instance Marker<Int>
```

```haskell
class Show a => Pretty a where
  pretty :: a -> String
  pretty x = show x
  prettyList :: [a] -> String
  separator :: a

data Tree a = Leaf | Node (Tree a) a (Tree a) deriving stock (Show)

instance Pretty Int where
  prettyList xs = concatMap pretty xs
  separator = 0

instance Show a => Show (Tree a -> Bool) where
  show _ = "<function>"

class Marker a
instance Marker Int
```

- The members of a class are `fn` with their types, with a body if there is a
  default, and `let name: T` for values and for members whose type is a
  synonym.
- Superclasses, and the constraints of an instance, are in `where`.
- A class or instance without members has no braces.
- The type variables of the class head are not bound again by a member.
- In an instance the types can be left out; with them the member has to have
  that type.

### Type families

```curly
type family Elem<c> { Elem<[a]> = a }

class Container<f> {
  type Key<f>
  let empty: f
  fn find(x: f, k: Key<f>): Maybe<Key<f>>
}

instance Container<[Int]> {
  type Key<[Int]> = Int
  let empty = []
  fn find(xs, k) = if (elem(k, xs)) Just(k) else Nothing
}
```

```haskell
type family Elem c where
  Elem [a] = a

class Container f where
  type Key f
  empty :: f
  find :: f -> Key f -> Maybe (Key f)

instance Container [Int] where
  type Key [Int] = Int
  empty = []
  find xs k = if (elem k xs) then Just k else Nothing
```

A `type family` lists all its equations between the braces. A family that
other modules add to is the associated `type` of a class, as `Key` above.
`type instance F<Int> = Bool` adds an equation to an open family of a Haskell
module, such as `Rep` of `GHC.Generics`; there are no data families
(`syntax/data-family`).

## Attributes

An attribute stands in front of a declaration, before `export`:

| | |
|---|---|
| `@inline`, `@noinline`, `@inlinable` | on a function |
| `@specialize((Int) -> Int)` | on a function: a version for a type |
| `@deprecated("text")` | on a declaration of the top level |
| `@minimal(pretty \| prettyList)` | on a class |
| `@overlapping`, `@overlappable`, `@overlaps` | on an instance |
| `@role(nominal, _)` | on a data type |
| `@unpack` | in front of the type of a strict field: `x: @unpack !Int` |
| `@foreign("header.h name")` | a C function, as a `fn` or as a `let` with a type |

### Foreign functions

```curly
import Data.Int { Int32 }

@foreign("math.h sin") fn csin(x: Double): Double
@foreign("stdlib.h abs") fn cabs(x: Int32): IO<Int32>
```

```haskell
import Data.Int (Int32)
foreign import ccall "math.h sin" csin :: Double -> Double
foreign import ccall "stdlib.h abs" cabs :: Int32 -> IO Int32
```

The function has a type and no body. A function whose result is not an `IO`
type is taken to be pure. Other forms of foreign declarations belong in a
Haskell module.

## Template Haskell

```curly
import Language.Haskell.TH { Exp, Q }

data Point { x: Int, y: Int }

fn power(n: Int): Q<Exp> =
  if (n == 0) [| _ => 1 |] else [| x => x * $(power(n - 1))(x) |]
```

| | |
|---|---|
| `$(e)` | a splice: an expression, a type, or a declaration such as `$(makeLenses(''Point))` |
| `[\| e \|]`, `[t\| T \|]` | quotations of an expression and of a type |
| `'name`, `''Type` | names |
| `[sql\|select 1\|]` | a quasi-quotation; its text is passed on as it is |

`TemplateHaskell` and `QuasiQuotes` are on only in files that use them.

## Line breaks

Statements, declarations and branches are separated by `;`, and a line break
stands for one if both of these hold:

- the line break is not inside `( )` or `[ ]`;
- the line before can end there, and the next line does not continue it.

A line continues the one before if it starts with an operator (`+`, `.`,
`|>`, `=`, `->`, ...), with `.field`, with `,` or a closing bracket, or with
`else`, `where` or `deriving`. A line cannot end with an operator, so a line
that does goes on in the next one. In practice:

```curly
let total = 1
  + 2

let names = [1, 2, 3]
  |> map(show)
  |> concat

let joined = [1, 2] ++
  [3, 4]

fn check(x: Int): String =
  if (x > 0)
    "yes"
  else
    "no"
```

- An opening bracket at the start of a line does not continue the line
  before: the `(` of a call and the `{` of a body stay on its line
  (`syntax/brace-on-new-line`, lint rule `newline-open-paren`). That holds
  for the block of a `try`: a `try` alone at the end of a line is the name,
  and the message says to write `try {`.
- `- b` at the start of a line continues a subtraction, `-b` is a new
  statement (lint rule `newline-prefix-operator`).
- `i++` at the end of a line is the one case of an operator there that ends
  the line: a statement of a block that so far is a name with `++` directly
  behind it, and nothing after that on the line. What it means in other
  languages does not exist, and joined with the next line it would be a
  concatenation nobody wrote, so it is an error at the line break
  (`syntax/expected-expression`, which says `i = i + 1`). The rule looks at
  nothing but these three things. A concatenation that is continued on the
  next line has a blank in front of its `++`, as in `xs ++`, or more than a
  name in front of it: `let ys = xs++`, `f(xs)++`, `p.items++`, `a ++ xs++`.
  Inside `( )` and `[ ]` a line break ends nothing. `i--` is an error
  wherever it stands (`lex/dash-operator`).
- A `?` that takes the result of an action can end a line, and the
  statement ends there, as it does after the operand in front of it. A
  `.field` on the next line still continues it.
- The value of a `return` starts on its line: a `return` at the end of a line
  does not take the next one.
- `catch` and `finally` do not continue a line the way `else` does: the
  clause of a [`try`](#try) begins on the line of the `}` in front of it.
- `as` and `hiding` and the list of an import stay on its line.

## Coming from Haskell

What a Haskell programmer looks for and does not find, with what is there:

| Haskell | curly |
|---|---|
| several equations for a function, guards on them | `match` in the body |
| `where` with definitions | a block; `where` is for constraints |
| `f $ g x`, `(+ 1)`, ``a `div` b`` | `f(g(x))`, `x => x + 1`, `div(a, b)` |
| `case x of { p -> a }` | `match (x) { p -> a }`; `of` is only a reserved word |
| `a /= b` | `a != b` |
| `x & f` from `Data.Function` | `x \|> f`; `&` is still there to import |
| `x : xs` | `[x, ...xs]` |
| `()`, the type and the value | [`Unit`](#the-unit-type) |
| multi-way `if` | `if (a) ... else if (b) ... else ...` |
| `return x` in a monad | `pure(x)`; `return` leaves the function |
| `f <$> g <*> h`, `g >>= f` for the sake of one line | `f(g?, h?)`, `f(g?)`, as statements |
| `when c $ return ()` to skip the rest | `if (c) { return pure(Unit) }` |
| `"n = " ++ show n` | `"n = #{n}"` |
| `mapM`, `forM`, `concatMap` or a recursion with an accumulator, to build a list with a body of statements | `let ys = (for (...) { ... yield e ... })?`, or `let ys = for` where the body runs no action; a comprehension where the body is one value |
| `catch`, `handle`, `finally` around an `IO` action | the statement `try { ... } catch (e: T) { ... } finally { ... }`; the functions are still there, and `bracket` stays a function |
| lazy patterns, view patterns, `RecordWildCards` | a `let`, a guard, the fields by name |
| pattern synonyms, functional dependencies, data families, arrows, CPP, implicit parameters, `MagicHash` | a Haskell module |
| an orphan signature, `name :: T` on its own | types in the head of the function |

The error messages name the curly notation when they meet the Haskell one,
and `curly migrate` and `curly-tools to-hs` are described in
[tooling.md](tooling.md).
