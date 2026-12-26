# A curly tutorial

[English](en.md) · [日本語](ja.md) · [中文](zh.md)

This tutorial teaches curly to a programmer who is at home in a language such
as TypeScript, Rust, Kotlin or Go and wants to write programs that run on
GHC, the Haskell compiler. It assumes no Haskell. The ideas of Haskell that a
curly programmer cannot do without are explained where they first matter:
functions without side effects, actions, `Maybe` and `Either`, type classes,
lazy evaluation.

The chapters build on each other. Each has complete programs, and the output
printed below a program is what it really prints: a test of the repository
compiles and runs every one of them. Notes marked *In Haskell* show the
Haskell that a construct stands for; they are for readers who know that
language, and everybody else can skip them.

The tutorial teaches and does not specify. The reference is
[language.md](../language.md), and where the two differ the reference is
right. The tools are described in [tooling.md](../tooling.md).

## 1. What curly is and how to run it

curly is a notation for Haskell. A `.curly` file is translated, as text, to a
Haskell module, and GHC compiles that module. Nothing of curly is left at run
time: there is no runtime library and no interpreter. The types, the
libraries and the way a program is evaluated are Haskell's. What curly
changes is how a program looks: braces instead of indentation, calls with
parentheses, and the statements `return`, `for`, `while` and `var`.

Two consequences are worth knowing from the first day. Every Haskell library
can be used as it is. And type errors are reported by GHC, not by curly:
curly checks the syntax and warns about some likely mistakes, GHC does the
rest and points at the line and column of the `.curly` file.

### Building the tools

You need GHC and cabal; the tools are tested with GHC 9.6.6 and cabal 3.12,
and [ghcup](https://www.haskell.org/ghcup/) installs both. In a checkout of
this repository:

```sh
cabal build curly
cabal list-bin curly:exe:curly
```

The second command prints where the program `curly` was built. Copy it to a
directory on your `PATH`. From here on the tutorial assumes that `curly` can
be called by its name.

### The first program

Save this as `hello.curly`:

```curly
let main: IO<Unit> = do {
  putStrLn("hello, world")
}
```

```output
hello, world
```

A program starts at `main`. Its type, `IO<Unit>`, says that it is an action
that does input and output and has no interesting result, and `do { ... }`
holds the steps of the action; chapter 6 explains what that means. `putStrLn`
prints a line.

`curly check hello.curly` reads the file and reports what is wrong with it,
without writing anything. For a file that is right it prints nothing. Now
leave out the parentheses of the call, as Haskell would write it:

```curly-error
let main: IO<Unit> = do {
  putStrLn "hello, world"
}
```

```diagnostic
hello.curly:2:12: error: [syntax/juxtaposition]
    juxtaposition is not function application: a call is written `f(x)`, with several arguments `f(a, b)`
  |
2 |   putStrLn "hello, world"
  |            ^^^^^^^^^^^^^^
```

Every message of curly has this shape: the file, the line and the column, the
word `error` or `warning`, the name of the rule in brackets, and a sentence
that says what to write instead.

### Running a file

curly itself never runs a program. There are two ways from a `.curly` file to
a running program, and real projects use both.

The first is to let GHC call curly. Copy the program to a file `hello.hs` and
put one line in front of it:

```text
{-# OPTIONS_GHC -F -pgmF curly #-}
let main: IO<Unit> = do {
  putStrLn("hello, world")
}
```

That line tells GHC to pass the file through the program `curly` before
compiling it. The file can then be run as a script, or compiled:

```sh
runghc hello.hs
ghc hello.hs && ./hello
```

The second way is to translate first and compile afterwards. `curly build`
translates every `.curly` file below the directory `src` to a Haskell file
below `gen`:

```sh
mkdir src
cp hello.curly src/Main.curly
curly build
ghc -outputdir build gen/Main.hs -o hello
./hello
```

```text
src/Main.curly -> gen/Main.hs
curly: 1 file(s) translated, 1 written, 0 unchanged, 0 removed
[1 of 2] Compiling Main             ( gen/Main.hs, build/Main.o )
[2 of 2] Linking hello
hello, world
```

The file in `gen` is made for GHC, not for reading. GHC names
`src/Main.curly` in its messages although it compiles `gen/Main.hs`: the
translation records where every piece came from.

A program of several files is built with cabal, in one of these two ways;
chapter 11 shows a complete project. Until then every example is a single
file that either method runs.

## 2. Values and types

`let` gives a value a name.

```curly
let width = 4
let height: Int = 3

let main: IO<Unit> = do {
  let area = width * height
  let ratio: Double = 4 / 3
  print((area, width > height, 'x'))
  print((div(area, 5), mod(area, 5), 2 ^ 64))
  print(fromIntegral(area) * ratio)
  print((round(ratio) : Int))
  print(area == 12 && not(area != 12))
}
```

```output
(12,True,'x')
(2,2,18446744073709551616)
16.0
1
True
```

A `let` can stand at the top of a file or inside a function. The type can be
written behind the name, as for `height`; where it is left out, GHC works it
out. That holds everywhere in curly: types are always checked, and written
where they help the reader.

A name stands for one value for as long as it exists. Nothing can change
`width` afterwards. What looks like assignment in chapter 7, `var`, does not
need memory that changes either.

| Type | Values | |
|---|---|---|
| `Int` | `42`, `-7`, `1_000_000`, `0xff` | a machine integer, 64 bits |
| `Integer` | `2 ^ 64` | an integer of any size |
| `Double` | `1.5`, `2.0e-3` | floating point |
| `Bool` | `True`, `False` | |
| `Char` | `'a'`, `'\n'` | one Unicode character |
| `String` | `"text"` | a list of characters |
| `[Int]` | `[1, 2, 3]` | a list; all elements have the same type |
| `(Int, String)` | `(1, "one")` | a tuple |
| `Unit` | `Unit` | "unit", the type with one value, where other languages have `void` |

Types and constructors such as `True` start with an upper case letter, values
and functions with a lower case one. This is a rule, not a convention.

Three things in the program differ from most languages:

- Numbers are never converted silently. `area * ratio` is a type error,
  because one is an `Int` and the other a `Double`; `fromIntegral` converts
  an integer, and `round`, `floor` and `truncate` go the other way. A literal
  has no fixed type: `4 / 3` is a `Double` because a `Double` is asked for.
- `/` divides fractional numbers only. Integers are divided by the function
  `div`, with the remainder `mod`, and these are called like every function.
- "Not equal" is `!=`, and "not" is the function `not`. There is no prefix
  `!`.

`(round(ratio) : Int)` is an expression with its type; the parentheses belong
to the notation. `round` can return any integer type, so the annotation says
which one is meant. `print` prints any value that has a text form.

### Strings

```curly
let main: IO<Unit> = do {
  let name = "Ada"
  let age: Int = 36
  putStrLn("name: " ++ name)
  putStrLn("${name} is #{age}; next year #{age + 1}")
  putStrLn(show(length(name)) ++ " letters, reversed: " ++ reverse(name))
  let letter = """
    Dear ${name},
      this costs $5 and has "quotes".
    """
  putStrLn(letter)
}
```

```output
name: Ada
Ada is 36; next year 37
3 letters, reversed: adA
Dear Ada,
  this costs $5 and has "quotes".
```

`++` joins two strings, or two lists of any kind: a `String` is a list of
`Char`, and every list function, such as `length` and `reverse`, works on it.

`${...}` in a string inserts the value of an expression, which has to be a
string itself. `#{...}` shows a value: it inserts what `show` makes of it,
and `show` is the function that turns a value into its text. So a string
goes into `${}` and a number, or any other value with a text form, into
`#{}`. Swapping the two is reported: a number in `${}` is no string, and a
string in `#{}` would appear with its quotes. Chapter 14 shows both
messages. `#{}` is `show` and nothing else. There are no format specifiers: the number
0.01 appears as `1.0e-2`. A `$` or a `#` that is not followed by `{` is an
ordinary character.

A string between `"""` goes over several lines. The line break after the
opening quotes, the one before the closing quotes and the indentation that
all lines share are not part of it.

## 3. Functions

```curly
fn square(x: Int): Int = x * x

fn hypotenuse(a: Double, b: Double): Double {
  let squares = a * a + b * b
  sqrt(squares)
}

fn describe(name: String, n: Int): String =
  if (n < 0) "${name} is negative" else "${name} squared is #{square(n)}"

let main: IO<Unit> = do {
  putStrLn(describe("seven", 7))
  print(hypotenuse(3, 4))
}
```

```output
seven squared is 49
5.0
```

The type of a parameter follows its name, the type of the result follows the
parameter list. The body is `=` and one expression, or a block in braces. The
value of a block is its last expression: there is no `return` at the end of
`hypotenuse`. (`return` exists and leaves a function early; see chapter 7.)
`if (c) a else b` is an expression, like the `c ? a : b` of other languages,
which curly does not have.

The order of the definitions in a file does not matter. The types can be left
out, `fn square(x) = x * x`, and GHC then finds the most general type; but a
function that states its result type has to state the types of all its
parameters. Give the functions at the top of a file their types: error
messages are much better when GHC knows what you meant.

A call is the name directly followed by the arguments in parentheses, with
the `(` on the same line as the name.

### Functions are values

A function can be passed to a function, stored in a list, and returned. A
function without a name is written with `=>`.

```curly
fn twice(f: Int -> Int, x: Int): Int = f(f(x))

let main: IO<Unit> = do {
  let addTen = x => x + 10
  print(twice(addTen, 1))
  print(map(f => f(5), [addTen, negate, x => x * 2]))
  print(filter(even, [1, 2, 3, 4, 5, 6]))
  print(zipWith((a, b) => a * b, [1, 2, 3], [10, 20, 30]))
  print(foldr((+), 0, [1, 2, 3, 4]))
}
```

```output
21
[15,-5,10]
[2,4,6]
[10,40,90]
10
```

`Int -> Int` is the type of a function from `Int` to `Int`; one of two
parameters has the type `(Int, Int) -> Int`. `x => x + 10` is a function of
one parameter and `(a, b) => a * b` one of two. The body of a lambda extends
as far to the right as it can.

An operator in parentheses, `(+)`, is an ordinary function. The reverse does
not exist: a named function is never written between its arguments, and an
operator with one argument missing (Haskell's "section") is a lambda,
`x => x - 1`.

### Currying and partial application

A function of two parameters is really a function of one parameter that
returns a function of the other. `f(a, b)` gives both arguments at once.
Giving fewer is not an error: it yields a function that waits for the rest.

```curly
fn add(x: Int, y: Int): Int = x + y

let main: IO<Unit> = do {
  let increment = add(1)
  print(increment(41))
  print(map(add(100), [1, 2, 3]))
  print(map(max(3), [1, 5, 2, 8]))
  let prices = [("tea", 3), ("cake", 5)]
  print(map(((name, price)) => "${name}: #{price}", prices))
}
```

```output
42
[101,102,103]
[3,5,3,8]
["tea: 3","cake: 5"]
```

This is called partial application, and it is why the standard functions take
"the data" last: `map(f)` is a function on lists, `filter(even)` one that
keeps the even numbers. It also explains two surprises.

A call with too few arguments is not reported at the call. Its result is a
function, and the complaint comes from the place that wanted a number and
found a function.

A pair in parentheses is one argument: `f(a, b)` passes two arguments,
`f((a, b))` one tuple. Lambdas are the same: `(a, b) => ...` takes two
arguments and `((a, b)) => ...` takes one pair apart, which is what a `map`
over a list of pairs needs, as in the last line above.

> *In Haskell:* `f(a, b)` is `f a b`, `add(1)` is `add 1`, `f((a, b))` is
> `f (a, b)`, and the type `(Int, Int) -> Int` is `Int -> Int -> Int`.

### Pipes and composition

Nested calls read from the inside out. The pipe turns them around: `x |> f`
is `f(x)`, and `x |> f(a)` is `f(a, x)`; the value on the left becomes the
last argument.

```curly
import Data.Char { toUpper }
import Data.List { sortOn }

fn shout(s: String): String = map(toUpper, s) ++ "!"

let main: IO<Unit> = do {
  let scores = [("ann", 82), ("bob", 55), ("cy", 91), ("di", 67)]
  let best = scores
    |> filter(((_, s)) => s > 60)
    |> sortOn(((_, s)) => -s)
    |> map(fst)
    |> take(2)
  print(best)
  let loud = shout . reverse
  putStrLn(loud("olleh"))
}
```

```output
["cy","ann"]
HELLO!
```

`import Data.Char { toUpper }` brings one name of the module `Data.Char` into
scope; chapter 11 has the other forms. The functions used without an import
come from the `Prelude`, the module every file imports automatically.

`f . g`, with spaces around the dot, is composition: apply `g`, then `f`. A
dot without spaces is field access (chapter 5). Because the piped value comes
last, `n |> div(2)` is `div(2, n)`; curly warns about that one.

### Generic functions

A function that works for every type has type variables, in lower case.

```curly
fn swap<a, b>(pair: (a, b)): (b, a) = (snd(pair), fst(pair))

fn largest<a>(x: a, y: a, z: a): a where Ord<a> = max(x, max(y, z))

fn label<a>(name: String, x: a): String where Show<a> = "${name} = #{x}"

let main: IO<Unit> = do {
  print(swap((1, "one")))
  print(largest(3, 9, 4))
  putStrLn(largest("pear", "apple", "quince"))
  putStrLn(label("pair", (True, 'x')))
  print(read<Int>("42") + 1)
}
```

```output
("one",1)
9
quince
pair = (True,'x')
43
```

`<a, b>` after the name lists the type variables; the list can be left out.
`swap` can only move the two components around, because it knows nothing
about their types. `largest` has to compare, and says so: `where Ord<a>`
restricts `a` to types that have an order. `Ord` and `Show` are type classes,
the subject of chapter 9. Until then read `where Show<a>` as "for every `a`
that can be shown", and remember `Eq` for `==`, `Ord` for `<`, `Show` for
`show` and `Num` for arithmetic.

Type arguments are written with `<` and `>` everywhere: in types
(`Maybe<Int>`, `Map<String, Int>`) and in a call that has to say which type
it means, as `read<Int>("42")`. The `<` follows the name without a space; a
comparison has a space in front of it, `a < b`.

## 4. Data types and pattern matching

`data` declares a type by listing the forms its values can take. Each form
has a name, the constructor, and can carry values.

```curly
data Shape deriving Show, Eq {
  Circle(Double),
  Rect(Double, Double),
  Dot,
}

fn area(shape: Shape): Double = match (shape) {
  Circle(r) -> pi * r * r
  Rect(w, h) -> w * h
  Dot -> 0
}

let main: IO<Unit> = do {
  let shapes = [Circle(1), Rect(2, 3), Dot]
  print(shapes)
  print(map(area, shapes))
  print(Rect(2, 3) == Rect(2, 3))
}
```

```output
[Circle 1.0,Rect 2.0 3.0,Dot]
[3.141592653589793,6.0,0.0]
True
```

A `Shape` is a circle with a radius, a rectangle with two sides, or a dot.
Rust calls this an enum whose variants carry data, Swift an enum with
associated values; TypeScript models it as a union of tagged objects, Kotlin
as a sealed class. A constructor builds a value like a function, `Circle(1)`,
or stands alone if it carries nothing, `Dot`.

`match` takes a value apart. A branch has a pattern on the left of `->` and a
result on the right; the first branch whose pattern fits is taken, and the
names in the pattern stand for the parts of the value. `match` is an
expression, here the whole body of `area`.

`deriving Show, Eq` asks GHC to write two pieces of code for the type: `Show`
is what `print` needs, `Eq` is `==`. Without it `print(shapes)` does not
compile.

A match should cover every form. If a branch is missing, GHC accepts the
program but warns, provided warnings are on, which every project should do
with the option `-Wall`. Here is the warning as `curly diag` prints it, a
tool of chapter 13 that shows GHC's messages in curly's notation:

```curly-error
data Shape { Circle(Double), Rect(Double, Double), Dot }

fn area(shape: Shape): Double = match (shape) {
  Circle(r) -> pi * r * r
  Rect(w, h) -> w * h
}

let main: IO<Unit> = print(area(Dot))
```

```curly-diag
shapes.curly:3:33: warning: [GHC-62161] [-Wincomplete-patterns]
    Pattern match(es) are non-exhaustive
    In a `match`: Patterns of type ‘Shape’ not matched: Dot
  |
3 | fn area(shape: Shape): Double = match (shape) {
  |                                 ^^^^^^^^^^^^^^^...
```

Ignore the warning, and the program stops with an error when `area` meets a
`Dot`. Heed it: the compiler tells you which case you forgot, also months
later when somebody adds a constructor.

### Patterns

Numbers, strings, tuples and lists can be matched too; patterns nest; `_`
fits anything.

```curly
fn describe(n: Int): String = match (n) {
  0 -> "zero"
  1, 2, 3 -> "small"
  _ | n < 0 -> "negative"
    | even(n) -> "even"
    | otherwise -> "odd"
}

fn total(xs: [Int]): Int = match (xs) {
  [] -> 0
  [x, ...rest] -> x + total(rest)
}

fn classify(point: (Int, Int)): String = match (point) {
  (0, 0) -> "origin"
  (x, 0) -> "on the x axis at #{x}"
  whole@(x, y) | x == y -> "on the diagonal: #{whole}"
  _ -> "somewhere"
}

let main: IO<Unit> = do {
  putStrLn(unwords(map(describe, [0, 2, -5, 10, 11])))
  print(total([1, 2, 3, 4]))
  putStrLn(classify((3, 0)) ++ "; " ++ classify((4, 4)))
}
```

```output
zero small negative even odd
10
on the x axis at 3; on the diagonal: (4,4)
```

- `1, 2, 3 -> ...` is one branch for several patterns.
- A `|` after a pattern starts a guard, a condition that has to hold as well.
  If no guard of a branch holds, the next branch is tried. `otherwise` is
  `True`.
- `[]` is the empty list, `[x, ...rest]` a first element and the rest,
  `[x, y]` a list of exactly two elements.
- `whole@(x, y)` names the value and its parts, with no spaces around `@`.

`total` shows how a list is processed without a loop: a list is empty or an
element followed by a list, and the function calls itself for the rest.
Recursion is the basic tool. Chapter 7 has `for`, which often reads better,
and in practice a library function such as `sum` does the work.

A function is defined once. Where Haskell writes several equations for a
function, curly has one `fn` with a `match` in its body.

### `Maybe` and `Either`

There is no `null`. A value that can be missing has the type `Maybe<a>`,
which the standard library defines as

```curly
data Maybe<a> { Nothing, Just(a) }
```

A `Maybe<Int>` is `Nothing` or `Just(n)`, and the compiler makes sure that
nobody uses the number without looking which of the two it is.

```curly
import Data.Maybe { fromMaybe, mapMaybe }

fn safeDiv(a: Int, b: Int): Maybe<Int> = if (b == 0) Nothing else Just(div(a, b))

fn sign(m: Maybe<Int>): String = if (let Just(n) = m, n > 0) "positive" else "other"

fn half(n: Int): Either<String, Int> =
  if (even(n)) Right(div(n, 2)) else Left("#{n} is odd")

let main: IO<Unit> = do {
  let ages = [("ann", 31), ("bob", 27)]
  print((safeDiv(7, 2), safeDiv(7, 0)))
  print((lookup("bob", ages), lookup("cy", ages)))
  print(fromMaybe(0, lookup("cy", ages)))
  print(mapMaybe(name => lookup(name, ages), ["ann", "zed", "bob"]))
  putStrLn(sign(safeDiv(7, 2)))
  print((half(10), half(5)))
  print((mapM(half, [2, 4]), mapM(half, [2, 3, 5])))
}
```

```output
(Just 3,Nothing)
(Just 27,Nothing)
0
[31,27]
positive
(Right 5,Left "5 is odd")
(Right [1,2],Left "3 is odd")
```

`lookup` searches a list of pairs and returns a `Maybe`. `fromMaybe` supplies
a value for `Nothing`, and `mapMaybe` keeps the results that exist.

The condition of `sign` shows that `if` can match: `let Just(n) = m` holds if
`m` has that form, and `n` can be used in the conditions after it and in the
branch. Guards of a `match` take the same conditions.

`Either<e, a>` is `Left(e)` or `Right(a)`. By convention `Right` holds the
result that was wanted and `Left` says what went wrong. `mapM(half, xs)`
applies `half` to every element and gives `Right` with all results, or the
first `Left`. Chapter 10 returns to errors.

### Types with parameters, `newtype` and `type`

```curly
data Tree<a> deriving Show { Leaf, Node(Tree<a>, a, Tree<a>) }

newtype UserId(Int) deriving Show, Eq

type Scores = [(UserId, Int)]

fn insert<a>(x: a, tree: Tree<a>): Tree<a> where Ord<a> = match (tree) {
  Leaf -> Node(Leaf, x, Leaf)
  Node(left, y, right) | x < y -> Node(insert(x, left), y, right)
                       | x > y -> Node(left, y, insert(x, right))
                       | otherwise -> tree
}

fn toList<a>(tree: Tree<a>): [a] = match (tree) {
  Leaf -> []
  Node(left, x, right) -> toList(left) ++ [x] ++ toList(right)
}

fn winners(scores: Scores): [UserId] = [user | let (user, points) in scores, points >= 50]

let main: IO<Unit> = do {
  print(toList(foldr(insert, Leaf, [5, 2, 8, 2, 1])))
  print(insert("b", insert("a", Leaf)))
  print(winners([(UserId(1), 40), (UserId(2), 70)]))
}
```

```output
[1,2,5,8]
Node Leaf "a" (Node Leaf "b" Leaf)
[UserId 2]
```

A type can have parameters, like `Maybe`, and refer to itself, like `Tree`.
`insert` does not change the tree it is given: it returns a new tree that
shares the untouched parts with the old one. All data in curly is immutable
in this way, and the standard collections work on the same principle.

`newtype` declares a type with one constructor and one field. It costs
nothing at run time and keeps a `UserId` from being confused with any other
`Int`. `type` only gives an existing type a second name.

## 5. Records

A constructor whose fields have names is a record.

```curly
data Address deriving Show { street: String, town: String }

data Person deriving Show { name: String, age: Int, address: Address }

fn greeting(p: Person): String = "${p.name} from ${p.address.town}"

fn birthday(p: Person): Person = { ...p, age = p.age + 1 }

fn moveTo(town: String, p: Person): Person = { ...p, address.town = town }

fn isAdult(p: Person): Bool = match (p) {
  Person { age } | age >= 18 -> True
  _ -> False
}

let main: IO<Unit> = do {
  let address = Address { street = "1 Main St", town = "Bern" }
  let ann = Person { name = "Ann", age = 17, address }
  putStrLn(greeting(ann))
  let older = birthday(ann)
  print((ann.age, older.age, isAdult(ann), isAdult(older)))
  print(moveTo("Basel", older))
}
```

```output
Ann from Bern
(17,18,False,True)
Person {name = "Ann", age = 18, address = Address {street = "1 Main St", town = "Basel"}}
```

- `data Person { name: String, ... }` declares a type with one constructor of
  the same name. In a declaration a field has `:` and its type, in a value
  `=` and its value. Where a variable has the name of the field, the value
  can be left out, as `address` in `ann`.
- `p.name` reads a field and `p.address.town` reaches through two records.
  There are no spaces around this dot.
- `{ ...p, age = p.age + 1 }` is a copy of `p` with another value in one
  field. `p` is unchanged, as the output for `ann.age` shows. A path such as
  `address.town` updates a field of a field.
- A pattern names the fields it needs: `Person { age }` binds the variable
  `age`, and `Person { age = a }` would bind `a`.

A function whose whole body is an update needs the `=`, as `birthday` has it;
without it the braces would be a block.

There are no methods. `xs.map(f)` does not call `map` on `xs`: it reads a
field named `map`, and GHC answers that there is none. Functions are called
as functions, `map(f, xs)`, or with a pipe, `xs |> map(f)`.

A field is also a function of its name: `name(p)` is `p.name`, and
`map(name, people)` gives the names. So a module cannot have a function or a
value called `name` next to a record with that field, and a function called
like a field of a record that is imported clashes with it where the name is
used: GHC reports `Multiple declarations` or an `Ambiguous occurrence`.

### Two records with the same field

Two record types can share a field name. Reading the field, building the
records and matching them work as expected. Updating is the exception.

```curly
data City deriving Show { name: String, zip: Int }

data Country deriving Show { name: String, code: String }

fn label(c: City, k: Country): String = "${c.name} (${k.name})"

fn rename(c: City, new: String): City = City { name = new, zip = c.zip }

let main: IO<Unit> = do {
  let bern = City { name = "Bern", zip = 3000 }
  putStrLn(label(bern, Country { name = "Switzerland", code = "CH" }))
  print(rename(bern, "Berne"))
}
```

```output
Bern (Switzerland)
City {name = "Berne", zip = 3000}
```

`rename` builds the city anew instead of writing `{ ...c, name = new }`. With
two types in scope that both have a field `name`, GHC cannot tell from the
update alone which one is meant. Without a type annotation it rejects the
update as ambiguous; with one it accepts the update but warns, under `-Wall`,
that a future version will not. The ways out: build the record anew as above,
give the fields names of their own (`cityName`, `countryName`), or put the
two types into different modules. A field that only one type has, such as
`zip`, is updated without any of this.

## 6. Blocks and actions

So far `main` was the only place where anything happened. This chapter says
why. It is the one in which curly differs most from the languages you know.

### Functions cannot do anything

A function computes its result from its arguments and does nothing else. It
cannot print, read a file, change a variable that somebody else sees, or ask
for the time. Called twice with the same arguments it gives the same result.
Such functions are called pure, and all functions of the earlier chapters
except `main` were pure.

Programs have to do things all the same, and for that there is a second kind
of value: the action. An action is a description of something to do, such as
"print this line". `IO<a>` is the type of actions that yield a value of type
`a` when they are run: `IO<String>` yields a string, `IO<Unit>` nothing of
interest. Computing `putStrLn("hi")` prints nothing. It is a value of type
`IO<Unit>`, and it prints when it is run.

An action runs in one way only: as a step of a block that is itself run.
A step is a statement, or an action with a `?` behind it inside a statement;
the `?` is the subject of the next sections. The program runs `main`, `main` runs its statements, and so on.

```curly
let main: IO<Unit> = do {
  let hello = putStrLn("hello")
  putStrLn("start")
  hello
  hello
  let actions = [putStrLn("one"), putStrLn("two"), hello]
  putStrLn("the list has #{length(actions)} actions")
  sequence_(reverse(actions))
}
```

```output
start
hello
hello
the list has 3 actions
hello
two
one
```

The first line names an action and prints nothing: "start" comes first.
`hello` then runs twice by standing as a statement twice. Actions can be put
in a list, counted and reversed like other values, and `sequence_` runs the
actions of a list in order.

The benefit is in the types. A function of type `(Int, Int) -> Int` cannot
touch the outside world, and a function that can says so in its result type.
The compiler enforces it: an action can only be run from another action.

### The result of an action

In a block, `let x = action?` runs the action and names what it yields.

```curly
fn countLines(path: String): IO<Int> {
  let text = readFile(path)?
  let n = length(lines(text))
  pure(n)
}

let main: IO<Unit> = do {
  writeFile("notes.txt", "milk\neggs\n")
  appendFile("notes.txt", "tea\n")
  let n = countLines("notes.txt")?
  putStrLn("#{n} lines")
}
```

```output
3 lines
```

The `?` makes a difference that matters. `let n = length(lines(text))` names
a value; nothing happens. `let text = readFile(path)?` runs an action and
names its result:
`readFile(path)` is an `IO<String>`, and `text` is a `String`.

The last statement of a block is its result. The block of `countLines` has to
be an `IO<Int>`, and `n` is only an `Int`; `pure(n)` is the action that does
nothing and yields `n`. In `main` the last statement is a `putStrLn`, which
is an `IO<Unit>` already.

A type behind the name is the type of the result: in `let n: Int = readLn?`
the `Int` is what `n` is, while the action is an `IO<Int>`. `readLn` reads a
line as a value of whatever type is wanted, so here the type also decides
what it reads.

> *In Haskell:* a block is a `do` block, `let x = e?` is `x <- e`, and
> `pure(n)` is what Haskell programs often write as `return n`. curly's
> `return` is something else: see chapter 7.

### A result inside an expression

`let x = action?` gives the result a name. Often that name is used once, in
the next line, and says nothing. An action with a `?` directly behind it
stands for its result, anywhere inside a statement:

```curly
fn measure(what: String, value: Int): IO<Int> {
  putStrLn("measuring the ${what}")
  pure(value)
}

let main: IO<Unit> = do {
  writeFile("notes.txt", "milk\neggs\ntea\n")
  let n = length(lines(readFile("notes.txt")?))
  putStrLn("#{n} lines")
  let area = measure("width", 3)? * measure("height", 4)?
  putStrLn("area: #{area}")
  print(measure("volume", area * measure("depth", 2)?)?)
}
```

```output
3 lines
measuring the width
measuring the height
area: 12
measuring the depth
measuring the volume
24
```

`readFile("notes.txt")` is an action, and `readFile("notes.txt")?` is the
text of the file, a `String`. The line with it is short for these two, with a
name that nobody sees:

```text
let text = readFile("notes.txt")?
let n = length(lines(text))
```

That is all a `?` does: its action becomes a `let` of its own in front of
the statement it is in. So every action that has a `?` runs before its statement
does anything else. Those of one statement run from left to right, and one
that is inside the arguments of another runs first, as the output shows. It
is the order in which the languages you know compute the arguments of a
call.

The `?` touches the action, without a space: `readFile(path)?`. A statement
that is nothing but an action runs as it is and takes no `?`.

Since the action of a `?` runs before the statement, a `?` is an error in a
place where the action is meant to run only in some cases. The right side of
`&&` is such a place:

```curly-error
fn exists(path: String): IO<Bool> = pure(path == "notes.txt")

let main: IO<Unit> = do {
  let path = ""
  if (not(null(path)) && exists(path)?) { putStrLn("found") }
}
```

```diagnostic
exists.curly:5:38: error: [syntax/bind-mark-short-circuit]
    `?` after `&&`: its action would run even when the left side has decided the result. Write `if (a) { … }`, or take the result first with `let x = e?`
  |
5 |   if (not(null(path)) && exists(path)?) { putStrLn("found") }
  |                                      ^
```

In other languages `exists(path)` is not called for an empty path. Here it
would run in any case, and curly asks you to say what you mean. The same
holds after `||`, in a branch of an `if` or a `match` that is used as a
value, and in a list comprehension; each has a message that says what to
write. curly cannot recognise every such place, though: where an operator of
a library looks at its right side only sometimes, a `?` on that side runs
all the same.

A `?` also needs a function that is an action around it. In a function
whose declared result is a plain value, such as `Int` or `Bool`, curly
reports the `?` itself and says what to do: give the function the type of an
action, `IO<Int>`, or let the caller run the action and pass the result. For
other result types GHC reports the type, and `curly diag` names the `?`.

> *In Haskell:* `f(g?)` as a statement is `do { x <- g; f x }`, with a name
> the translator makes up.

### Actions are not functions

`fn` defines a function, and a function has parameters. `main` and `getLine`,
the action that reads a line from the standard input, take none. They are
values, so they are defined with `let` and used without parentheses. The
`do { ... }` behind the `=` is a block that is a value: an action made of
several steps. `getLine()` and `fn main() { ... }`, which other languages
have, are errors that say what to write instead.

A name alone does not run anything. In other languages one expects `let name
= askName()` to call a function and keep the answer. Its nearest relative in
curly gives the action a second name, and GHC rejects the program where a
string is needed and an action is found:

```curly-error
let askName: IO<String> = do {
  putStrLn("What is your name?")
  getLine
}

let main: IO<Unit> = do {
  let name = askName
  putStrLn("hello, ${name}")
}
```

```curly-diag
ask.curly:8:22: error: [GHC-83865]
    • Couldn't match type: IO<String>
                     with: [Char]
      Expected: String
        Actual: IO<String>
    • In the second argument of ‘(<>)’, namely ‘name’
      In the first argument of ‘putStrLn’, namely ‘("hello, " <> name)’
      In the expression: putStrLn ("hello, " <> name)
    curly: `name` is bound with `let name = askName`, which names the action without running it. To run it and bind its result write `let name = askName?`.
  |
8 |   putStrLn("hello, ${name}")
  |                      ^^^^
```

With `let name = askName?` the program asks and greets. Naming an action
without running it is allowed because it is useful, as `hello` at the
beginning of this chapter showed.

### Trailing blocks

Many library functions take an action as their last argument: do this if a
condition holds, do this for every element. A block directly after a call is
passed as one more argument, so that such calls read like statements.

```curly
import Control.Monad { forM_, unless, when }

fn report(verbose: Bool, items: [(String, Int)]): IO<Unit> {
  when(verbose) {
    putStrLn("#{length(items)} items")
  }
  forM_(items) { ((name, count)) =>
    putStrLn("${name}: #{count}")
    when(count == 0) { putStrLn("  (out of stock)") }
  }
  unless(verbose) { putStrLn("done") }
}

let main: IO<Unit> = do {
  report(True, [("nuts", 4), ("bolts", 0)])
  report(False, [])
  mapM_(print, [1, 2])
}
```

```output
2 items
nuts: 4
bolts: 0
  (out of stock)
done
1
2
```

`when(c) { ... }` is the call `when(c, { ... })` of an ordinary function of
the module `Control.Monad`, which runs the block if the condition holds.
`forM_(items) { x => ... }` runs the block for every element; the block
starts with its parameter and `=>`, and since the parameter is a pair here,
it has the double parentheses of chapter 3. `mapM_(f, xs)` is `forM_` with
the arguments the other way round.

Chapter 7 introduces `if` and `for` as statements. They do the job of `when`
and `forM_` and are usually the better choice, because `return`, `break` and
assignments work in them. A `for` can also give the list of what its turns
produce, which is the job of `forM` and `mapM`. Trailing blocks remain the
notation for everything else that takes an action: a new thread, a
transaction, a callback of a library.

### Blocks without actions

A block is also the way to write a longer pure function: some definitions,
then the result. No action is involved, and the type has no `IO`.

```curly
fn priceWithTax(net: Double, rate: Double): Double {
  let tax = net * rate / 100
  fn roundTo(x: Double): Double = fromIntegral((round(x * 100) : Int)) / 100
  roundTo(net + tax)
}

let main: IO<Unit> = print(priceWithTax(19.99, 7.7))
```

```output
21.53
```

A block is read from top to bottom: a `let` can be used only below its
definition. A `fn` can be defined in a block as well, and the definitions next
to it can use it above its own. One thing needs care: `let x = x + 1` does
not make a new `x` from the old one. It defines `x` in terms of itself, which
is never what was meant, and curly reports it as an error
(`lint/shadowing-let`). Give the new value a new name, or use `var` from the
next chapter.

In a pure block only the definitions and the last expression count. A
statement that is just an expression would have its value thrown away, and
with no actions around there is nothing else it could do.

### Lazy evaluation

A value is computed when it is needed and not before. A `let` computes
nothing: it names an expression, which is evaluated when something looks at
its value.

```curly
fn pick(useIt: Bool, value: Int): Int = if (useIt) value else 0

let main: IO<Unit> = do {
  let huge = sum([1 .. 10 ^ 12])
  let broken = div(1, 0)
  print((pick(False, huge), pick(False, broken)))
  print(take(5, [1 ..]))
  print(takeWhile(x => x < 40, map(x => x * x, [1 ..])))
}
```

```output
(0,0)
[1,2,3,4,5]
[1,4,9,16,25,36]
```

`huge` would take minutes to compute and `broken` would stop the program with
a division by zero, but neither is needed, so neither is computed. `[1 ..]`
is the list of all positive integers, of which `take(5, ...)` looks at five.

Laziness is invisible most of the time. It matters in two situations that
come up later: an error hidden in a value appears where the value is used,
not where it was defined (chapter 10), and a long chain of pending
computations can use a lot of memory (chapter 8).

## 7. Control flow

### `if` and `return`

`if (c) a else b` is an expression. As a statement of a block, `if` has
blocks as its branches and can do without `else`. `return e` leaves the
function at once, with `e` as its result.

```curly
fn fee(age: Int, member: Bool): Int {
  if (age < 6) { return 0 }
  let base = if (member) 5 else 8
  if (age < 18) { return base - 2 }
  base
}

fn describe(m: Maybe<Int>): String = match (m) {
  Nothing -> "nothing"
  Just(n) -> {
    if (n < 0) { return "negative" }
    show(n)
  }
}

fn firstLine(path: String, verbose: Bool): IO<String> {
  if (verbose) { putStrLn("reading ${path}") } else { putStrLn("...") }
  let text = readFile(path)?
  if (null(text)) { return pure("(empty)") }
  pure(takeWhile(c => c != '\n', text))
}

let main: IO<Unit> = do {
  print(map(a => fee(a, True), [3, 12, 40]))
  putStrLn(describe(Just(-1)) ++ ", " ++ describe(Just(7)))
  writeFile("empty.txt", "")
  putStrLn(firstLine("empty.txt", True)?)
}
```

```output
[0,3,5]
negative, 7
reading empty.txt
(empty)
```

`return` works in pure functions, as in `fee`, and in the branches of a
`match` that is the body of a function, as in `describe`.

In a function that is an action there is one thing to learn. The result of
`firstLine` is an action of type `IO<String>`, and `return` takes the result
of the function as it is. So it is `return pure("(empty)")`, the action that
yields the string, and not `return "(empty)"`. A function of type `IO<Unit>`
leaves early with `return pure(Unit)`, for which `return` alone is enough. It
is not needed at the end of a function, where the last expression is the
result already; curly warns if you write it there.

`return` leaves the function in which it stands, and a trailing block is a
function of its own. A `return` in the block of `forM_(xs) { x => ... }` only
ends that block for the current element. In `when(c) { return ... }` that is
never what was meant, so curly refuses it:

```curly-error
import Control.Monad { when }

fn firstLine(path: String): IO<String> {
  let text = readFile(path)?
  when(null(text)) { return pure("(empty)") }
  pure(takeWhile(c => c != '\n', text))
}
```

```diagnostic
lines.curly:5:22: error: [syntax/misplaced-return]
    `return` here would only end this block, and the statements after it would still run: write `if (c) { return … }` instead of `when`
  |
5 |   when(null(text)) { return pure("(empty)") }
  |                      ^^^^^^^^^^^^^^^^^^^^^^
```

### `let ... else`

Often a function goes on only if a value has a certain form. `let pattern = e
else { ... }` takes the value apart, and the `else` block, which has to leave
with `return` (or with `break` or `continue` in a loop), deals with every
other form.

```curly
fn parseEntry(line: String): Either<String, (String, Int)> {
  let [key, value] = words(line) else { return Left("two words expected: ${line}") }
  let [(n, "")] = reads(value) else { return Left("not a number: ${value}") }
  if (n < 0) { return Left("negative: ${key}") }
  Right((key, n))
}

let main: IO<Unit> = do {
  print(map(parseEntry, ["apples 3", "apples", "apples three", "apples -3"]))
}
```

```output
[Right ("apples",3),Left "two words expected: apples",Left "not a number: three",Left "negative: apples"]
```

The function reads from top to bottom, and every line goes on with what it
needs or leaves with an error. `reads` parses a value that may be malformed:
it returns a list of possible results, each with the rest of the input, and
`[(n, "")]` is the pattern for exactly one result with nothing left over.

### `for`

`for` runs its body for each element of a collection.

```curly
fn firstLong(limit: Int, items: [String]): Maybe<String> {
  for (let w in items) {
    if (length(w) > limit) { return Just(w) }
  }
  Nothing
}

fn printTable(entries: [(String, Maybe<Int>)]): IO<Unit> {
  for (let (name, value) in entries, let Just(n) = value, n > 0) {
    if (name == "skip") { continue }
    if (name == "stop") { break }
    putStrLn("${name} #{n}")
  }
  putStrLn("end")
}

let main: IO<Unit> = do {
  print(firstLong(4, ["a", "bb", "ccccc", "dddddd"]))
  printTable([("a", Just(1)), ("b", Nothing), ("c", Just(0)), ("skip", Just(5)), ("d", Just(2)),
    ("stop", Just(1)), ("e", Just(9))])
  for (let i in [1 .. 2], let c in "xy") {
    putStrLn("#{i}${[c]}")
  }
}
```

```output
Just "ccccc"
a 1
d 2
end
1x
1y
2x
2y
```

`let pattern in collection` is the generator. The collection can be a list, a
range such as `[1 .. 2]`, a `Maybe`, a set, or a map (its values); there is
no counting loop in three parts. Elements that do not fit the pattern are
skipped. After commas more parts can follow: conditions like the guards of
chapter 4, which skip the elements for which they fail, and further
generators.

`continue` goes on with the next element, `break` ends the loop, and `return`
leaves the function. `firstLong` does that, and it is a pure function.

The three are statements and give no value, and neither does the loop: it
is run for what it does. A function with a result therefore does not end
with a loop. The result stands behind it, as the `Nothing` of `firstLong`
does; where it is missing, GHC reports the type at the `}` of the loop and
`curly diag` says that the result goes behind the loop.

A loop with two generators, like the last one, is still one loop. `break`
ends all of it, not only the inner turns. Where `break` should leave the
inner loop only, write two `for` statements, one inside the other.

### `var` and `while`

`var` declares a variable, and `name = value` assigns to it.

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

fn stats(xs: [Int]): (Int, Int) {
  var total = 0
  var largest = 0
  for (let x in xs) {
    if (x < 0) { continue }
    total = total + x
    if (x > largest) { largest = x }
  }
  (total, largest)
}

fn countdown(from: Int): IO<Unit> {
  var n = from
  while (True) {
    if (n == 0) { break }
    print(n)
    n = n - 1
  }
  putStrLn("lift-off")
}

let main: IO<Unit> = do {
  print((collatz(27), stats([3, -1, 10, 4])))
  countdown(2)
}
```

```output
(111,(17,10))
2
1
lift-off
```

`collatz` and `stats` are pure functions: their types have no `IO`, and they
can be called from anywhere. That is possible because a `var` is not a memory
cell. curly translates an assignment to a new binding of the name for the
rest of the block, and a loop to a function whose parameters are the
variables. The translation of `collatz` is the recursive function a Haskell
programmer writes by hand, and it is as fast.

> *In Haskell:* `collatz` is, in essence, `go start 0` with
> `go n steps | n /= 1 = go (if even n then div n 2 else 3 * n + 1) (steps + 1) | otherwise = steps`.

Because a variable is not a memory cell, it has rules that the variables of
other languages do not have. Chapter 10 adds one more, for the block of a
`try`.

**A variable belongs to its function.** A lambda or a trailing block can read
it and cannot assign to it:

```curly-error
import Control.Monad { forM_ }

fn total(xs: [Int]): IO<Int> {
  var sum = 0
  forM_(xs) { x =>
    sum = sum + x
  }
  pure(sum)
}
```

```diagnostic
total.curly:6:5: error: [syntax/outer-variable]
    `sum` cannot be assigned to here: it is a variable of the code around this block, which gets its own copy: it can be read here but not changed. Let the block return the new value, or use `for` and `if`, which can assign to it, in the place of `forM_` and `when`
  |
6 |     sum = sum + x
  |     ^^^
```

This is the main reason to prefer `for` and `if` to `forM_` and `when`.

**There are no compound assignments.** An assignment is a statement of its
own, and there is neither `+=` nor an increment `i++`:

```curly-error
fn total(xs: [Int]): Int {
  var sum = 0
  for (let x in xs) {
    sum += x
  }
  sum
}
```

```diagnostic
total.curly:4:9: error: [syntax/compound-assignment]
    there are no compound assignments: a variable declared with `var x = …` gets a new value with `x = x + e`; an operator of a library that has this name is applied as a function, `(+=)(a, b)`
  |
4 |     sum += x
  |         ^^
```

**The first value fixes the type.** A variable has one type from its
declaration to the end, and an assignment of another type is an error. Where
the first value leaves the type open, as the `0` of `var total = 0` does, the
first use decides; write the type to say what you mean, `var total: Double =
0`.

**The name is taken.** While a variable is in scope, neither `let` nor `var`
can define its name again.

The condition of a loop can ask the outside world. An action with a `?` in
the condition of a `while` runs before every turn:

```curly
fn size(path: String): IO<Int> = pure(length(lines(readFile(path)?)))

let main: IO<Unit> = do {
  writeFile("log.txt", "")
  var turns = 0
  while (size("log.txt")? < 3) {
    appendFile("log.txt", "turn #{turns}\n")
    turns = turns + 1
  }
  putStr(readFile("log.txt")?)
  print(turns)
}
```

```output
turn 0
turn 1
turn 2
3
```

In the condition of an `if` the action runs once, before the choice, and in
a condition of a `for` it runs for every element that gets that far. An `if`
or a `while` with several conditions takes a `?` in the first one only: the
others are tested only if those before them hold.

### Loops that give a list

A loop whose value is used gives a list. `yield e` in its body adds a value
to that list.

```curly
import Data.Char { isDigit }

fn spread(xs: [Int]): [Int] = for (let x in xs) {
  if (x < 0) { continue }
  yield x
  if (even(x)) { yield x * 10 }
}

fn digitsOf(text: String): ([Int], Int) {
  var others = 0
  let digits = for (let c in text) {
    if (c == '#') { break }
    if (not(isDigit(c))) {
      others = others + 1
      continue
    }
    yield fromEnum(c) - fromEnum('0')
  }
  (digits, others)
}

fn collatz(start: Int): [Int] {
  var n = start
  let steps = while (n != 1) {
    yield n
    n = if (even(n)) div(n, 2) else 3 * n + 1
  }
  steps ++ [1]
}

fn greetAll(names: [String]): IO<[Int]> {
  let sizes = (for (let name in names) {
    putStrLn("hello, ${name}")
    yield length(name)
  })?
  pure(sizes)
}

let main: IO<Unit> = do {
  print(spread([3, -1, 4, 6]))
  print(digitsOf("a1b22#9"))
  print(collatz(6))
  let sizes = greetAll(["ann", "bo"])?
  print(sizes)
  print(sum(for (let n in sizes) { if (odd(n)) { yield n * n } }))
}
```

```output
[3,4,40,6,60]
([1,2,2],2)
[6,3,10,5,16,8,4,2,1]
hello, ann
hello, bo
[3,2]
9
```

Where a loop stands decides whether it gives a list. A `for` or a `while` gives its list where a
value is expected: as the whole body of a function behind `=`, like `spread`;
on the right side of `let` or `var`; and inside an expression,
like the argument of `sum` in the last line of `main`. A loop that is a
statement, as in the sections before, gives none.

A turn of the loop can yield nothing, one value or several, and the values
come out in the order in which they were yielded. `continue` goes on without
a value. `break` ends the loop, which then gives what was yielded so far:
`digitsOf` stops at the `#`. A loop on the right side of a `let` is part of
the block around it, so it can assign to a variable of that block, as
`digitsOf` and `collatz` do. `return` leaves the function there, and the
list is dropped with everything else.

`spread`, `digitsOf` and `collatz` are pure functions, and their loops are
written with `=`. The body of the loop in `greetAll` runs an action in every
turn. Such a loop is an action that gives the list, and its result is taken
with a `?` like that of every action, behind parentheses around the loop.
curly reads this from the body: an expression statement or a `?` makes the
loop an action. Leaving out the `?` where it is needed is an error, and so is
writing one where the loop runs no action:

```curly-error
fn sizes(names: [String]): IO<[Int]> {
  let out = for (let name in names) {
    putStrLn(name)
    yield length(name)
  }
  pure(out)
}
```

```diagnostic
sizes.curly:2:13: error: [syntax/action-in-let]
    this loop runs actions, so its list comes out of an action: write `let ys = (for (…) { … })?`
  |
2 |   let out = for (let name in names) {
  |             ^^^
```

`yield` belongs to the loop. It can stand in a branch of an `if` or a
`match` and in a loop that is a statement inside the first one, and it
cannot stand in a lambda or a trailing block, for the reason that an
assignment cannot. A loop that is a statement has no list to add to:

```curly-error
fn evens(xs: [Int]): [Int] {
  for (let x in xs) {
    if (even(x)) { yield x }
  }
}
```

```diagnostic
evens.curly:3:20: error: [syntax/yield-outside-loop]
    `yield` adds a value to the list a loop gives, and this loop is a statement whose value is not used: give the loop a name, `let ys = for (…) { … }`; a function called `yield` is called with `` `yield`(x) ``
  |
3 |     if (even(x)) { yield x }
  |                    ^^^^^
```

Here the loop is the last statement of a block, and a loop in that place
is still a statement. `fn evens(xs: [Int]): [Int] = for (let x in xs) { ... }` is the
function that was meant. Outside of such a loop `yield` is an ordinary name,
which matters for libraries that have a function of that name.

The loop builds the whole list before it gives it. Chapter 8 shows the list
comprehension, `[x * x | let x in xs, odd(x)]`, which is the shorter
notation when the body would be a single `yield`, and functions like `map`
and `filter`. The loop is for a body with statements: several values in a
turn, variables, `break`, actions.

> *In Haskell:* the list is one more parameter of the loop's function, with
> each value put in front and a `reverse` at the end. For the loop in
> `greetAll`, `forM` or `traverse` is the usual way to write it.

### Branches that do nothing

When an `if` or a `match` is a statement, a branch can be empty. That is
common in a `match` that cares only about some of the cases.

```curly
data Command { Add(Int), Reset, Comment(String) }

fn run(commands: [Command]): Int {
  var acc = 0
  for (let c in commands) {
    match (c) {
      Add(k) -> { acc = acc + k }
      Reset -> { acc = 0 }
      Comment(_) -> { }
    }
  }
  acc
}

let main: IO<Unit> = print(run([Add(2), Comment("again"), Add(2), Reset, Add(5), Add(1)]))
```

```output
6
```

`{ }` is allowed only where the value of the branch is not used. Where it is
used, as in the last statement of an action or on the right of a `let`, the
branch that does nothing is `pure(Unit)`.

The statements of this chapter work in pure functions and in actions alike.
The difference is what the body of a loop can contain. In an action it can
run other actions. In a pure function there is nothing to run, so the body
consists of definitions, assignments, `if`, `match`, the jumps and `yield`: a
pure loop is a computation of its variables and its list. For many loops a
library function says the same in one line (`sum`, `maximum`, `filter`,
`any`); use whichever reads better. The loop is not slower.

## 8. Collections and the standard library

GHC comes with a set of libraries, and a curly program uses them directly.
This chapter tours the parts that nearly every program needs.

### Lists

The list is the everyday sequence. It is a linked list: adding an element at
the front and walking through it are cheap, indexing and appending at the end
are not.

```curly
import Data.List { foldl', intercalate, nub, partition, sort, sortOn }

let main: IO<Unit> = do {
  let xs = [5, 3, 8, 1, 9, 3]
  print((length(xs), sum(xs), maximum(xs), elem(8, xs), any(x => x > 8, xs)))
  print((sort(xs), nub(xs), take(2, xs), drop(4, xs), xs !! 2))
  print(partition(even, xs))
  print([0, ...xs] ++ [10, 11])
  print(([1 .. 5], [2, 4 .. 10], zip("ab", [1 ..])))
  print([x * x | let x in xs, odd(x)])
  print(foldl'((acc, x) => acc * 10 + x, 0, [1, 2, 3]))
  putStrLn(intercalate(", ", sortOn(length, ["ccc", "a", "bb"])))
  print((words("to be  or not"), unwords(["to", "be"]), lines("a\nb")))
}
```

```output
(6,29,9,True,True)
([1,3,3,5,8,9],[5,3,8,1,9],[5,3],[9,3],8)
([8],[5,3,1,9,3])
[0,5,3,8,1,9,3,10,11]
([1,2,3,4,5],[2,4,6,8,10],[('a',1),('b',2)])
[25,9,1,81,9]
123
a, bb, ccc
(["to","be","or","not"],"to be",["a","b"])
```

- `[0, ...xs]` is `xs` with `0` in front, the same notation as the pattern.
- `[1 .. 5]` is a range and `[2, 4 .. 10]` one with a step. Keep the spaces
  around `..`.
- `[x * x | let x in xs, odd(x)]` is a list comprehension: the values of the
  expression for every odd `x` of `xs`. The parts after `|` are those of a
  `for`. Where one expression is not enough, the loop with `yield` of
  chapter 7 builds the list from a body with statements.
- `foldl'` reduces a list to one value, from the left, with an accumulator:
  a loop with one variable. Prefer it to `foldl` without the tick, which
  lazily builds up the whole computation before it starts to calculate, and
  can run out of memory on a long list.
- `xs !! 2` is indexing. If you need it often, a list is the wrong
  collection.

### Maps and sets

`Data.Map` is the dictionary: an ordered map, implemented as a balanced tree.
Like every value it is immutable; "inserting" returns a new map that shares
most of its structure with the old one.

```curly
import Data.Map.Strict as Map { Map }
import Data.Set as Set

fn wordCounts(text: String): Map<String, Int> {
  var counts = Map.empty
  for (let w in words(text)) {
    counts = Map.insertWith((+), w, 1, counts)
  }
  counts
}

let main: IO<Unit> = do {
  let stock = Map.fromList([("nuts", 40), ("bolts", 12)])
  let more = Map.insert("gears", 3, stock)
  print((Map.lookup("nuts", more), Map.lookup("cogs", more), Map.findWithDefault(0, "cogs", more)))
  print((Map.size(stock), Map.size(more), Map.member("gears", more)))
  print(Map.toList(Map.adjust(n => n - 2, "bolts", more)))
  let counts = wordCounts("the cat and the hat and the bat")
  print(counts)
  for (let (word, n) in Map.toList(counts), n > 1) {
    putStrLn("${word}: #{n}")
  }
  print((sum(counts), fmap(n => n * 2, stock)))
  let seen = Set.fromList([3, 1, 3, 2, 1])
  print((Set.toList(seen), Set.member(2, seen)))
}
```

```output
(Just 40,Nothing,0)
(2,3,True)
[("bolts",10),("gears",3),("nuts",40)]
fromList [("and",2),("bat",1),("cat",1),("hat",1),("the",3)]
and: 2
the: 3
(8,fromList [("bolts",24),("nuts",80)])
([1,2,3],True)
```

The imports show the usual way to bring in a library whose names collide with
those for lists (`filter`, `lookup`, `map`). `import Data.Map.Strict as Map`
makes its names available as `Map.insert` and so on, and only in that form.
The braces add names that can also be used plainly: here the type `Map`, so
that a signature can say `Map<String, Int>`.

`Map.lookup` returns a `Maybe`, as lookups do. `Map.insertWith((+), w, 1,
counts)` inserts 1, or adds 1 to what is there. A `for` over a map, like
`sum` and `fmap`, sees its values; for the keys too, loop over `Map.toList`,
which gives the pairs in the order of the keys.

Maps and sets belong to the package `containers`. A single file compiled with
`ghc` finds it without further ado; a project names it in its cabal file
(chapter 11).

### Text

`String` is convenient and wasteful. Real programs use `Text` from the
package `text` for everything that is not a few characters long. To make that
pleasant, a project can decide that string literals are not fixed to
`String`. It says so in a file `curly.toml` in its root directory:

```toml
overloaded-strings = true
```

This is the one setting curly has. The examples of this tutorial that need it
say so in a comment in their first line.

```curly
// curly.toml: overloaded-strings = true
import Data.Text as T { Text }
import Data.Text.IO as TIO

fn initials(name: Text): Text = T.words(name) |> map(T.take(1)) |> T.concat |> T.toUpper

fn describe(name: Text, age: Int): Text = "${name} (#{age})"

let main: IO<Unit> = do {
  let name: Text = "grace brewster hopper"
  TIO.putStrLn(initials(name))
  TIO.putStrLn(describe(T.toTitle(name), 85))
  print((T.splitOn(",", "a,b,,c"), T.length(name), T.strip("  x  ")))
  putStrLn(T.unpack(T.replace("hopper", "HOPPER", name)))
}
```

```output
GBH
Grace Brewster Hopper (85)
(["a","b","","c"],21,"x")
grace brewster HOPPER
```

With the setting on, a literal takes the type its place asks for. The `","`
given to `T.splitOn` is a `Text` because that function wants one, and the
same literal would be a `String` as the argument of `putStrLn`. The functions
of `Data.Text` have the names of the list functions and are therefore
imported with a prefix. `T.pack` and `T.unpack` convert from and to `String`,
and `Data.Text.IO` has input and output for `Text`. The `#{age}` in
`describe` is a `Text` here, as it is a `String` in a `String`; with `${}`
alone it would be `${T.pack(show(age))}`, and that is why the form exists.

The setting has a price. Where nothing asks for a particular type, the
literal alone does not decide it: `length("abc")` is rejected as ambiguous,
because `length` works on any collection. Write `T.length("abc")`, or give
the literal its type, `length(("abc" : String))`.

### Finding functions

The documentation of the libraries is on
[Hackage](https://hackage.haskell.org/package/base), in Haskell notation.
A signature there, `insertWith :: Ord k => (a -> a -> a) -> k -> a -> Map k a
-> Map k a`, describes a function that curly calls as `Map.insertWith(f, key,
value, map)`: the arguments are separated by arrows, the last type is the
result, type arguments are written with spaces where curly has `<>`, and what
stands before `=>` is the `where` clause.

## 9. Type classes

`show` works for numbers, strings, lists and your own types. `==` compares
many types but not functions. `sort` sorts any list whose elements have an
order. Behind each of these stands a type class: a set of functions that a
type can provide.

A class is close to an interface in Go or TypeScript and closer still to a
trait in Rust. The implementation for a type, called an instance, is written
apart from the type, also for types of other people's libraries. And there
are no objects: a class constrains a type variable and is not itself a type.

GHC writes the instances of the most common classes for you when a type says
`deriving`:

| Class | Provides | |
|---|---|---|
| `Show` | `show` | text for people and for debugging |
| `Eq` | `==`, `!=` | |
| `Ord` | `<`, `compare`, `max`, `sort` | constructors are ordered as they are declared, fields from left to right |
| `Enum`, `Bounded` | `succ`, `[a .. b]`, `minBound`, `maxBound` | for types whose constructors have no fields |

```curly
import Data.List { sort, sortOn }

data Suit deriving Show, Eq, Ord, Enum, Bounded { Clubs, Diamonds, Hearts, Spades }

data Card deriving Show, Eq, Ord { rank: Int, suit: Suit }

let main: IO<Unit> = do {
  print([minBound<Suit> .. maxBound])
  print((Hearts > Clubs, succ(Clubs), compare(3, 5)))
  let hand = [Card { rank = 10, suit = Hearts }, Card { rank = 3, suit = Spades },
    Card { rank = 10, suit = Clubs }]
  print(map(c => (c.rank, c.suit), sort(hand)))
  print(map(c => c.rank, sortOn(c => c.suit, hand)))
}
```

```output
[Clubs,Diamonds,Hearts,Spades]
(True,Diamonds,LT)
[(3,Spades),(10,Clubs),(10,Hearts)]
[10,10,3]
```

### Your own class

```curly
class Shape<a> {
  fn area(shape: a): Double
  fn name(shape: a): String
  fn describe(shape: a): String = "${name(shape)} of area #{area(shape)}"
}

data Circle { radius: Double }

data Square { side: Double }

instance Shape<Circle> {
  fn area(c) = pi * c.radius * c.radius
  fn name(_) = "circle"
}

instance Shape<Square> {
  fn area(s) = s.side * s.side
  fn name(_) = "square"
  fn describe(s) = "square with side #{s.side}"
}

fn larger<a, b>(x: a, y: b): String where Shape<a>, Shape<b> =
  if (area(x) >= area(y)) name(x) else name(y)

let main: IO<Unit> = do {
  putStrLn(describe(Circle { radius = 1 }))
  putStrLn(describe(Square { side = 2 }))
  putStrLn(larger(Circle { radius = 1 }, Square { side = 2 }))
}
```

```output
circle of area 3.141592653589793
square with side 2.0
square
```

The class lists its functions with their types. `describe` has a body, the
default for instances that do not define it. An instance gives the functions
for one type; the types of the parameters need not be repeated there.

`larger` works for any two types that are shapes, and which `area` is called
is decided at compile time. There is no type "a shape" here: a list cannot
hold a `Circle` and a `Square` together. When you want one type with several
forms, a `data` type with several constructors, as in chapter 4, is the
direct way and the usual choice. Classes are for behaviour that unrelated
types share.

### Instances of standard classes

```curly
data Money { cents: Int }

instance Show<Money> {
  fn show(m) = "#{div(m.cents, 100)}.${pad(mod(m.cents, 100))}"
}

instance Semigroup<Money> {
  fn (<>)(a, b) = Money { cents = a.cents + b.cents }
}

instance Monoid<Money> {
  let mempty = Money { cents = 0 }
}

fn pad(n: Int): String = if (n < 10) "0#{n}" else show(n)

newtype Metres(Double) deriving Show, Eq, Ord deriving newtype Num

let main: IO<Unit> = do {
  let prices = [Money { cents = 250 }, Money { cents = 1999 }, Money { cents = 5 }]
  print(prices)
  print(mconcat(prices))
  print(Metres(1.5) + Metres(2) * 2)
}
```

```output
[2.50,19.99,0.05]
22.54
Metres 5.5
```

An instance of `Show` written by hand gives a type its own text. `Semigroup`
is the class of the operator `<>`, which combines two values, and `Monoid`
adds a neutral element; with the two in place, library functions such as
`mconcat` work for `Money`. Strings, lists, `Text` and maps are monoids too,
which is why `<>` joins all of them. `deriving newtype Num` gives `Metres`
the arithmetic of the `Double` inside it, so that metres are added to metres
and to nothing else.

Some classes are about containers such as `Maybe` or the list and not about
complete types, and you have used them already. `Functor` is the class of
containers whose contents can be transformed with `fmap`, which works on a
list, a `Maybe` and a map alike. `Foldable` is the class of containers that
can be walked through: `sum`, `length`, `elem` and the `for` statement work
for all of them. The third of the family is `Monad`, the class of the types
that a block with `?` works for. `IO` is one, and the next
chapter uses two more.

## 10. Errors

There are three ways to deal with failure, in the order in which to reach for
them: `Maybe`, when there is nothing to say about the failure; `Either`, when
there is; exceptions, for failures of the outside world.

### `Maybe` and `Either` in sequence

A block is not only for `IO`. In a function that returns an `Either`, `let x
= e?` takes the value out of a `Right`, and if `e` is a `Left`, the whole
block is that `Left`. With `Maybe` it is the same: the first `Nothing` is the
result.

```curly
import Text.Read { readMaybe }

data Order deriving Show { item: String, quantity: Int, price: Double }

fn field(name: String, fields: [(String, String)]): Either<String, String> =
  match (lookup(name, fields)) {
    Just(value) -> Right(value)
    Nothing -> Left("missing field: ${name}")
  }

fn number<a>(name: String, text: String): Either<String, a> where Read<a> =
  match (readMaybe(text)) {
    Just(n) -> Right(n)
    Nothing -> Left("${name} is not a number: ${text}")
  }

fn order(fields: [(String, String)]): Either<String, Order> {
  let item = field("item", fields)?
  let quantity = number("quantity", field("quantity", fields)?)?
  if (quantity <= 0) { return Left("nothing ordered") }
  let price = number("price", field("price", fields)?)?
  pure(Order { item, quantity, price })
}

fn quantities(orders: [[(String, String)]]): Either<String, Int> {
  var sum = 0
  for (let fields in orders) {
    sum = sum + number("quantity", field("quantity", fields)?)?
  }
  pure(sum)
}

fn ratio(xs: [Int]): Maybe<Int> {
  let [a, b, ..._] = xs else { return Nothing }
  let q = (if (b == 0) Nothing else Just(div(a, b)))?
  pure(q + 1)
}

let main: IO<Unit> = do {
  print(order([("item", "tea"), ("quantity", "2"), ("price", "3.5")]))
  print(order([("item", "tea"), ("price", "3.5")]))
  print(order([("item", "tea"), ("quantity", "two"), ("price", "3.5")]))
  print(order([("item", "tea"), ("quantity", "0"), ("price", "3.5")]))
  print(quantities([[("quantity", "2")], [("quantity", "3")]]))
  print(quantities([[("quantity", "2")], [("item", "tea")], [("quantity", "x")]]))
  print(map(ratio, [[7, 2, 0], [7, 0], [7]]))
}
```

```output
Right (Order {item = "tea", quantity = 2, price = 3.5})
Left "missing field: quantity"
Left "quantity is not a number: two"
Left "nothing ordered"
Right 5
Left "missing field: quantity"
[Just 4,Nothing,Nothing]
```

`order` reads like code with exceptions, yet it is a pure function whose type
says exactly how it can fail. Each `?` is a point where it
may stop with a `Left`: `field("quantity", fields)?` is the text of the
field if there is one, and otherwise the function ends there, before `number`
is called. In `quantities` that ends the loop as well, in its second turn.

This looks like the `?` of Rust, and in a block of `Either` or `Maybe` it
does what that one does. It is not the same operator. curly's `?` takes the
result of an action of the kind its block is made of, and knows nothing about
errors: curly does not have Rust's `?`. In an `IO` block a `?` behind a
`Maybe` or an `Either` does not leave the function. It is a type error:

```curly-error
import Text.Read { readMaybe }

let main: IO<Unit> = do {
  let text = "12"
  let n: Int = readMaybe(text)? + 1
  print(n)
}
```

```curly-diag
parse.curly:5:16: error: [GHC-83865]
    • Couldn't match type ‘Maybe’ with ‘IO’
      Expected: IO<Int>
        Actual: Maybe<Int>
    curly: `readMaybe(text)` is a value of type `Maybe<Int>`, and the block is an action of another kind (`IO<Int>` is expected here). `?` takes the result of an action of the block's own kind; it does not look into a `Maybe` and leave the function. Take the value apart with `match`.
  |
5 |   let n: Int = readMaybe(text)? + 1
  |                ^^^^^^^^^^^^^^
```

For the same reason `user?.name` is not the optional chaining of JavaScript
or Kotlin. It is the field `name` of the result of the action `user`.

`pure(x)` at the end wraps the result: in an `Either` block it is `Right(x)`,
in a `Maybe` block `Just(x)`, in an `IO` block the action that yields `x`.
`return` is as it was: it gives the result of the function as it is, so it is
`return Left(...)` and `return Nothing`.

`readMaybe` parses a value and returns `Nothing` if the text is not one. Use
it in place of `read`, which stops the program.

### Exceptions

Actions can fail in ways no type announces: a file is missing, the network is
down. Such failures are exceptions. They are thrown and caught in `IO`. The
statement for it is `try`: it runs a block, and a `catch` clause takes over
when the block throws an exception of the type the clause names.

```curly
import Control.Exception {
  ArithException,
  ErrorCall(..),
  Exception,
  IOException,
  evaluate,
  throwIO,
  try
}

data BankError deriving Show { InsufficientFunds(Int) }

instance Exception<BankError>

fn withdraw(balance: Int, amount: Int): IO<Int> {
  try {
    putStrLn("withdrawing #{amount}")
    if (amount > balance) { throwIO(InsufficientFunds(amount - balance)) }
    pure(balance - amount)
  } finally {
    putStrLn("closing the books")
  }
}

let main: IO<Unit> = do {
  try {
    putStr(readFile("no-such-file.txt")?)
  } catch (e: IOException) {
    putStrLn("cannot read: #{e}")
  }
  let left = (try { withdraw(100, 300) } catch (InsufficientFunds(missing)) {
    putStrLn("refused: #{missing} missing")
    pure(0)
  })?
  print(left)
  let q = (try { pure(div(1, 0)) } catch (e: ArithException) {
    putStrLn("arithmetic: #{e}")
    pure(0)
  })?
  print((q : Int))
  let xs = (try { pure([1, 2, error("boom")]) } catch (ErrorCall(message)) {
    putStrLn("never printed: ${message}")
    pure([])
  })?
  putStrLn("a list of #{length(xs)} elements")
  let total = try(evaluate(sum(xs)))?
  match (total) {
    Left(ErrorCall(message)) -> putStrLn("no sum: ${message}")
    Right(n) -> print((n : Int))
  }
}
```

```output
cannot read: no-such-file.txt: openFile: does not exist (No such file or directory)
withdrawing 300
closing the books
refused: 200 missing
0
arithmetic: divide by zero
0
a list of 3 elements
no sum: boom
```

- `catch (e: IOException)` names the type of the exceptions it catches, and
  the type is not optional: it is what chooses them. An exception of another
  type passes through the `try` to whoever called the function. There can be
  several clauses; the first one that fits runs.
- `catch (InsufficientFunds(missing))` takes the exception apart with a
  pattern. The constructor says which type is meant, so no type is written.
- `instance Exception<BankError>` makes a type with a `Show` instance an
  exception type, and `throwIO` throws a value of it.
- A `try` has a value: that of its block, or that of the clause that ran.
  `left` is the new balance or the `0` of the clause, so the block and the
  clauses end with actions of one type. A clause that has no value to give
  leaves instead, with `return` or by throwing again.
- The `finally` block of `withdraw` runs when the `try` is left, whichever
  way: at the end of the block, with a `return`, and with an exception,
  caught or not. The books are closed before `main` hears of the refusal.
- `catch (e: SomeException)` catches everything. Use it at the outermost
  level of a program and nowhere else.

The third and the fourth `try` show laziness at work. `div(1, 0)` and
`error("boom")` are pure expressions that fail when they are evaluated. The
value of the block of a `try` is evaluated before the block is left, which
is why the division fails inside and its clause runs. But it is evaluated
only as far as its outermost constructor. A list is there as soon as it is
known to be a list: the one with an `error` in it comes out of the `try`
untouched and has a perfectly good length, since `length` never looks at the
elements. The element fails later, when `sum` needs it.

That last step uses the function `try` of `Control.Exception`, which exists
next to the statement. `try(action)` runs an action and returns an
`Either`: `Left` with the exception or `Right` with the result. Here the
pattern `Left(ErrorCall(message))` says which exceptions are meant; with a
variable it is written `Left((e : IOException))`. Use the function when the
outcome is a value to keep, to put in a list or to hand to someone else, and
the statement when the code says what to do about the failure on the spot.
`try(...)` and `try { ... }` alone are always the function; the statement
begins where a `catch` or a `finally` follows the `}`.

A clause begins on the line of the `}` in front of it. At the start of a
line `catch` is the name of a function, as it is everywhere else:

```curly-error
import Control.Exception { IOException }

let main: IO<Unit> = do {
  try {
    putStr(readFile("no-such-file.txt")?)
  }
  catch (e: IOException) {
    putStrLn("cannot read: #{e}")
  }
}
```

```diagnostic
newline.curly:7:3: error: [syntax/clause-on-new-line]
    a `catch` belongs to the `try` only on the line of its `}`: write `} catch (e: T) {`
  |
7 |   catch (e: IOException) {
  |   ^^^^^
```

One thing the block of a `try` cannot do is assign to a variable from
outside:

```curly-error
import Control.Exception { IOException }

let main: IO<Unit> = do {
  var count = 0
  try {
    let text = readFile("no-such-file.txt")?
    count = length(lines(text))
  } catch (e: IOException) {
    putStrLn("cannot read: #{e}")
  }
  print(count)
}
```

```diagnostic
count.curly:7:5: error: [syntax/outer-variable]
    `count` cannot be assigned to here: it is a variable of the code around this `try`, and an exception would leave it with the value it had before the block. Let the `try` give the new value, `let v = (try { … } catch …)?` and then `count = v`, or declare the variable inside the block; a `catch` clause can assign to it
  |
7 |     count = length(lines(text))
  |     ^^^^^
```

The reason is the one of chapter 7: an assignment is not a change in memory
but a new value for the rest of the code, and when an exception cuts the
block short there is no rest that could carry it. A clause would see the old
value, silently. So curly asks for the way that cannot go wrong, which is to
let the `try` give the value:

```curly
import Control.Exception { IOException }

let main: IO<Unit> = do {
  var count = 0
  let found = (try { pure(length(lines(readFile("no-such-file.txt")?))) } catch (e: IOException) {
    putStrLn("cannot read: #{e}")
    pure(0)
  })?
  count = count + found
  print(count)
}
```

```output
cannot read: no-such-file.txt: openFile: does not exist (No such file or directory)
0
```

For the same reason a `yield` in the block cannot add to a loop around the
`try`. A clause can assign and yield, since nothing undoes what it did, and so can
the code behind the `try`. State that has to survive an exception in the
middle of a block, such as a count of the lines read so far, goes into an `IORef`
(chapter 12), which is memory. A `finally` block neither assigns to
variables from outside nor leaves with `return`, `break` or `continue`: it
runs on the way out and does not decide where the way goes.

The statement is for `IO`: in a block of another kind GHC reports it as an
`IO` action that does not fit. `catch`, `handle`, `finally` and `bracket` of
`Control.Exception` are functions, as `try(...)` is, and `bracket` is the way
to open something and be sure to close it.

`error("message")` stops the program from pure code. It is for situations
that cannot arise if the program is right. For failures that can happen,
return a `Maybe` or an `Either`.

## 11. Modules and projects

### Modules

Every file is a module. A file that begins with `module Name` is the module
of that name, and its path follows the name: the module `Bank.Account` is the
file `Bank/Account.curly`. A file without a header is the module `Main`, the
one that has `main`.

Nothing in a module is visible to other modules unless `export` stands in
front of it.

```curly
module Bank.Account

import Data.Map.Strict { Map }

/// An account. Other modules can neither build one nor take one apart.
export opaque data Account { owner: String, cents: Int }

/// What can go wrong.
export data Problem deriving Show, Eq {
  Overdrawn { missing: Int },
  NotPositive,
}

export type Bank = Map<String, Account>

export fn open(owner: String): Account = Account { owner, cents = 0 }

export fn balance(account: Account): Int = account.cents

export fn deposit(amount: Int, account: Account): Either<Problem, Account> {
  check(amount)
  pure({ ...account, cents = account.cents + amount })
}

export fn withdraw(amount: Int, account: Account): Either<Problem, Account> {
  check(amount)
  if (amount > account.cents) { return Left(Overdrawn { missing = amount - account.cents }) }
  pure({ ...account, cents = account.cents - amount })
}

fn check(amount: Int): Either<Problem, Unit> = if (amount > 0) Right(Unit) else Left(NotPositive)
```

- `export fn` and `export let` export a function or a value. `check` has no
  `export` and is private.
- `export data` exports a type with its constructors and fields, so that
  other modules can build and match its values, as with `Problem`.
- `export opaque data` exports only the name of the type. Other modules can
  hold an `Account` and pass it to the functions of this module, but can
  neither construct one nor read its fields. The module keeps control of its
  invariant: no account has a negative balance.
- `export type` exports a synonym and `export class` a class. Instances are
  always visible.
- A comment that starts with `///` documents the declaration after it and
  reaches Haddock, Haskell's documentation tool. `//` and `/* ... */` are
  ordinary comments.

In `deposit`, `check(amount)` stands as a statement of an `Either` block: if
it is a `Left`, the function ends with it, and if it is `Right(Unit)`, the
block goes on. The module that uses all this:

```curly
module Main

import Bank.Account { Account, Problem(..), balance, deposit, open, withdraw }
import Bank.Account as Account
import Data.Map.Strict as Map

fn transfer(
  amount: Int,
  from: String,
  to: String,
  bank: Account.Bank
): Either<String, Account.Bank> {
  let Just(source) = Map.lookup(from, bank) else { return Left("no account: ${from}") }
  let Just(target) = Map.lookup(to, bank) else { return Left("no account: ${to}") }
  let source' = explain(from, withdraw(amount, source))?
  let target' = explain(to, deposit(amount, target))?
  pure(Map.insert(from, source', Map.insert(to, target', bank)))
}

fn explain(who: String, result: Either<Problem, Account>): Either<String, Account> =
  match (result) {
    Right(account) -> Right(account)
    Left(Overdrawn { missing }) -> Left("${who} is #{missing} cents short")
    Left(NotPositive) -> Left("the amount must be positive")
  }

let main: IO<Unit> = do {
  let Right(ann) = deposit(500, open("ann")) else { return putStrLn("no deposit") }
  let bank = Map.fromList([("ann", ann), ("bob", open("bob"))])
  let attempts = [transfer(200, "ann", "bob", bank), transfer(900, "ann", "bob", bank),
    transfer(1, "ann", "cy", bank), transfer(0, "ann", "bob", bank)]
  for (let attempt in attempts) {
    match (attempt) {
      Right(after) -> print(Map.toList(fmap(balance, after)))
      Left(problem) -> putStrLn("refused: ${problem}")
    }
  }
}
```

```output
[("ann",300),("bob",200)]
refused: ann is 400 cents short
refused: no account: cy
refused: the amount must be positive
```

| | |
|---|---|
| `import M` | every exported name of `M` |
| `import M { a, T(..), U }` | the function `a`, the type `T` with its constructors, the type `U` alone |
| `import M as N` | every name, but only in the form `N.a` |
| `import M as N { T }` | the same, and `T` also plainly |
| `import M hiding { a }` | every name but `a` |

Imports stand at the beginning of the file, after the header.

### A project with cabal

cabal is Haskell's build tool: it fetches libraries, calls GHC and runs
tests. A project is a directory with a `.cabal` file. For the two modules
above:

```text
bank/
  bank.cabal
  cabal.project
  src/
    Main.curly
    Bank/
      Account.curly
```

`cabal.project` has one line, `packages: .`, and `bank.cabal` describes the
program:

```cabal
cabal-version:      2.4
name:               bank
version:            0.1.0.0
build-type:         Simple
extra-source-files:
    src/Main.curly
    src/Bank/Account.curly

executable bank
    default-language: Haskell2010
    ghc-options:      -Wall
    hs-source-dirs:   gen
    main-is:          Main.hs
    other-modules:    Bank.Account
    build-depends:    base >=4.17 && <5, containers
```

cabal knows nothing about curly. It compiles the Haskell files in `gen`,
which `curly build` writes from the files in `src`:

```sh
curly build
cabal run bank
```

`curly build` reports each file it translates, as in chapter 1, and the
program prints what is shown above. The things to get right in the cabal
file:

- `hs-source-dirs` is `gen`, not `src`.
- Every module is listed: the main module in `main-is`, with the ending
  `.hs`, the others in `other-modules`. A new module is a new entry.
- `build-depends` names the packages the program imports from. `base` has the
  `Prelude` and modules such as `Data.List` and `Control.Exception`,
  `containers` has `Data.Map` and `Data.Set`, `text` has `Data.Text`, and
  `stm` has the transactions of chapter 12.
- `-Wall` switches the warnings on, among them the one about a missing branch
  of a `match`.

The catch of this layout is that `gen` is only as new as the last `curly
build`. Edit a `.curly` file, run `cabal build` alone, and cabal compiles the
old translation without complaint. While you work, leave `curly build
--watch` running in a second terminal; it translates every file when it is
saved.

[examples/gen-dir](../../examples/gen-dir) is a complete project of this
kind, with a `curly.toml` for `Text`.

### The other layout

Chapter 1 showed a second way: a `.hs` file that begins with
`{-# OPTIONS_GHC -F -pgmF curly #-}` and contains curly. A project can
consist of such files. Then there is no `gen` and nothing that can be out of
date; `hs-source-dirs` is `src`, and `curly` has to be on the `PATH` whenever
the project is compiled. [examples/pgmf](../../examples/pgmf) is such a
project, and [tooling.md](../tooling.md#using-curly-in-a-cabal-project)
compares the layouts, with a third one in which cabal itself runs curly.

In every layout, curly modules and ordinary Haskell modules can live in one
project and import each other. That is the way out when you need something of
Haskell that curly has no notation for.

## 12. State and concurrency

Purity does not mean that a program cannot have state that changes. It means
that changing state is an action, and that what can change has a type that
says so.

```curly
import Data.IORef { IORef, modifyIORef', newIORef, readIORef, writeIORef }

fn nextId(counter: IORef<Int>): IO<Int> {
  let n = readIORef(counter)?
  writeIORef(counter, n + 1)
  pure(n)
}

let main: IO<Unit> = do {
  let counter = newIORef(100)?
  let a = nextId(counter)?
  let b = nextId(counter)?
  print((a, b))
  let journal = newIORef([])?
  mapM_(word => modifyIORef'(journal, seen => [word, ...seen]), words("to be or not"))
  print(reverse(readIORef(journal)?))
}
```

```output
(100,101)
["to","be","or","not"]
```

An `IORef<Int>` is a box that holds an `Int`. `newIORef`, `readIORef` and
`writeIORef` are actions, and `modifyIORef'` applies a function to the
content. The box itself is an ordinary value: it can be passed around, stored
in a record and captured by a lambda, which is how a callback gets the state
that a `var` cannot give it. Use an `IORef` when state has to outlive a
function call or is shared between parts of a program. For a running total
inside one function, `var` is simpler and keeps the function pure. An
`IORef` is also how the code after an exception sees what the block of a
`try` had done before it was cut short.

### Threads and transactions

`forkIO` starts an action in a new thread. GHC's threads are cheap, and a
program can have many thousands of them. When several threads change shared
state, the classical tools are locks and the classical problems are forgotten
locks and deadlocks. GHC offers something better: software transactional
memory. A `TVar` is a shared variable, and `atomically` runs a block of reads
and writes of `TVar`s as one transaction, of which other threads see all
effects or none.

```curly
import Control.Concurrent { forkIO }
import Control.Concurrent.MVar { newEmptyMVar, putMVar, takeMVar }
import Control.Concurrent.STM { STM, TVar, atomically, newTVarIO, readTVar, readTVarIO, writeTVar }
import Control.Monad { forM_, replicateM_ }

fn transfer(amount: Int, from: TVar<Int>, to: TVar<Int>): STM<Bool> {
  let available = readTVar(from)?
  if (available < amount) { return pure(False) }
  writeTVar(from, available - amount)
  writeTVar(to, readTVar(to)? + amount)
  pure(True)
}

let main: IO<Unit> = do {
  let a = newTVarIO(1000)?
  let b = newTVarIO(0)?
  let done = newEmptyMVar?
  forM_([1 .. 4]) { (worker: Int) =>
    forkIO {
      replicateM_(100, atomically(transfer(2, a, b)))
      putMVar(done, worker)
    }
  }
  replicateM_(4, takeMVar(done))
  let left = readTVarIO(a)?
  let moved = readTVarIO(b)?
  print((left, moved, left + moved))
  print(atomically(transfer(5000, a, b))?)
}
```

```output
(200,800,1000)
False
```

`transfer` has the type `STM<Bool>`: it is a transaction, a third kind of
block next to the pure ones and the `IO` ones. A transaction can read and
write `TVar`s and nothing else; it cannot print or write a file, and the type
system guarantees that. `atomically` turns a transaction into an `IO` action.
Four threads move money here at the same time, and no cent is lost.

An `MVar` is a box that is empty or full, and taking from an empty one waits
until another thread fills it. Each thread puts its number into `done` when
it has finished, and `main` takes four times: the simplest way to wait for
threads.

Notice `return pure(False)` in a function that is not `IO`. The rule of
chapter 7 is general: `return` leaves the function with the given result, and
the result of `transfer` is a transaction. The `try` statement is not general
in this way: it is for `IO`. A transaction has `orElse` to go on with
another one when the first cannot proceed.

## 13. The tools

`curly check FILE...` prints the diagnostics of files and writes nothing;
given a directory, it checks every curly source below it. It is quick enough
to run on every save.

`curly build` translates `src` to `gen`, as in chapter 11. `curly build
--watch` keeps running and translates files as they change. `curly build
--check` writes nothing and fails if `gen` is not up to date, which is what a
CI job wants:

```text
gen/Main.hs: out of date (source src/Main.curly)
curly: gen is not up to date; run `curly build`
```

`curly fmt` formats source text. Given this file,

```text
fn   area(w:Double,h:Double):Double=w*h

let main:IO<Unit> =do{
  let sizes=[(1,2),(3,4)]
  print(map(((w,h))=>area(w,h),sizes))
}
```

`curly fmt messy.curly` prints

```curly
fn area(w: Double, h: Double): Double = w * h

let main: IO<Unit> = do {
  let sizes = [(1, 2), (3, 4)]
  print(map(((w, h)) => area(w, h), sizes))
}
```

`curly fmt -w` rewrites files or whole directories in place, and `curly fmt
--check` lists the files it would change. The formatter arranges the white
space and leaves your line breaks alone, except that it breaks lines longer
than 100 columns. Every example of this tutorial is formatted by it.

`curly diag -- COMMAND` runs a build command, for example `curly diag --
cabal build`, and prints its output with GHC's messages improved in two ways:
types are shown in curly notation, `Maybe<Int>` and not `Maybe Int`, and many
typical mistakes get an extra line that starts with `curly:` and says what to
write. The next chapter shows such lines.

`curly-lsp` is a language server. In an editor it shows curly's diagnostics
while you type, gives an outline, completes the names defined in the file and
formats on request; it can also run the build when a file is saved and show
GHC's messages in place. [editors/](../../editors/README.md) has the setup
for VS Code and Neovim and the grammars for syntax highlighting.

Every command prints its options with `--help`, and
[tooling.md](../tooling.md) describes them all.

## 14. Reading error messages

Mistakes in a curly program are reported by two programs. curly finds what is
wrong with the notation; its messages name the construct and say what to
write, and you have seen several. Everything about names and types is found
by GHC. Its messages point at the right place in the `.curly` file, but they
are worded for Haskell programmers. This chapter shows how to read them.

A misspelt name is the simplest case:

```curly-error
let main: IO<Unit> = do {
  let total = sum([1, 2, 3])
  print(totl)
}
```

```diagnostic
typo.curly:3:9: error: [GHC-88464]
    Variable not in scope: totl
    Suggested fix: Perhaps use ‘total’ (line 2)
  |
3 |   print(totl)
  |         ^^^^
```

After the position come the code of the message, which can be looked up at
[errors.haskell.org](https://errors.haskell.org), the message, and the source
line with a mark below the offending part.

Most messages are about types that do not fit:

```curly-error
fn average(total: Double, count: Int): Double = total / count

let main: IO<Unit> = print(average(10, 4))
```

```diagnostic
average.curly:1:57: error: [GHC-83865]
    • Couldn't match expected type ‘Double’ with actual type ‘Int’
    • In the second argument of ‘(/)’, namely ‘count’
      In the expression: total / count
      In an equation for ‘average’: average total count = total / count
  |
1 | fn average(total: Double, count: Int): Double = total / count
  |                                                         ^^^^^
```

"Expected" is what the surroundings need, "actual" is what the marked
expression is: `/` on a `Double` needs a `Double`, and `count` is an `Int`.
The lines that begin with "In the" lead from the marked expression outwards.
They quote the program in Haskell notation, where a call is written without
parentheses and commas; the source line below is the one to look at. The fix
is `total / fromIntegral(count)`.

The remaining messages of this chapter are shown as `curly diag` prints
them. A number in the `${}` of a string:

```curly-error
let main: IO<Unit> = do {
  let n: Int = 3
  putStrLn("n is ${n}")
}
```

```curly-diag
show.curly:3:20: error: [GHC-83865]
    • Couldn't match type ‘Int’ with ‘[Char]’
      Expected: String
        Actual: Int
    • In the second argument of ‘(<>)’, namely ‘n’
      In the first argument of ‘putStrLn’, namely ‘("n is " <> n)’
      In the expression: putStrLn ("n is " <> n)
    curly: `${n}` is put into the string as it is and has to have the type of the string; there is no conversion. For a number or another value that can be shown write `#{n}`.
  |
3 |   putStrLn("n is ${n}")
  |                    ^
```

GHC explains the mistake in its own terms, and they take some getting used
to: `[Char]` is `String`, and `<>` is what joins the parts of a string with
`${}`. The line that starts with `curly:` says it in the terms of the source.

The other way round, a string in `#{}`:

```curly-error
let main: IO<Unit> = do {
  let name = "Ada"
  putStrLn("hello #{name}")
}
```

```curly-diag
quotes.curly:3:19: error: [GHC-64725]
    • `#{…}` shows a value, and a string would be shown with its quotes: insert a string with `${…}`; if the quotes are wanted, `${show(…)}`
  |
3 |   putStrLn("hello #{name}")
  |                   ^^^^^^^^^^
```

Here the whole message is in the terms of the source: `show("Ada")` is the
text `"Ada"` with its quotes, which a greeting does not want. The same is
reported for a single character and, in a project with `overloaded-strings`,
for a `Text`.

A plain value where an action is needed, after `return`:

```curly-error
fn count(path: String): IO<Int> {
  let text = readFile(path)?
  if (null(text)) { return 0 }
  pure(length(lines(text)))
}

let main: IO<Unit> = do {
  print(count("notes.txt")?)
}
```

```curly-diag
count.curly:3:28: error: [GHC-39999]
    • No instance for ‘Num<IO<Int>>’ arising from the literal ‘0’
    • In the expression: 0
      In a stmt of a 'do' block:
        if (null text) then 0 else pure (length (lines text))
      In the expression:
        do text <- readFile path
           if (null text) then 0 else pure (length (lines text))
    curly: `return` gives the result of the function as it is, and the result of this function is an action: write `return pure(0)`.
  |
3 |   if (null(text)) { return 0 }
  |                            ^
```

"No instance for `Num<IO<Int>>`" is GHC's way of saying that a number
literal stands where an `IO<Int>` is needed: it looked for a way to read `0`
as an action and found none. Messages that begin with "No instance for" mean
that a type lacks something a function needs. The same mistake at the end of
a block, a last line `n * 2` in place of `pure(n * 2)`, is reported as a
mismatch between `IO<Int>` and `Int`, with a hint of its own.

A call with too few arguments is reported where its result is used:

```curly-error
fn add(x: Int, y: Int): Int = x + y

let main: IO<Unit> = print(add(1))
```

```curly-diag
add.curly:3:22: error: [GHC-39999]
    • No instance for ‘Show<Int -> Int>’ arising from a use of ‘print’
        (maybe you haven't applied a function to enough arguments?)
    • In the expression: print (add 1)
      In an equation for ‘main’: main = print (add 1)
  |
3 | let main: IO<Unit> = print(add(1))
  |                      ^^^^^
```

Nothing is wrong with `print`. Its argument is a function, `add` waiting for
its second argument, and functions cannot be printed. A type with `->` in a
message that should not be about functions means a missing argument, and so
does a lambda `(a, b) => ...` where a function of one pair, `((a, b)) =>
...`, was needed.

A type of your own that lacks an instance gives the same kind of message:

```curly-error
data Shape { Circle(Double), Dot }

let main: IO<Unit> = print([Circle(1), Dot])
```

```curly-diag
shape.curly:3:22: error: [GHC-39999]
    • No instance for ‘Show<Shape>’ arising from a use of ‘print’
    • In the expression: print [Circle 1, Dot]
      In an equation for ‘main’: main = print [Circle 1, Dot]
  |
3 | let main: IO<Unit> = print([Circle(1), Dot])
  |                      ^^^^^
```

The cure is `deriving Show` in the declaration of `Shape`.

Two general pieces of advice. Read the first error first: later ones are
often its consequences. And when a message makes no sense, give the functions
involved their types. An error in a function without types is reported where
the function is used, and often far from the mistake.

## 15. A larger program

This program reads the log of a web server, one request to a line, and prints
a table of the paths with their numbers. It uses most of what the tutorial
has covered: data types and records, parsing with `Either` and `let ...
else`, an instance, a map, loops with variables in pure functions, and a
`main` whose `try` falls back to built-in data when there is no file to
read.

```curly
import Control.Exception { IOException }
import Data.List { isPrefixOf, sortOn }
import Data.Map.Strict as Map { Map }
import Text.Read { readMaybe }

data Method deriving Show, Eq { Get, Post }

data Request deriving Show {
  method: Method,
  path: String,
  status: Int,
  millis: Int,
}

/// What is known about one path.
data Stats { hits: Int, failures: Int, total: Int, slowest: Int }

instance Semigroup<Stats> {
  fn (<>)(a, b) = Stats {
    hits = a.hits + b.hits,
    failures = a.failures + b.failures,
    total = a.total + b.total,
    slowest = max(a.slowest, b.slowest),
  }
}

fn parseMethod(word: String): Either<String, Method> = match (word) {
  "GET" -> Right(Get)
  "POST" -> Right(Post)
  _ -> Left("unknown method ${word}")
}

fn parseNumber(what: String, word: String): Either<String, Int> {
  let Just(n) = readMaybe(word) else { return Left("${what} is not a number: ${word}") }
  if (n < 0) { return Left("${what} is negative") }
  pure(n)
}

fn parseRequest(line: String): Either<String, Request> {
  let [m, path, code, time] = words(line) else { return Left("four fields expected") }
  let method = parseMethod(m)?
  if (not(isPrefixOf("/", path))) { return Left("not a path: ${path}") }
  let status = parseNumber("the status", code)?
  let millis = parseNumber("the time", time)?
  pure(Request { method, path, status, millis })
}

/// The requests of a log, and a message for every line that is not one.
fn parseLog(text: String): ([Request], [String]) {
  var requests = []
  var problems = []
  for (let (number, line) in zip([(1 : Int) ..], lines(text))) {
    if (null(words(line)) || isPrefixOf("#", line)) { continue }
    match (parseRequest(line)) {
      Right(request) -> { requests = [request, ...requests] }
      Left(problem) -> { problems = ["line #{number}: ${problem}", ...problems] }
    }
  }
  (reverse(requests), reverse(problems))
}

fn statsOf(request: Request): Stats = Stats {
  hits = 1,
  failures = if (request.status >= 500) 1 else 0,
  total = request.millis,
  slowest = request.millis,
}

fn summarize(requests: [Request]): Map<String, Stats> {
  var table = Map.empty
  for (let r in requests) {
    table = Map.insertWith((<>), r.path, statsOf(r), table)
  }
  table
}

fn cell(text: String): String = replicate(9 - length(text), ' ') ++ text

fn row(path: String, s: Stats): String {
  let mean = div(s.total, s.hits)
  path ++ replicate(10 - length(path), ' ')
    ++ concatMap(cell . show, [s.hits, s.failures, mean, s.slowest])
}

fn report(requests: [Request]): [String] {
  let busiest = sortOn(((_, s)) => -s.total, Map.toList(summarize(requests)))
  let posts = length(filter(r => r.method == Post, requests))
  let header = "path      " ++ concatMap(cell, ["hits", "failed", "mean", "slowest"])
  [header, ...map(((path, s)) => row(path, s), busiest)]
    ++ ["#{length(requests)} requests, #{posts} of them POST"]
}

let sample = """
  # method path status milliseconds
  GET /index 200 12
  GET /search 200 250
  POST /login 302 40
  GET /search 500 900
  FETCH /index 200 10
  GET /index 200 8
  GET /search 200 fast

  POST /login 503 35
  GET /index 404
  """

let main: IO<Unit> = do {
  let text = (try { readFile("access.log") } catch (_: IOException) {
    putStrLn("no access.log here, using the built-in sample")
    pure(sample)
  })?
  let (requests, problems) = parseLog(text)
  mapM_(putStrLn, report(requests))
  if (null(problems)) { return putStrLn("every line was understood") }
  putStrLn("#{length(problems)} lines skipped:")
  for (let p in problems) { putStrLn("  ${p}") }
}
```

```output
no access.log here, using the built-in sample
path           hits   failed     mean  slowest
/search           2        1      575      900
/login            2        1       37       40
/index            2        0       10       12
6 requests, 2 of them POST
3 lines skipped:
  line 6: unknown method FETCH
  line 8: the time is not a number: fast
  line 11: four fields expected
```

Some things to notice when reading it:

- The parsing functions are pure and return `Either`. `parseRequest` mixes
  the three ways to leave early: a `let ... else` for a pattern, a `?`
  for a function that can fail itself, and an `if` with `return`.
- `parseLog` collects two lists in one loop, one more than a loop with
  `yield` gives. It adds at the front, which is cheap for a list, and
  reverses at the end. `zip([(1 : Int) ..], ...)` numbers the lines with an
  endless list.
- `Stats` is a `Semigroup`, so that `Map.insertWith((<>), ...)` can combine
  the numbers of a request with those already in the table.
- `cell . show` composes two functions: first `show`, then `cell`.
- Only `main` is an action. It is where the file is read and the lines are
  printed; everything that decides something is pure and can be tested
  without a file.
- The last `if` leaves `main` early. `return putStrLn(...)` gives an action
  as the result, as chapter 7 explained.

## 16. What curly does not have, and common traps

Habits from other languages that do not carry over, each with what to write.
The names in the third column are the rules that report them.

| You might write | In curly | |
|---|---|---|
| `f x y` | `f(x, y)` | `syntax/juxtaposition` |
| `c ? a : b` | `if (c) a else b` | `syntax/ternary` |
| `x += 1` | `x = x + 1`, for a `var` | `syntax/compound-assignment` |
| `x := 1` | `let x = 1`, and `x = 1` for a `var` | `syntax/walrus` |
| `if (a, b,) { ... }` | `if (a, b) { ... }` | `syntax/trailing-comma` |
| `out.push(x)` in a loop | `yield x`, in `let out = for (...) { ... }` | |
| `yield - x` | `yield -x` | `syntax/yield-operator` |
| `!done`, `a !== b` | `not(done)`, `a != b` | |
| `"a" + "b"`, `'text'` | `"a" ++ "b"`, `"text"` | reported by GHC |
| `"n = ${n}"` for a number | `"n = #{n}"` | reported by GHC |
| `"hi #{name}"` for a string | `"hi ${name}"` | reported by GHC |
| `"${x:5.2f}"` | `"${showFFloat(Just(2), x, "")}"`, from `Numeric` | `syntax/interpolation-format` |
| `xs.map(f)`, `s.length` | `map(f, xs)`, `length(s)` | reported by GHC |
| `{ name: "x", age: 1 }` | `Person { name = "x", age = 1 }`, or a tuple | `syntax/object-literal` |
| `null` | `Nothing`, in a `Maybe` | |
| `return x` in an action | `return pure(x)` | reported by GHC |
| `let x = x + 1` | a new name, or `var` | `lint/shadowing-let` |
| `fn main() { ... }` | `let main: IO<Unit> = do { ... }` | `syntax/no-parameters` |
| `getLine()`, `() => e` | `getLine`, `e` | `syntax/empty-arguments` |
| `IO<()>`, `pure(())` | `IO<Unit>`, `pure(Unit)` | `syntax/unit` |
| `let line = getLine` | `let line = getLine?` | reported by GHC |
| `let line <- getLine` | `let line = getLine?` | `syntax/bind-arrow` |
| `putStrLn(getLine)` | `putStrLn(getLine?)` | reported by GHC |
| `ok && check(x)?` | `if (ok) { ... }` around the use of `check(x)?` | `syntax/bind-mark-short-circuit` |
| `parse(s)?` in `IO` for an `Either` or a `Maybe`, `user?.name` for a `Maybe` | `match`, or `let ... else` | reported by GHC |
| `readFile(p)?` in a function whose result is `Int` | give the function the type of an action, `IO<Int>` | `syntax/bind-mark-pure` |
| `n = if (x < 0) continue else x` | `if (x < 0) { continue }`, then `n = x` | `syntax/misplaced-jump` |
| a function with a result that ends with its loop | the result on a line behind the loop | reported by GHC (`hint/loop-end`) |
| `a -b`, `a<b` | `a - b`, `a < b` | `syntax/prefix-minus-after-operand`, `syntax/angle-in-expression` |
| `{` on a line of its own | `{` at the end of the line before | `syntax/brace-on-new-line` |
| `catch (e) { ... }` | `catch (e: IOException) { ... }` | `syntax/catch-type` |
| `}` and `catch (...) {` on the next line | `} catch (...) {` | `syntax/clause-on-new-line` |
| `total = ...` inside `try { }` | `let v = (try { ... } catch ...)?`, then `total = v` | `syntax/outer-variable` |
| `x: int` | `x: Int` | `lint/lowercase-type` |
| `(a, b) => ...` for a pair | `((a, b)) => ...` | reported by GHC |
| `-- comment` | `// comment` | `lex/dash-comment` |

Traps that no rule can catch, because the program means something:

- A name does not run its action. An action runs when it is a statement of a
  block or has a `?` behind it (chapter 6).
- Every `?` of a statement runs its action, from left to right, before the
  statement. An operator of a library that does not always look at its right
  side does not hold back a `?` there (chapter 6).
- A `return` in a trailing block ends that block, not the function around it.
  Use `if` and `for` where you want to leave the function (chapter 7).
- `break` in a `for` with two generators ends the whole loop (chapter 7).
- A `var` cannot be assigned to from a lambda or a trailing block, and it
  keeps the type of its first value (chapter 7).
- Only a loop whose value is used gives a list. In a loop that is a
  statement, `yield(x)` calls a function of that name (chapter 7).
- An update `{ ...r, name = x }` of a field that two record types share is
  ambiguous (chapter 5).
- Values are computed when they are needed. An exception in a pure value
  appears where the value is used. The value of a `try` is evaluated inside
  it only as far as its outermost constructor, so an element of a list that
  fails does so later; the function `try` needs `evaluate` even for that
  (chapter 10).
- `catch (e: SomeException)` catches everything, also the exception that
  stops a thread from outside. Name the type you expect (chapter 10).
- `x |> f(a)` puts `x` last: `n |> div(2)` is `div(2, n)` (chapter 3).
- `#{x}` is `show(x)` and nothing else: the number 0.01 is shown as
  `1.0e-2`, and a string inside a list or a `Just` keeps its quotes
  (chapter 2).
- There is no `i++`. `++` joins two lists, and at the end of a line it takes
  the next line as its right side.
- A line that starts with `(` or with a prefix `-` starts a new statement,
  while one that starts with a binary operator, `.field`, `|>` or `else`
  continues the line before. Keep the `(` of a call on the line of the
  function.

Things that are absent on purpose: classes with inheritance, methods and
`this`, overloading by the number of arguments, default and named arguments,
`null`, implicit conversions, statements at the top of a file, and exceptions
as the normal way to report an error from a pure function.

## 17. Where to go next

- [language.md](../language.md) is the reference: every construct, with the
  Haskell it stands for. It covers what this tutorial left out, among other
  things operators of your own, strict fields, constructors with their own
  types, type families, attributes, foreign functions and Template Haskell.
  Its last section is a list for readers who come from Haskell.
- [tooling.md](../tooling.md) describes the tools in full: the project
  layouts, the lint rules and how to switch them, how positions are mapped,
  the hints of `curly diag`, and the language server.
- [examples/](../../examples) has four small projects: the two layouts of
  chapter 11, and two in which cabal itself runs curly.
- For the libraries and for the ideas behind them (laziness, type classes,
  monads), the material written for Haskell applies to curly unchanged, once
  you can read its notation. The table at the top of
  [language.md](../language.md#at-a-glance) is the dictionary.
