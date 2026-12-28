# Design decisions

Why curly is the way it is: what was decided, for what reason, and what was
turned down. The rules themselves are in the [language guide](language.md) and
the [tooling guide](tooling.md); where this file and a guide disagree, the
guide is right. What is still open is in the [roadmap](roadmap.md).

## Principles

**Haskell with another syntax.** Semantics, types and libraries are Haskell's.
There is no type system, evaluation order or runtime of curly's own.

**A subset.** The first design tried to give every Haskell construct a
notation, with blocks of raw Haskell for the rest. That made the language large
and left it with several ways to write most things. Now a feature has to earn
its place, and what curly has no notation for goes into a `.hs` module of the
same package.

**One dialect.** The set of language extensions is fixed, so a file means the
same in every project and the lexer has one mode. The exception is
`overloaded-strings`, because both fixed answers are bad (see
[Strings](#strings)).

**No types, one file.** The translator knows neither the type of an expression
nor what another module declares. Knowing types would mean a type checker of its
own, or a tie to one version of GHC; knowing other modules would complicate
incremental builds, the preprocessor and the editor. Many ideas fail on this
rule, among them method calls, default arguments and an automatic `pure`.

**No layout.** Indentation never changes the meaning. Line breaks end statements
by a fixed rule ([Line breaks](language.md#line-breaks)).

**Names stay.** Identifiers are those of Haskell, so documentation and error
messages can be searched. The exceptions are `!=` for `/=`, which means "divide
and assign" to most programmers, `Unit` for `()`, and the list constructor `:`,
which is written `[x, ...xs]` because `:` introduces a type.

**One way to write a thing, and errors that teach.** An old or a foreign
spelling is an error that names the right one. It is not accepted as an
alternative.

## Syntax

| Decision | Reason |
|---|---|
| a `<` directly behind a name opens type arguments, and a comparison has a space in front | the lexer decides by the space alone, without backtracking. The price is that `a<b` is an error |
| `=>` for lambdas, `->` for branches and function types | with `=>` in branches, the guard `\| (a && b) => e` would read as a lambda |
| the conditions of `if` and `match` are in parentheses | a `{` behind an expression is a trailing block; the parentheses say where the condition ends |
| a record update is `{ ...p, age = 2 }` | `p { age = 2 }` would look like a call with a trailing block |
| a line break ends a statement unless the next line starts with an operator, and an opening bracket does not start a continued line | a rule the lexer can apply by itself, and operators at the start of a line, as Haskell code has them, keep working |
| operators keep the precedence of their libraries | curly does not know fixities and hands the operands and operators to GHC as they are |

## Functions and calls

| Decision | Reason |
|---|---|
| `f(a, b)` is `f a b`, and fewer arguments are partial application | functions stay curried Haskell functions; to reject a missing argument takes types |
| `(a, b) -> c` is a function of two parameters, a tuple is `((a, b)) -> c`, and `a -> b -> c` is an error | the type looks like the definition, the lambda and the call. The price is that a signature copied from Haskell can mean something else; `curly diag` shows GHC's types in curly notation to keep the two apart |
| `f()` is an error | an action such as `getLine` is a value and not a function without parameters. `f()` used to mean `f`, so `forkIO(worker())` looked as if it ran `worker` first |
| `fn` needs a parameter, everything else is a `let` | `let` binds a name, `x => e` is a function, and `fn` is short for the two together |
| `return` leaves the nearest `fn`, lambda, `do` block or trailing block | each of these is visible in the source as a body, so one rule covers all. This is also why a block used as a value is marked with `do` |
| `return e` gives `e` as it is, so an action needs `return pure(x)` | in a `Maybe` function both `return Nothing` and `return pure(1)` make sense, and adding `pure` by guesswork would change one of them silently |
| one definition per function, with `match` in it | one place for the types, `export` and attributes |
| no operator sections, `_` placeholders, infix backticks or `$` | each saves a few characters and costs a special case |
| `.` for composition stays | libraries such as lens depend on it and on its precedence. For a value at hand, `\|>` reads better |

Turned down for definitions: `def` for functions and values alike, which would
have changed the keyword of every function for the sake of the few values, and
`let f: (A, B) -> C = (a, b) => …` as the only form, which separates the
parameters from their types.

## Actions

**`e?` takes the result of an action**, and `let x <- e` is gone. For a while
both existed. `var x = e?` and nested uses needed the `?` anyway, so the arrow
was a second way to say the same thing. To let it go, `let p = e?` had to cover
everything the arrow did: patterns that can fail, and an `if`, `match`, loop or
`try` on the right side, which goes in parentheses in front of the `?`.

Other spellings were turned down: `await` is wrong for `Maybe`, `Either` or a
parser and is a function in conduit and pipes; `unwrap` means "crash if there is
none" in Rust; `do f()` is just `f()` in Haskell.

A `?` whose action would run only sometimes, as behind `&&`, is an error. It is
never moved silently.

**`for (let x in xs)`**, in comprehensions too. When `?` took over the results of
actions, `<-` was left with this one use and looked like a leftover. `of` was
considered, because `for … in` goes through keys in JavaScript, but that is
JavaScript's quirk; Python, Rust, Swift and Kotlin write `in`. `:` already
introduces a type.

**`Unit` in place of `()`**, as type, value and pattern. With `f()` gone, empty
parentheses were left only to produce `pure(())` and `IO<()>`. Changing the type
alone would have kept the forms that are hardest to read. The price is a reserved
name.

## Control flow

**Loops, `return` and `var` are pure syntax.** The rest of a block becomes a
value, a loop a fold or a local function, and a variable a parameter of it. That
is why they work in pure functions and in every monad. `var` and `while` were
accepted on four conditions, which the `loops` test suite checks:

1. no added package and no mutable cell;
2. no change to the type of a function;
3. nothing in the output but the user's code and a few small helper functions
   in the same file;
4. with optimisation, as fast as a tail-recursive function for `while` and for
   lists and ranges.

A `for` over a `Map` is slower than the library's folds. That is a known price.

| Decision | Reason |
|---|---|
| the helper functions are written into each file | a library would tie every package to a version of curly and add a dependency for a few lines |
| a lambda or a trailing block cannot assign to a `var` from outside | there is no shared cell the change could reach |
| the block of a `try` cannot assign to a `var` from outside | when the block throws, its assignments are lost, and a `catch` would see the old value without a warning |
| `try` is for `IO` only | libraries for other monads differ in what they catch and in what happens to the state |
| the `else` of `let … else` has to leave | otherwise it would skip the rest of its block only, unlike in Rust and Swift |
| `return` in `when(c) { … }` is an error | it would end that block only, which is hardly ever meant |
| a `let` in a block is visible only below it | `let y = x + 1` followed by `let x = 10` silently used the later `x`. Only a local `fn` can be used above its definition |
| `yield` collects only where the list is used | `yield` is a function in some libraries, and code that calls it in a loop keeps its meaning |
| `break` with two generators leaves the whole loop | it is one loop; two nested `for` say the other thing |

Turned down: `+=` and `++`, labels for `break`, `defer`, and a `var` built on
references, which would give `var` two meanings.

## Data, patterns and modules

| Decision | Reason |
|---|---|
| constructors stand in braces, `data T { A, B(Int) }` | the same shape for plain types, records and GADTs |
| `deriving` stands in the head | what a type can do is visible before a long body |
| `deriving` without a strategy is `stock` | with `DeriveAnyClass` on, deriving `Num` for a `newtype` would give an empty instance that fails at run time |
| in conditions `=` matches a pattern, and a failed match is a failed condition | a lazy `let Just(x) = m` in a guard was always true and crashed later |
| `where` is for constraints only | it had two meanings; local definitions go in the block |
| `export` stands on the declaration | no list to keep in step with the file |
| `class` and `instance` keep their names | `trait` or `protocol` would promise the rules of other languages, and all documentation says `class` |
| attributes such as `@inline` in place of pragmas | they stand on what they describe |
| no `RecordWildCards` | names would appear that the reader cannot see |
| no CPP | it needs a second path through the file header, the position mapping and the preprocessor. Code that differs between versions goes into a `.hs` module |

## Strings

**`"${e}"` inserts a string and `"#{e}"` shows a value.** Choosing by type is not
possible, so there are two forms. `#{e}` with a string is a compile error:
usually `${e}` was meant, or an `id` changed from `Int` to `String`, and the
quotes would otherwise end up in the output unnoticed. `${show(e)}` says that
they are wanted.

**Literals are `String` by default.** With `overloaded-strings` on, ordinary code
such as `length("abc")` is ambiguous, and the package needs `text`. Of 67 files
written for the default, 8 no longer compiled with it on. Real projects often
want `Text`, so it is a setting.

**No map literal.** It would tie the syntax to `Data.Map`, or be overloaded and
then need a type annotation wherever nothing else decides.
`Map.fromList([(k, v)])` is only slightly longer.

**No Prelude of curly's own.** The functions it would have replaced hardly appear
in curly code, and it would split programs into two dialects. A package can still
[use another Prelude](tooling.md#a-prelude-of-your-own).

## Translation and tools

**Text to text, printed from a syntax tree.** The first emitter rewrote the source
in place to keep positions exact, and this limited the syntax. The present one
moves code freely and adds `LINE` and `COLUMN` pragmas. Lines are exact, and
columns nearly everywhere.

The output is Haskell source and not GHC's syntax tree. The types of that tree
change between releases and would tie curly to one of them, a plugin cannot
replace GHC's parser, and positions kept in a map beside the file would not
reach call stacks or Template Haskell. Text can also be read, and kept by a
project that gives curly up.

**`curly` needs only the libraries that come with GHC.** As a build tool it is
compiled by the GHC of the project that uses it, so it has to build quickly with
every supported version. What needs GHC's parser is in `curly-tools`, which no
build depends on.

**The language server hands HLS a text without these pragmas** and converts
positions itself, because HLS loses hover and definitions where code has moved.

**Two project layouts.** With a generated directory, users of a package need no
curly. With the preprocessor there is no extra step, and HLS works directly.
Neither replaces the other, so `curly migrate` changes between them.

**`curly diag` rewrites types but not expressions.** An expression in GHC's output
cannot be translated back reliably without the precedence of its operators; the
excerpt already shows the source.

**No converter from Haskell.** There was one. It could not handle CPP, which many
packages use, or be sure of the precedence of imported operators, and it lost its
purpose when curly became a subset.
