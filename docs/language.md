# The curly language

curly is a surface syntax for GHC Haskell. A `.curly` file is translated, one
file at a time and without type information, to a Haskell module; everything
after that (name resolution, operator fixity, type checking, code generation)
is GHC's work. The semantics are Haskell's. This guide describes the syntax by
comparing it with the Haskell it becomes, and assumes you can read a little
Haskell.

The command line tools, the build integration and the diagnostics are
described in [tooling.md](tooling.md).

## Reading the examples

A block marked `curly` is a complete source file. The Haskell block after it
shows what the translator writes for that file, with the white space tidied
and three things left out: the position pragmas (`LINE`, `COLUMN`), the
automatic `LANGUAGE` pragma at the top, and, for a file without a module
header, the braces around the whole module.

The translator always writes explicit braces and semicolons, never layout.
That is why the Haskell in this guide reads `do { a; b }` and
`case (e) of { ... }`.

## At a glance

| curly | Haskell |
|---|---|
| `f(a, b)` | `f a b` |
| `f()` | `f` |
| `x => x + 1` | `\x -> x + 1` |
| `{ s1; s2; e }` | `do { s1; s2; e }` |
| `let p <- e` (statement) | `p <- e` |
| `match (e) { p -> a }` | `case (e) of { p -> a }` |
| `if (c) a else b` | `if (c) then a else b` |
| `x : Int` | `x :: Int` |
| `x :: xs` | `x : xs` |
| `Map<k, v>` | `Map k v` |
| `fn add(x: Int, y: Int): Int = x + y` | `add :: Int -> Int -> Int; add x y = x + y` |
| `data T = A(Int) \| B` | `data T = A Int \| B` |
| `{ ...p, age = 2 }` | `p { age = 2 }` |
| `/// text` | `-- \| text` |
| `[hs\| ... \|]` | the Haskell text between the delimiters |

## Comments

| curly | Haskell | |
|---|---|---|
| `// text` | (dropped) | line comment |
| `/* text */` | (dropped) | block comment; nests |
| `/// text` | `-- \| text` | documentation for the declaration that follows; consecutive `///` lines form one comment |
| `//^ text` | `-- ^ text` | documentation for the item before it |
| `/** text */` | `{-\| text -}` | documentation block |

Ordinary comments are not copied to the generated Haskell; documentation
comments are.

```curly
/// The answer.
let answer = 42 //^ always

/** A longer
    description. */
let question = "?"

// not copied
/* neither /* is */ this */
let other = 0
```

```haskell
-- | The answer.
answer = 42; -- ^ always

{-| A longer
    description. -}
question = "?";

other = 0
```

The exact rules:

- A run of two or more `/` (`//`, `///`, `////`) starts a line comment; exactly
  `///` is a documentation comment, and so is exactly `//^`.
- A symbol sequence that starts with `/*` starts a block comment. `/**/` is an
  empty comment; `/**` followed by anything but `/` is a documentation block.
- Any other symbol sequence that starts with `//`, such as `//~` or `//=`, is
  a lexical error (`lex/slash-operator`), not a comment. Leave a space after
  `//` in a comment, and write a Haskell operator of that shape in backticks:
  ``arr `//` updates``.
- `//` in the middle of a symbol sequence does not count: `<//>` is an
  ordinary operator.
- `--` is not a comment. A run of two or more `-` is a lexical error
  (`lex/dash-comment`, or `lex/dash-operator` for `x--1`), because GHC would
  read it as a comment in the generated file. Write `a - -x` or `-(-x)`.
- Inside a function head with inline annotations, documentation comments are
  dropped (there is no place for them in the generated signature). Use a
  standalone signature to document parameters.

## Names, keywords and literals

Identifiers follow Haskell: variables and type variables start with a lower
case letter or `_`, constructors, types, classes and modules with an upper
case letter. `x'` and `foldl'` are identifiers. `M.x`, `M.Con` and `M.+` are
qualified names and each is a single token.

The keywords are

```text
case class data default deriving do else fn forall foreign if import in infix infixl infixr
instance let match mdo module newtype of pattern rec then type where
```

`fn` and `match` are curly's own. `case`, `of`, `then`, `in` and `do` are
reserved although curly has no use for them (`do` appears only in `M.do`), so
that no curly identifier collides with a Haskell keyword. `as`, `qualified`,
`hiding`, `safe`, `via`, `stock`, `anyclass`, `family` and `role` are special
only in their own positions and are ordinary identifiers elsewhere; `family`
and `role` cannot be type variable names. Identifiers of the form `__arg1`,
`__arg2`, ... are reserved for the translator.

Literals are Haskell's and are copied unchanged: decimal, hexadecimal, octal
and binary integers, `1_000_000`, floating point and hexadecimal floating
point numbers, characters, strings with Haskell's escapes. `BinaryLiterals`,
`NumericUnderscores` and `HexFloatLiterals` are switched on when a file uses
them.

### Escaping names with backticks

A Haskell name that curly cannot write directly goes between backticks. There
are two such kinds of name: identifiers that are curly keywords but not Haskell keywords
(`fn`, `match`, `rec`, `mdo`) and operators that start with
`//`.

| Position | curly | Haskell |
|---|---|---|
| infix operator | ``a `div` b``, ``arr `//` us`` | ``a `div` b``, `arr // us` |
| expression operand | ``(`match`)(re, s)``, ``(`//`)`` | `(match) re s`, `(//)` |
| any other name position: the name of a `fn` or signature, a parameter or pattern variable, a record field, a field access, an import or export item | ``fn `match`(a) = a``, ``r.`match` ``, ``R { `match` = 1 }``, ``import M (`match`)`` | the bare name |
| operator in an import, export or fixity declaration | ``import Data.Array ((`//`))``, ``infixl 9 `//` `` | `import Data.Array ((//))`, `infixl 9 //` |

In an expression the escaped name needs parentheses, because a bare backtick
name there is an infix operator.

```curly
import Text.Regex (`match`)

fn firstMatch(re, lines) = map((`match`)(re), lines)

fn applyTo(`fn`, x) = (`fn`)(x)
```

```haskell
import Text.Regex (match);

firstMatch re lines = map ((match) re) lines;

applyTo fn x = (fn) x
```

Escaping a word that Haskell itself reserves (`` `type` ``, `` `where` ``)
cannot give valid Haskell; the translator reports `emit/escaped-keyword`.
`rec` and `mdo` are reserved in Haskell only where `RecursiveDo` is on, so
`` `rec` `` and `` `mdo` `` are fine as names in a file that neither uses
`mdo { }` or `rec { }` nor switches the extension on in its header, and are
reported in one that does.

## `:` and `::`

The two are swapped relative to Haskell. `:` means "has type" (or "has kind")
everywhere: in signatures, parameter annotations, field declarations and
annotated expressions. `::` is list cons, in expressions, patterns and (as
`'::`) promoted types. Other constructor operators that start with a colon
(`:|`, `:+:`) are unchanged.

```curly
fn prepend(x: Int, xs: [Int]): [Int] = x :: xs

fn firstOr(def, list) = match (list) {
  x :: _ -> x
  [] -> def
}

let one = (1 : Integer)
```

```haskell
prepend :: Int -> [Int] -> [Int]; prepend x xs = x : xs;

firstOr def list = case (list) of {
  x : _ -> x;
  [] -> def
};

one = (1 :: Integer)
```

A type annotation on an expression or a pattern needs its parentheses:
`(e : T)`, `(x : Int)`. In a pattern, `(x : xs)` therefore means "`x` has the
type `xs`", which matches everything; the lint rule `cons-as-annotation`
reports it as an error.

## Whitespace-sensitive symbols

A few symbols mean different things depending on the white space around
them. The rule is GHC's (the one behind `LexicalNegation` and
`OverloadedRecordDot`), applied the same way to all of them.

A *closing token* is an identifier, a keyword, `_`, a literal, `)`, `]`, `}`,
the `>` that closes type arguments, or a raw block. A symbol is *followed by
an operand* when the next character is a letter, a digit, `_`, a quote (`"` or
`'`), `(`, `[`, `{` or a backtick. A comment or a pragma on either side counts
as white space. Each occurrence of a sensitive symbol is then one of:

- **prefix**: not directly after a closing token, and directly followed by an
  operand (`-x`, `f(!x)`, `(.name)`);
- **tight**: directly after a closing token and directly followed by an
  operand (`a-b`, `r.name`, `xs@ys`);
- **loose**: every other occurrence (`a - b`, `a- b`, `f . g`).

| Symbol | prefix | tight | loose |
|---|---|---|---|
| `-` | negation | the operator `-` | the operator `-` |
| `!` | bang pattern, strict field | operator | operator |
| `~` | lazy pattern, lazy field | operator | operator; in a type, the equality constraint |
| `@` | type abstraction in a pattern (`@a`) | as-pattern in a pattern; type application in an expression or a type | error |
| `.` | selector section `(.x)`; at the start of a line, the continuation of a field access | field access `e.x`, or the dot of a qualified name `M.x` | the operator `.` |

Combinations that would be read differently by a casual reader are errors
instead of being resolved one way:

| Written | Diagnostic | Write instead |
|---|---|---|
| `a -b`, `pure -1` | `syntax/prefix-minus-after-operand` | `a - b` for subtraction, `f(-b)` to pass a negative argument |
| `- x` at the start of an operand | `syntax/loose-minus-operand` | `-x` |
| `if (c)-1 else 1` | `syntax/tight-minus-operand` | `if (c) -1 else 1` |
| `xs !0`, `f .g`, `a ~b` | `syntax/operator-spacing` | space on both sides, or on neither |
| `x @Int`, `x@ Int` | `syntax/type-application-spacing` | `x@Int` |
| `a<b`, `f(x)<3` | `syntax/angle-in-expression` | `a < b` |

`$`, `$$`, `?`, `#` and `%` are classified in the same way. They are
ordinary operators until an extension gives the prefix form a meaning: `$x`
and `$$x` are splices under `TemplateHaskell`, `?x` is an implicit parameter
under `ImplicitParams`, `#x` is a label under `OverloadedLabels`, and `%m` in
a type is a multiplicity under `LinearTypes`. See
[Extensions that change the lexing](#extensions-that-change-the-lexing).
Without the extension, a prefix `$x` or `?x` at the start of an operand is an
error that names it (`syntax/extension-off`).

`<` has a rule of its own, which looks only at the left side: a `<` that
directly follows an identifier, a literal, a backtick name, `)`, `]` or a
closing `>` opens type arguments. Every other `<` is the comparison operator.
See [Types](#types).

Symbols are read by maximal munch, as in Haskell, so a symbol and the symbol
characters next to it form one operator: `x=>-x` contains the operator `=>-`,
and `x:!Int` contains `:!`. Put a space between them. Where such an operator
starts with `=>`, `->`, `<-` or `=`, is not defined in the file and is not
one of the well-known operators of that shape (`==`, `=<<`, `<->`, ...), the
lint rule `glued-operator` asks whether a space is missing.

## Automatic semicolons

Statements and declarations are separated by `;`. A line break inserts the
`;` for you when three conditions hold. The rule is purely lexical and does
not depend on what the parser expects.

Let A and B be two adjacent tokens (comments ignored) with at least one line
break between them; a line break inside a block comment counts. A `;` is
inserted between A and B exactly when N1, N2 and N3 all hold.

- **N1** (position). The innermost bracket that is still open at this point
  is a `{`, or no bracket is open. Line breaks inside `( )` and `[ ]` never
  insert a semicolon. Type argument brackets `< >` are looked through: what
  counts is the bracket around them.
- **N2** (A can end a statement). A is one of:
  - an identifier (qualified or not), `_`, or a literal;
  - `)`, `]`, `}` or the `>` that closes type arguments, except the `)` that
    closes the condition of `if (` or the scrutinee of `match (`;
  - a raw block or a pragma;
  - a backtick name directly after the dot of a field access
    (``r.`match` ``);
  - on the line of a fixity declaration, an operator or a backtick name
    (`infixl 6 <+>`).
- **N3** (B cannot continue a statement). B is *not* one of:
  - an operator or reserved symbol (`+`, `.`, `=`, `:`, `::`, `|`, `<-`,
    `->`, `=>`, `..`, ...), with the exception of a prefix `-`, `!`, `~` or
    `@`, which start a new operand and therefore do not continue;
  - `,` or an explicit `;`;
  - a backtick name;
  - `)`, `]`, `}` or a closing `>`;
  - the keywords `else`, `where` and `deriving`.

No semicolon is inserted after the last token of the file. Empty statements
and repeated or trailing semicolons are allowed wherever semicolons separate
things.

If N1, N2 and N3 hold while type argument brackets are still open, the
semicolon is inserted and the open `<` is reported as unclosed
(`syntax/unclosed-type-args`). The same happens when a line starts with one of
the keywords `fn`, `let`, `data`, `newtype`, `type`, `class`, `instance` or
`import` while a `<` is open. A forgotten `>` therefore affects one statement,
not the rest of the file.

```curly
let total = a
  + b

let composed = foo(x)
  . bar

let y = f(
  1,
  2
)

type Big = Either<
  Map<k, v>,
  Int
>

let z = if (x > 0)
  foo
else
  bar

data Shape
  = Circle(Double)
  | Rect(Double, Double)
  deriving (Show)

let city = user
  .address
  .city
```

Consequences worth knowing:

1. **An operator at the start of a line continues the previous line.** No
   statement starts with a binary operator, so this is never ambiguous.
   Operator chains can be broken before the operator.
2. **An opening bracket on a new line starts a new statement.** The `(` of a
   call and the `{` of a function body, class body, trailing block or record
   construction must be on the same line as what they belong to.
   - A function, class or instance body whose `{` is on the next line is an
     error (`syntax/brace-on-new-line`). So is a `{` at the start of a line
     after an expression statement: `when(c)` followed by `{ ... }` on the
     next line would otherwise be two statements. Write an explicit `;`
     between the two if a separate block is what you mean.
   - A statement that starts with `(` on a new line after an expression is
     accepted as a new statement; the lint rule `newline-open-paren` warns.
   - Inside parentheses or square brackets, where no semicolon is inserted, a
     `(` or `{` at the start of a line still does not continue the operand
     before it; it is reported as `syntax/missing-comma-or-operator`.
   - After `if (c)` and `match (e)` a line break is fine, by the exception in
     N2.
3. **A binary minus at the start of a line needs a space after it.** `a`
   followed by `- b` on the next line is a subtraction; followed by `-b` it
   is a second statement that negates `b` (lint rule
   `newline-prefix-operator`). `!x` and `~x` at the start of a line behave the
   same way.
4. **A field access can be continued on the next line**: a line that starts
   with `.name` after an operand continues it, as in the example above.
5. **A pragma ends a statement.** A pragma that modifies what follows it
   (`{-# UNPACK #-}`, `{-# SCC "x" #-}`, `{-# OVERLAPPING #-}`,
   `{-# SOURCE #-}`) must be on the same line as the thing it modifies (lint
   rule `newline-pragma`).
6. **No line break before a contextual keyword.** These words are identifiers
   to the lexer, so `via`, `as`, `hiding`, `qualified` and the import list of
   an `import` must stay on the line of what precedes them
   (`syntax/newline-before-context-keyword`). A `deriving` clause may start a
   line.
7. **A backtick name at the start of a line is an infix operator** that
   continues the previous line (lint rule `newline-backtick` when it looks
   like the start of a statement).
8. An explicit `;` is always available, for example to put two statements on
   one line.

## Modules, imports and exports

The module header has no `where`; the rest of the file is the module body.
Without a header the file is the module `Main`, as in Haskell. Imports and
export lists are Haskell's, except that names which need it are escaped with
backticks and that an alias makes an import qualified. Imports come before
all other declarations.

```curly
module Data.Queue (
  Queue, empty, push,
  Shape(..), Color(Red, Green),
  module Data.Foldable,
  type (+++),
)

import Data.List (sortBy, nub)
import Data.Map.Strict as M
import qualified Data.Text as T (pack)
import Data.Maybe hiding (fromJust)
import "containers" Data.Set (Set)
import {-# SOURCE #-} Foo.Types (T)
import safe Foo as F
```

The output is the same text, with `where {` after the header, a `;` after
each import and `qualified` added to an import that has only an alias.

- `import M as N` is a qualified import: it is Haskell's
  `import qualified M as N`. The names of `M` are available as `N.x` and
  in no other way. `import qualified M as N` means the same and is accepted.
- An import with an alias and a list says `qualified`:
  `import qualified M as N (x)`. Without the word it is an error
  (`syntax/import-alias-list`), since `import M as N (x)` is an unqualified
  import in Haskell. That Haskell import, and `import M as N` in Haskell's
  sense (everything unqualified, and qualified under `N`), are written as a
  raw block among the imports.
- `module F` in the export list exports nothing when `F` is a qualified
  import; the lint rule `export-qualified-module` warns about it.
- Only the prefix form `import qualified M` is accepted, not
  `import M qualified` (`syntax/import-qualified-post`).
- A `where` after the header is an error that says it is not written
  (`syntax/module-where`).
- An entity can carry a namespace, as in Haskell: `type (+++)`,
  `pattern Zero`. The `data` namespace of newer compilers is passed
  through as well; GHC 9.6 does not know it.
- A `///` comment in an export list documents the next entity. Haddock's
  section headings (`-- * Title`) and named chunks (`-- $name`) have no
  notation: `/// * Title` would be the documentation `-- | * Title`, and the
  lint rule `export-doc-heading` warns about it.
- A trailing comma is allowed in import and export lists, list literals,
  argument lists, record fields, field declarations and `deriving` lists; it
  is dropped. In a tuple a trailing comma is not dropped: `(a, b,)` is a tuple
  section.
- File names follow GHC: `src/Data/Queue.curly` holds `Data.Queue`.
- An import that curly's syntax does not cover can be written as a raw block
  among the imports.

## Bindings and signatures

There are three forms of declaration, and they are the same at the top level,
in a `where { }`, in a block and in a class or instance body:

| curly | Haskell | |
|---|---|---|
| `name : Type` | `name :: Type` | signature; also `a, b : T` and `(<+>) : T` |
| `let pat = expr` | `pat = expr` | value or pattern binding |
| `fn name(p1, p2) = expr` | `name p1 p2 = expr` | function clause |

A `fn` with an empty parameter list defines a plain value: `fn main() { ... }`
is `main = do { ... }`. By convention a zero-parameter `fn` is used for
actions, which are then also written with empty parentheses where they are
used (`main()`, `getLine()`), and `let` for pure values.

A function body is `= expr`, a block, or guards; each can be followed by
`where { declarations }`. A function with several clauses repeats `fn` with
patterns as parameters.

```curly
fact : Integer -> Integer
fn fact(0) = 1
fn fact(n) = n * fact(n - 1)

fn greet(name) {
  putStrLn("hi " ++ name)
  putStrLn("bye")
}

fn sign(n)
  | n > 0 = 1
  | n < 0 = -1
  | otherwise = 0

fn hypot(a, b) = sqrt(aa + bb) where {
  let aa = a * a
  let bb = b * b
}

let limit
  | debug = 10
  | otherwise = 1000
```

```haskell
fact :: Integer -> Integer;
fact 0 = 1;
fact n = n * fact (n - 1);

greet name = do {
  putStrLn ("hi " ++ name);
  putStrLn "bye"
};

sign n
  | n > 0 = 1
  | n < 0 = -1
  | otherwise = 0;

hypot a b = sqrt (aa + bb) where {
  aa = a * a;
  bb = b * b
};

limit
  | debug = 10
  | otherwise = 1000
```

`fn f(x) { ... }` and `fn f(x) = { ... }` translate to the same thing. They
differ in one case: a body that starts with `{` is always a block, so a
record update as a function body needs the `=`
(`fn bump(s) = { ...s, n = s.n + 1 }`).

All declaration groups are mutually recursive and independent of order, as in
Haskell. In particular `let x = x + 1` defines `x` in terms of itself; it is
not an assignment. Defining the same variable twice in one group is an error
(`syntax/duplicate-let`), and the lint rule `shadowing-let` reports a `let x`
whose right hand side mentions an `x` that was bound earlier in the same
function.

### Inline annotations

A function with a single clause can carry its types in the head. The
translator generates the signature.

```curly
fn add(x: Int, y: Int): Int = x + y

fn lookupOr<k, v>(def: v, key: k, m: Map<k, v>): v where Ord<k> =
  fromMaybe(def, M.lookup(key, m))

fn dump<a>(x: a): IO<()> where Show<a>, Pretty<a> {
  putStrLn(pretty(x))
  print(x)
}

let tau: Double = 6.283185307179586
```

```haskell
add :: Int -> Int -> Int; add x y = x + y;

lookupOr :: forall k v. Ord k => v -> k -> Map k v -> v; lookupOr def key m =
  fromMaybe def (M.lookup key m);

dump :: forall a. (Show a, Pretty a) => a -> IO (); dump x = do {
  putStrLn (pretty x);
  print x
};

tau :: Double; tau = 6.283185307179586
```

- Either every parameter and the result are annotated, or none is. Writing
  only the binder list (`fn f<a>(x) = x`) also counts as starting to annotate.
  A missing annotation is the error `syntax/partial-annotation`.
- An annotated `fn` must be the only clause of its name and must not have a
  standalone signature as well. Functions with several clauses use a
  standalone signature.
- `<a, b>` after the name binds type variables; an entry is `a` or
  `a: kind`. With a binder list the signature gets an explicit `forall` in
  that order; without one it has no `forall`.
- Class constraints go in a `where` clause after the result type:
  `where C1, C2`. It ends at the `=`, `{` or `|` of the body. A constraint
  arrow written in the result type instead is reported by the lint rule
  `constraint-in-return-type`.
- A parameter whose type is a function type, a `forall` type or a constrained
  type is parenthesised in the signature.
- `let x: T = e` becomes a signature and a binding. When the left side is not
  a single variable, as in `let (a, b): (Int, Int) = e`, it becomes a binding
  with a pattern signature, `((a, b) :: (Int, Int)) = e`. At the top level
  that leaves `a` and `b` without signatures of their own (GHC's
  `-Wmissing-signatures` will say so); write standalone signatures there.

## Calls, currying and tuples

Application is written `f(a, b)` and is curried: an argument list with n
arguments is n applications. Juxtaposition is not application; `f x` is a
syntax error (`syntax/juxtaposition`).

| curly | Haskell |
|---|---|
| `f(a, b)` | `f a b` |
| `f(a)(b)` | `f a b` |
| `f()` | `f` |
| `f(())` | `f ()` |
| `f((a, b))` | `f (a, b)` |
| `(a, b)` | `(a, b)` |
| `map(f)` | `map f` |
| `Just(x)`, `Nothing` | `Just x`, `Nothing` |
| `compose(f, g)(x)` | `compose f g x` |
| `read@Int(s)`, `show@(Maybe<Int>)(x)` | `read @Int s`, `show @(Maybe Int) x` |

- n = 0 follows the same rule: `f()` is zero applications, that is, `f`.
  `getLine()` is `getLine`. Empty parentheses do not "run" anything; to pass
  unit, write `f(())`. The lint has rules for the mistakes this invites:
  `pure()` (rule `unit-call-pure`), `let x = action()` in a block where
  `let x <- action()` was meant (`let-call-unit`), and parentheses that do
  nothing such as `e()()` or `Nothing()` (`empty-parens`).
- A `(` after a complete operand is a call; a `(` where an operand is expected
  starts a parenthesised expression, a tuple, a section or a lambda's
  parameter list. White space does not matter (`f (a, b)` is a call) but a
  line break does: a `(` at the start of a line is not a call.
- A tuple passed as one argument needs its own parentheses: `f((a, b))`.
- Partial application is giving fewer arguments: `map(f)`.
- Visible type application uses `@`, tight on both sides: `read@Int(s)`.
  Angle brackets are for types only.

### The `_` placeholder

An argument that is exactly `_` makes the call a function of that argument.
The placeholder belongs to the call whose argument it is, and several
placeholders become several parameters, left to right.

```curly
let sumFrom = foldr(_, 0, xs)
let between = clamp(_, 10, _)
let nested = f(g(_), 1)
```

```haskell
sumFrom = (\__arg1 -> foldr __arg1 0 xs);
between = (\__arg2 __arg3 -> clamp __arg2 10 __arg3);
nested = f (\__arg4 -> g __arg4) 1
```

- `_` is a placeholder only as a whole argument. Anywhere else it is a typed
  hole, as is any `_name`. `map(_ + 1, xs)` passes a hole, not a function; the
  lint rule `hole-in-operator-arg` warns and suggests `(+ 1)` or
  `x => x + 1`.
- A placeholder turns the call into a lambda, so the other arguments are
  evaluated on every call of it.
- A call with a placeholder cannot take a trailing block
  (`syntax/placeholder-trailing-block`).

## Lambdas

A lambda is written with `=>`. `->` keeps its Haskell uses: `match`
alternatives, view patterns and function types.

| curly | Haskell |
|---|---|
| `x => x + 1` | `\x -> x + 1` |
| `(x, y) => x + y` | `\x y -> x + y` |
| `((a, b)) => a` | `\(a, b) -> a` |
| `(x: Int) => x` | `\(x :: Int) -> x` |
| `x => y => x + y` | `\x -> \y -> x + y` |
| `map(x => x + 1, xs)` | `map (\x -> x + 1) xs` |
| `zipWith((a, b) => a * b, xs, ys)` | `zipWith (\a b -> a * b) xs ys` |

- The parameter list in parentheses is a list of patterns, one per parameter.
  `(a, b) => e` takes two arguments; a function of one pair is
  `((a, b)) => e`.
- The body extends as far to the right as possible. A lambda can therefore be
  only the last operand of an operator chain unless it is parenthesised;
  inside an argument list it ends at the `,` or `)`.
- Leave white space around `=>` (see maximal munch above).
- `() => e` is just `e` (lint rule `nullary-lambda`).
- In a `match` alternative `=>` is an error (`syntax/fat-arrow-in-alt`), and
  `x -> e` as a lambda is an error (`syntax/thin-arrow-lambda`).
- A lambda parameter annotation and a pattern signature need
  `ScopedTypeVariables` (part of `GHC2021`).

## Blocks

A block `{ s1; s2; e }` is Haskell's `do { s1; s2; e }`. There is no `do`
keyword. A statement is one of:

| Statement | Haskell |
|---|---|
| `let pat <- expr` | `pat <- expr` |
| a declaration: `let pat = expr`, `fn ...`, a signature, a fixity declaration, a pragma, a raw block | part of a `let { ... }` statement |
| an expression | the expression |
| `rec { statements }` | `rec { ... }` (`RecursiveDo`) |

The last statement of a block must be an expression; it is the value of the
block.

Adjacent declarations form one `let` group. Within a group the declarations
are mutually recursive and their order does not matter, so a local function
can have several clauses and a signature. Any other statement ends the group.

A block that consists of declarations and a final expression needs no monad:
it becomes `let { ... } in e`.

```curly
fn greet(): IO<()> {
  let name <- getLine()
  let msg = "hi, " ++ name
  putStrLn(msg)
}

fn area(w, h) {
  let a = scale(w)
  fn scale(x) = x * factor
  let factor = 2
  a * scale(h)
}
```

```haskell
greet :: IO (); greet = do {
  name <- getLine;
  let { msg = "hi, " ++ name };
  putStrLn msg
};

area w h = (
  let { a = scale w;
  scale x = x * factor;
  factor = 2 } in
  a * scale h
)
```

There is no `return` keyword. `return` and `pure` are the ordinary functions:
`return(x)` does not leave the function early (lint rule `return-not-last`
warns when it is not the last statement), and `return x` is a juxtaposition
error.

`mdo { ... }` is `mdo`, and `M.do { ... }` is the qualified `M.do`
(`QualifiedDo`).

### Trailing blocks

A `{` directly after an operand, on the same line, passes the block as one
more argument:

```curly
fn run(n, xs) {
  when(n > 0) {
    step()
    run(n - 1, xs)
  }
  forM_(xs, x => {
    print(x)
    record(x)
  })
  atomically {
    let v <- readTVar(counter)
    writeTVar(counter, v + 1)
  }
}
```

```haskell
run n xs = do {
  when (n > 0) (do {
    step;
    run (n - 1) xs
  });
  forM_ xs (\x -> do {
    print x;
    record x
  });
  atomically (do {
    v <- readTVar counter;
    writeTVar counter (v + 1)
  })
}
```

- A call takes at most one trailing block, and nothing may follow it:
  `f(a) { x } { y }`, `f { x }(b)` and `f(a) { x }.field` are errors
  (`syntax/trailing-block-not-last`). Parenthesise the call to go on:
  `(f(a) { x }).field`.
- After a bare constructor name, `{` is record construction, not a block. To
  pass a block to a constructor write `Just({ ... })`.
- A trailing block cannot be `mdo { }` or `M.do { }`; pass those as ordinary
  arguments.
- A trailing block cannot be a record update; pass the update as an ordinary
  argument: `setState(k, { ...s, n = 1 })`.
- A lambda as the first statement of a trailing block
  (`forM_(xs) { x => print(x) }`) has only that one statement as its body. If
  more statements follow they are not part of the lambda (lint rule
  `trailing-lambda-scope`); write `forM_(xs, x => { ... })`.

## Conditionals

`if` is an expression, its condition is parenthesised, and `else` is
required. For an action that runs only when a condition holds, use `when`
with a trailing block. The multi-way form is `if { | guard -> e ... }`.

```curly
fn classify(n: Int): String =
  if (n < 0) "negative"
  else if (n == 0) "zero"
  else "positive"

fn grade(n) = if {
  | n >= 90 -> "A"
  | let Just(bonus) <- lookup(n, table), bonus > 0 -> "B"
  | otherwise -> "C"
}

fn report(ok) {
  if (ok) {
    putStrLn("fine")
  } else {
    putStrLn("failed")
    exitFailure()
  }
}
```

```haskell
classify :: Int -> String; classify n =
  if (n < 0) then "negative"
  else if (n == 0) then "zero"
  else "positive";

grade n = if {
  | n >= 90 -> "A"
  | Just bonus <- lookup n table, bonus > 0 -> "B"
  | otherwise -> "C"
};

report ok = do {
  if (ok) then do {
    putStrLn "fine"
  } else do {
    putStrLn "failed";
    exitFailure
  }
}
```

The `else` branch extends as far to the right as possible, like a lambda
body: `if (a) b else c + 1` is `if (a) b else (c + 1)`.

Guards, in `if { }`, in function clauses, in `match` alternatives and in list
comprehensions, are made of three kinds of qualifier: a boolean expression,
`let pat <- expr` (a pattern guard or generator) and `let pat = expr` (a local
binding).

## Pattern matching

`match (e) { alternatives }` is `case`. The scrutinee is parenthesised.
Alternatives are separated by line breaks or `;`; each is `pat -> expr` or a
pattern with guards, and can have a `where { }`.

```curly
fn price(k, env) = match (lookup(k, env)) {
  Just(v) | v > 0 -> v
          | otherwise -> 0
  Nothing -> def
    where { let def = fallback(k) }
}

let orZero = match { Just(x) -> x; Nothing -> 0 }

let add2 = fn { (0, m) -> m; (n, m) -> n + m }

fn absurd(v) = match (v) { }
```

```haskell
price k env = case (lookup k env) of {
  Just v | v > 0 -> v
         | otherwise -> 0;
  Nothing -> def
    where { def = fallback k }
};

orZero = \case { Just x -> x; Nothing -> 0 };

add2 = \cases { 0 m -> m; n m -> n + m };

absurd v = case (v) of { }
```

- `match { ... }` without a scrutinee is `\case`.
- `fn { ... }` is `\cases`: each alternative starts with a parenthesised list
  of patterns, one per argument.
- `match (e) { }` without alternatives is an empty `case` (`EmptyCase`).

Patterns:

| curly | Haskell | |
|---|---|---|
| `x`, `_`, `42`, `-1`, `"s"`, `'c'` | the same; `-1` is written `(-1)` | |
| `Just(x)`, `Nothing`, `Node(l, v, r)` | `Just x`, `Nothing`, `Node l v r` | constructor application, as in expressions |
| `(a, b)`, `[a, b]`, `x :: xs` | `(a, b)`, `[a, b]`, `x : xs` | |
| `a :\| as`, ``a `Cons` b`` | the same | infix constructors |
| `Person { name = n, age }`, `Person { .. }` | the same | record patterns, puns, wildcards |
| `whole@Just(x)`, `xs@(_ :: _)` | `whole@(Just x)`, `xs@(_ : _)` | as-pattern; `@` must be tight |
| `!x`, `~(a, b)` | the same | bang and lazy patterns |
| `(length -> 0)`, `(M.lookup(k) -> Just(v))` | `(length -> 0)`, `(M.lookup k -> Just v)` | view pattern; needs the parentheses |
| `(x : Int)` | `(x :: Int)` | pattern signature; needs the parentheses |
| `Just@Int(x)`, `@a` | `Just @Int x`, `@a` | type application and type abstraction |

Patterns appear as `fn` parameters, lambda parameters, after `let`, and at
the start of `match` alternatives.

## Operators

Operators are Haskell's: the same symbol characters, maximal munch, operators
that start with `:` are constructors. curly does not know fixities. An infix
expression is passed to GHC as the flat sequence it is, and GHC resolves it
with the fixities in scope.

| curly | Haskell |
|---|---|
| `f $ g(x)`, `f . g`, `xs & map(f)` | `f $ g x`, `f . g`, `xs & map f` |
| ``x `elem` xs`` | ``x `elem` xs`` |
| `(+ 1)`, `(1 +)`, `(+)`, ``(`div` 2)`` | the same |
| `filter((> 3), xs)`, `foldr((+), 0, xs)` | `filter (> 3) xs`, `foldr (+) 0 xs` |
| `(, 1)`, `(a, , c)` | the same (tuple sections) |
| `f <$> a <*> b` | the same |

An operator is defined in prefix form, and fixity declarations are Haskell's:

```curly
infixl 6 <+>
infixr 5 +++, `append`

(<+>) : V -> V -> V
fn (<+>)(a, b) = add(a, b)

fn (+++)(xs: [a], ys: [a]): [a] = xs ++ ys
```

`fn (<+>)(a, b) = e` becomes `(<+>) a b = e`. The infix definition form of
Haskell (`a <+> b = ...`) is not available.

The reserved symbols are `=`, `:`, `|`, `<-`, `->`, `=>`, `@`, `~`, `\`,
`..`, and `...` directly after a `{`. `\` is reserved and unused (lambdas use
`=>`). Operators that JavaScript users reach for and Haskell does not have
(`!=`, `===`, a prefix `!` for negation) are reported by the lint rule
`js-operator`; the Haskell spellings are `/=`, `==` and `not(x)`.

### Negation

Negation has the semantics of GHC's `LexicalNegation`, and that extension is
on in every generated file. A prefix `-` (see
[Whitespace-sensitive symbols](#whitespace-sensitive-symbols)) negates the
operand that follows it, including that operand's calls and field accesses,
and binds tighter than every infix operator. Every other `-` is the binary
operator.

| curly | Meaning | Haskell |
|---|---|---|
| `-x`, `-p.x` | negation | `-x`, `-p.x` |
| `-f(x)` | negation of the call | `-(f x)` |
| `a + -b`, `a * -1` | allowed | the same |
| ``-x `mod` 3`` | ``(-x) `mod` 3`` | the same |
| `-x ^ 2` | `(-x) ^ 2` | the same; Haskell 2010 reads this spelling as `-(x ^ 2)` |
| `(-1)` | minus one | `(-1)` |
| `(- 1)` | the section, `subtract(1)` | `(- 1)` |
| `a - b`, `a-b` | subtraction | the same |
| `a - -b`, `-(-x)` | subtract a negative; negate twice | the same |
| `(* -x)`, `(-x *)` | sections with a negated operand | `(* (-x))`, `((-x) *)` |
| `f(-1, -x)` | negative arguments | `f (-1) (-x)` |
| `a -b` | error | |
| `- x` | error | |

`-x ^ 2` and ``-x `div` y`` are the one place where an expression copied from
Haskell 2010 documentation is accepted and means something else. The lint
rule `negation-precedence` warns about a negation directly followed by `^`,
`^^`, `**` or a backtick operator; write `(-x) ^ 2` or `-(x ^ 2)`.

A negative literal such as `-1` is the literal `fromInteger (-1)`, not
`negate (fromInteger 1)`. The standard numeric types cannot tell the
difference.

## Field access and the dot

The three uses of `.` are told apart by white space, with the rule of GHC's
`OverloadedRecordDot`:

| Written | Meaning | Haskell |
|---|---|---|
| `M.foo`, `M.Con`, `M.+` | qualified name (upper case name, dot and name with nothing between) | the same |
| `e.x`, `p.pos.x`, `cfg.handler(req)` | field access | `e.x`, `p.pos.x`, `cfg.handler req` |
| `(.x)`, `(.x.y)`, `map((.name), ps)` | selector section | `(.x)`, `(.x.y)`, `map (.name) ps` |
| `f . g` | the composition operator | `f . g` |

`OverloadedRecordDot` is switched on in a file that uses field access or a
selector section. The field selector function is still there: `name(p)`.

`.` is only record field access. There are no method calls: `xs.map(f)` is
the field `map` of `xs` applied to `f`, and GHC will report a missing
`HasField` instance. Use `map(f, xs)`, or `xs & map(f)` with `&` from
`Data.Function`.

When the left operand of a field access is a call, the translator
parenthesises it: `f(x).y` becomes `(f x).y`.

## Types

Type syntax is Haskell's with three changes: application is written
`T<a, b>`, `::` becomes `:`, and the promoted cons `':` becomes `'::`.

| curly | Haskell |
|---|---|
| `a -> b -> c` | the same |
| `Map<k, [v]>`, `Either<e>`, `m<a>`, `f<g<a>>` | `Map k [v]`, `Either e`, `m a`, `f (g a)` |
| `(->)<r>`, `[]`, `(,)<a>`, `()` | `(->) r`, `[]`, `(,) a`, `()` |
| `forall a b. a -> b -> a` | the same |
| `forall (f : Type -> Type) a. f<a> -> f<a>` | `forall (f :: Type -> Type) a. f a -> f a` |
| `(forall s. ST<s, a>) -> a` | `(forall s. ST s a) -> a` |
| `(Show<a>, Eq<a>) => a -> String` | `(Show a, Eq a) => a -> String` |
| `(a ~ b) => a -> b` | the same |
| `(a : Type)` | `(a :: Type)` |
| `'Just<'True>`, `'[Int, Bool]`, `x ':: xs` | `'Just 'True`, `'[Int, Bool]`, `x ': xs` |
| `f :+: g`, ``a `Either` b`` | the same |
| `Proxy@k<a>` | `Proxy @k a` |
| `_` | `_` (partial type signature) |

Type application is curried like value application: `Either<e>` is a partial
application, and a type variable can be applied (`m<a>`). Juxtaposition is an
error in types too (`syntax/type-juxtaposition`). Type operators are passed to
GHC as a flat sequence, like value operators.

### When `<` is a bracket

Whether a `<` opens type arguments is decided by the lexer alone, from the
token to its left:

- a `<` that directly follows (no white space) an identifier, a literal, a
  backtick name, `)`, `]` or a closing `>` is a **type bracket**;
- every other `<` is an operator.

What follows the `<` plays no part, so type arguments can start on the next
line. While a type bracket is open, a symbol sequence that starts with `>` is
cut after the first `>`, which closes the bracket; the rest is read again.
`Map<k, Maybe<v>>` therefore closes two brackets, and `Ord<k>= e` is a closing
bracket followed by `=`.

Consequences:

- Angle brackets exist only in types. A type bracket in an expression is the
  error `syntax/angle-in-expression`: a comparison needs white space on its
  left, `a < b`. Operators such as `<=`, `<>` and `<$>` are different tokens
  and are not affected.
- `<` glues to symbol characters after it: `Proxy<*>` contains the operator
  `<*>`. Write the kind `*` as `Type` (`syntax/star-kind` says so). With
  `NoStarIsType` in the file header `*` is an ordinary type operator, as
  in `Proxy<2 * 3>`.
- A type operator that starts with `>` inside type arguments is cut apart.
  Parenthesise it: `F<(a >= b)>`.
- `T<'Z','S>` reads `'Z'` as a character literal, as GHC would. Put a space
  after the comma (`lex/char-in-type-args` warns).

## Data types

Constructor fields are written in parentheses, the way the constructor is
applied.

```curly
data Maybe<a> = Nothing | Just(a)

data Tree<a>
  = Leaf
  | Node(Tree<a>, a, Tree<a>)
  deriving (Show, Functor)

data P = P(!Int, {-# UNPACK #-} !Double)
data Complex = !Double :+ !Double
data Void
data Proxy<a: k> = Proxy
data Some = forall a. Show<a> => Some(a)

newtype Age = Age(Int)
  deriving newtype (Eq, Ord, Num)

type Name = String
type Pair<a> = (a, a)
type f ~> g = forall x. f<x> -> g<x>
```

```haskell
data Maybe a = Nothing | Just a;

data Tree a
  = Leaf
  | Node (Tree a) a (Tree a)
  deriving (Show, Functor);

data P = P !Int {-# UNPACK #-} !Double;
data Complex = !Double :+ !Double;
data Void;
data Proxy (a :: k) = Proxy;
data Some = forall a. Show a => Some a;

newtype Age = Age Int
  deriving newtype (Eq, Ord, Num);

type Name = String;
type Pair a = (a, a);
type f ~> g = forall x. f x -> g x
```

The `<...>` in a declaration head binds type variables; an entry is `a` or
`a: kind`. Existential constructors use Haskell's `forall ... =>` prefix.

A type operator is declared with its two parameters around it, as in
`type f ~> g` above, `data a :+: b = L(a) | R(b)` or `class a <: b { ... }`
(a parameter with a kind is `(a : Type)`), or in prefix form with the
parameters in angle brackets: `data (:+:)<a, b>`, `type (~>)<f, g>`,
`class (<:)<a, b>`. A `type data` declaration and a datatype context
(`data Eq a => T a`) are not available (`syntax/type-data`,
`syntax/datatype-context`).

### Records

Field declarations use `:`. Construction, update and patterns use `=`.

```curly
data Person = Person {
  name: String,
  age: !Int,
  x, y: Double,
} deriving (Show, Eq)

data Stats { steps: Int, maxDepth: Int }
  deriving (Show)

newtype Parser<a> { runParser: String -> Maybe<(a, String)> }

let ann = Person { name = "ann", age = 1, x = 0, y = 0 }
let bob = Person("bob", 2, 0, 0)

fn birthday(p) = { ...p, age = p.age + 1 }
fn rename(name, p) = { ...p, name }
fn moved(dx, s) = { ...origin(s), x = dx }

fn label(Person { name, age = n }) = name ++ show(n)
fn total(Stats { .. }) = steps + maxDepth
fn rebuild(name, age) = Person { name, age, x = 0, y = 0 }
```

```haskell
data Person = Person {
  name :: String,
  age :: !Int,
  x, y :: Double
} deriving (Show, Eq);

data Stats = Stats { steps :: Int, maxDepth :: Int }
  deriving (Show);

newtype Parser a = Parser { runParser :: String -> Maybe (a, String) };

ann = Person { name = "ann", age = 1, x = 0, y = 0 };
bob = Person "bob" 2 0 0;

birthday p = p { age = p.age + 1 };
rename name p = p { name };
moved dx s = (origin s) { x = dx };

label Person { name, age = n } = name ++ show n;
total Stats { .. } = steps + maxDepth;
rebuild name age = Person { name, age, x = 0, y = 0 }
```

**Shorthand.** `data T<..> { fields }` declares a type with a single record
constructor of the same name: it is `data T<..> = T { fields }`. `newtype`
has the same shorthand, with exactly one field. The shorthand needs at least
one field (`data T {}` is an error: write `data T` for a type without
constructors or `data T = T` for one constant constructor), and its head must
be a plain name with an optional binder list.

**Construction** is `Con { field = value, ... }`; the `{` must follow a bare
(possibly qualified) constructor name on the same line. Nothing can be
applied to or selected from a construction directly; parenthesise it first.

**Update** is written as a spread: `{ ...e, field = value }` is Haskell's
`e { field = value }`.

- The spread comes first, there is exactly one, and at least one field
  follows.
- The source can be any expression. It is parenthesised in the output unless
  it is a variable or a chain of field accesses on a variable.
- The source cannot be a bare constructor name (that would be a
  construction); write the construction.
- Haskell's own spelling `p { age = 2 }` is a trailing block and is rejected
  with a pointer to the spread form (`syntax/record-update-haskell-style`).
  The punned form `p { age }` cannot be rejected, because it is a valid
  trailing block that passes `age` to `p`; the lint rule
  `pun-in-trailing-block` warns.
- A `{` where an operand is expected is a block, unless the token after it is
  `...`. A function body `{` is always a block.

**Puns and wildcards.** `Person { name, age }` and `Person { .. }` work in
construction and in patterns, and a pun works in an update. `NamedFieldPuns`
and `RecordWildCards` are switched on when they are used.

There are no anonymous records and no object literals; `{ name: "a" }` is
reported as `syntax/object-literal`, and a colon in a construction as
`syntax/record-colon`.

### Strictness

Strictness and laziness annotations are Haskell's.

| curly | Haskell |
|---|---|
| `data P = P(!Int, ~T)` | `data P = P !Int ~T` |
| `data R = R { x: !Int }` | `data R = R { x :: !Int }` |
| `{-# UNPACK #-} !Int` | the same |
| `fn go(!acc, x :: xs) = ...` | `go !acc (x : xs) = ...` |
| `let !n = length(xs)` | `!n = length xs` in the enclosing `let` |
| `~(a, b)` | `~(a, b)` |
| `seq(a, b)`, `f $! x` | `seq a b`, `f $! x` |

Write a strict field as `x: !Int`, with a space after the colon; `x:!Int`
contains the operator `:!`. `BangPatterns` is switched on when a bang pattern
is used.

### Deriving

`deriving` clauses are Haskell's, with strategies and `via`:

```curly
newtype Score = Score(Int)
  deriving (Show, Eq)
  deriving stock (Generic)
  deriving anyclass (ToJSON)
  deriving (Semigroup, Monoid) via Sum<Int>
```

The output is the same except that the `via` type is parenthesised:
`via (Sum Int)`. A `deriving` clause may start a new line; `via` may not. `DerivingStrategies`
and `DerivingVia` are switched on when used.

### GADT-style declarations

A `data` or `newtype` declaration can list its constructors with their full
types after `where`, in braces. The constructors are separated by line breaks
or `;`.

```curly
data Expr<a> where {
  IntE : Int -> Expr<Int>
  BoolE : Bool -> Expr<Bool>
  If : Expr<Bool> -> Expr<a> -> Expr<a> -> Expr<a>
  Pair : { left: Expr<a>, right: Expr<b> } -> Expr<(a, b)>
  Lit : !Int -> Expr<Int>
  (:+:) : Expr<Int> -> Expr<Int> -> Expr<Int>
} deriving (Show)

data Showable where {
  MkShowable : forall a. Show<a> => a -> Showable
  Quiet, Loud : String -> Showable
}

newtype Age where { MkAge : Int -> Age }
```

```haskell
data Expr a where {
  IntE  :: Int -> Expr Int;
  BoolE :: Bool -> Expr Bool;
  If    :: Expr Bool -> Expr a -> Expr a -> Expr a;
  Pair  :: { left :: Expr a, right :: Expr b } -> Expr (a, b);
  Lit   :: !Int -> Expr Int;
  (:+:) :: Expr Int -> Expr Int -> Expr Int
} deriving (Show);

data Showable where {
  MkShowable :: forall a. Show a => a -> Showable;
  Quiet, Loud :: String -> Showable
};

newtype Age where { MkAge :: Int -> Age }
```

- A constructor signature is `Name : type`; several names can share one
  signature. The fields are the types between the arrows, as in Haskell, not
  a parenthesised list: a signature is a type, and `Con(a, b)` is how the
  constructor is applied, not how it is declared here.
- A field can carry a strictness mark and an `UNPACK` pragma. A field that
  is a function type needs parentheses: `Apply : (a -> b) -> Expr<a> -> Expr<b>`.
- A record constructor is `Name : { field: Type, ... } -> Result`.
- `forall` and a context come first: `forall a. Show<a> => ...`.
- A `newtype` in this form has exactly one constructor
  (`syntax/newtype-constructors`).
- `GADTSyntax` is switched on; a constructor with `forall` or a context also
  switches on `ExistentialQuantification`. Constructors that refine the
  result type (`Expr<Int>`) need `GADTs`, which is yours to enable.

### Kind signatures

A declaration head can be followed by `: kind`. The constructors are then
given in GADT form, or there are none; `=` and the record shorthand cannot
follow a kind (`syntax/kind-signature-body`).

```curly
data Vec : Nat -> Type -> Type where {
  VNil : Vec<'Z, a>
  VCons : a -> Vec<n, a> -> Vec<'S<n>, a>
}

data Tag<a: Type> : Type

type T : Type -> Type
data T<a> = MkT(a)
```

```haskell
data Vec :: Nat -> Type -> Type where {
  VNil  :: Vec 'Z a;
  VCons :: a -> Vec n a -> Vec ('S n) a
};

data Tag (a :: Type) :: Type;

type T :: Type -> Type;
data T a = MkT a
```

`type T : kind`, with a bare name or an operator in parentheses, is a
standalone kind signature; it needs `StandaloneKindSignatures`, which is
yours to enable. `KindSignatures` is switched on for the other two forms.

## Classes and instances

Class and instance bodies are in braces, without `where`. A body contains
signatures, `fn` and `let` definitions, fixity declarations and pragmas, and
the type and data declarations described
[below](#associated-types-and-data).

```curly
class Show<a> => Pretty<a> {
  pretty : a -> String
  fn pretty(x) = show(x)
  prettyList : [a] -> String
  {-# MINIMAL pretty | prettyList #-}
}

class Convert<a, b> {
  convert : a -> b
}

class Marker<a>

instance Show<a> => Pretty<Tree<a>> {
  fn pretty(Leaf) = "."
  fn pretty(Node(l, v, r)) = pretty(l) ++ show(v) ++ pretty(r)
}

instance {-# OVERLAPPING #-} Pretty<String> {
  fn pretty(s) = s
}

instance Eq<Age> {
  fn (==)(a: Age, b: Age): Bool = unAge(a) == unAge(b)
}

instance Marker<Bool> {}
```

```haskell
class Show a => Pretty a where {
  pretty :: a -> String;
  pretty x = show x;
  prettyList :: [a] -> String;
  {-# MINIMAL pretty | prettyList #-}
};

class Convert a b where {
  convert :: a -> b
};

class Marker a;

instance Show a => Pretty (Tree a) where {
  pretty Leaf = ".";
  pretty (Node l v r) = pretty l ++ show v ++ pretty r
};

instance {-# OVERLAPPING #-} Pretty String where {
  pretty s = s
};

instance Eq Age where {
  (==) :: Age -> Age -> Bool; (==) a b = unAge a == unAge b
};

instance Marker Bool where { }
```

- Superclasses and instance contexts are written `ctx =>`, with several
  constraints as a tuple: `(Eq<a>, Show<a>) => ...`.
- A class or instance without members can omit the braces.
- A method with inline annotations, or a signature in an instance body,
  becomes an instance signature (`InstanceSigs` is switched on).
- Multi-parameter classes parse as shown; the extensions they need
  (`MultiParamTypeClasses`, `FlexibleInstances`, ...) are yours to enable.

### Functional dependencies

They follow the class head after `|`, as in Haskell; the variables of one
dependency are separated by spaces, the dependencies by commas.

```curly
class Monad<m> => MonadState<s, m> | m -> s {
  get : m<s>
  put : s -> m<()>
}

class Iso<a, b> | a -> b, b -> a
```

```haskell
class Monad m => MonadState s m | m -> s where {
  get :: m s;
  put :: s -> m ()
};

class Iso a b | a -> b, b -> a
```

`FunctionalDependencies` is yours to enable.

### Associated types and data

A class body can declare type and data families, and defaults for the type
families; an instance body gives their instances. The keywords `family` and
`instance`, which Haskell makes optional there, are optional here too.

```curly
class Container<f> {
  type Elem<f> : Type
  type Elem<f> = Int
  data Cursor<f>
  type Key<f> = r | r -> f
  empty : f
  insert : Elem<f> -> f -> f
}

instance Container<[a]> {
  type Elem<[a]> = a
  data Cursor<[a]> = ListCursor(Int) deriving (Show)
  type Key<[a]> = [a]
  let empty = []
  fn insert(x, xs) = x :: xs
}
```

```haskell
class Container f where {
  type Elem f :: Type;
  type Elem f = Int;
  data Cursor f;
  type Key f = r | r -> f;
  empty :: f;
  insert :: Elem f -> f -> f
};

instance Container [a] where {
  type Elem [a] = a;
  data Cursor [a] = ListCursor Int deriving (Show);
  type Key [a] = [a];
  empty = [];
  insert x xs = x : xs
}
```

- In a class body, `type F<a>` with nothing behind it, with `: kind` or with
  an injectivity annotation `= r | r -> a` declares a family; `type F<a> = T`
  is the default instance.
- `data` and `newtype` instances in an instance body take constructors in
  the ordinary or the GADT form, and `deriving` clauses. The record shorthand
  is not available for them (`syntax/instance-shorthand`): write the
  constructor.
- `TypeFamilies` is yours to enable.

### Default signatures

`default` in front of a signature in a class body:

```curly
class Describe<a> {
  describe : a -> String
  default describe : Show<a> => a -> String
  fn describe(x) = show(x)
}
```

```haskell
class Describe a where {
  describe :: a -> String;
  default describe :: Show a => a -> String;
  describe x = show x
}
```

`DefaultSignatures` is switched on.

### Standalone deriving

A standalone deriving declaration is an instance declaration with `deriving`
after the keyword and no body. A strategy, or `via` and a type, comes
before the instance head.

```curly
instance deriving Show<Color>
instance deriving Eq<a> => Eq<Box<a>>
instance deriving stock Show<a> => Show<Box<a>>
instance deriving newtype Num<Age>
instance deriving anyclass ToJSON<Color>
instance deriving via Sum<Int> Monoid<Score>
```

```haskell
deriving instance Show Color;
deriving instance Eq a => Eq (Box a);
deriving stock instance Show a => Show (Box a);
deriving newtype instance Num Age;
deriving anyclass instance ToJSON Color;
deriving via (Sum Int) instance Monoid Score
```

The type after `via` is one type application (`Sum<Int>`) or a type in
parentheses. `StandaloneDeriving` is switched on, and `DerivingStrategies`
or `DerivingVia` when a strategy or `via` is used. An overlap pragma goes
directly in front of the head: `instance deriving stock {-# OVERLAPPING #-} Show<T>`.

## Type and data families

```curly
type family Elem<c> : Type
type instance Elem<[a]> = a

type family If<c: Bool, t: k, e: k> : k where {
  If<'True, t, _> = t
  If<'False, _, e> = e
}

type family a + b where {
  'Z + n = n
  forall m n. 'S<m> + n = 'S<m + n>
}

type family Wrapped<a> = r | r -> a

data family Vec<a>
data instance Vec<Bool> = VBool(Integer, Int)
newtype instance Vec<()> = VUnit(Int) deriving (Show)
data instance Vec<Int> where {
  VInt : [Int] -> Vec<Int>
}
```

```haskell
type family Elem c :: Type;
type instance Elem [a] = a;

type family If (c :: Bool) (t :: k) (e :: k) :: k where {
  If 'True t _ = t;
  If 'False _ e = e
};

type family a + b where {
  'Z + n = n;
  forall m n. 'S m + n = 'S (m + n)
};

type family Wrapped a = r | r -> a;

data family Vec a;
data instance Vec Bool = VBool Integer Int;
newtype instance Vec () = VUnit Int deriving (Show);
data instance Vec Int where {
  VInt :: [Int] -> Vec Int
}
```

- The head of a family is a declaration head: `F<a, b: Kind>`, or an
  operator between two variables. The result kind follows as `: kind`.
- A closed family has its equations after `where`, in braces, one per line
  or separated by `;`. An equation is `lhs = type`; explicit binders are
  written `forall a b. lhs = type`.
- An injectivity annotation is Haskell's: `= r | r -> a`, the result
  variable optionally with a kind, `= (r : Type) | r -> a`. It needs
  `TypeFamilyDependencies`.
- The left-hand side of an instance is a type application whose arguments
  are types: `Elem<[a]>`, `Vec<Maybe<a>>`.
- `data instance` and `newtype instance` take constructors in the ordinary
  or the GADT form, a kind, and `deriving` clauses, but not the record
  shorthand.
- `TypeFamilies` is yours to enable. An explicit `forall` switches on
  `ExplicitForAll`, a kind on a head `KindSignatures`.

### Role annotations

```curly
type role Ptr nominal
type role Both representational phantom _
```

The output is the same text. A role is `nominal`, `representational`,
`phantom` or `_`. `RoleAnnotations` is yours to enable.

## Pattern synonyms

The parameters of a pattern synonym are written like those of a function,
in parentheses; the right-hand side is a pattern.

```curly
pattern Pair : a -> b -> (a, b)
pattern Pair(x, y) = (x, y)

pattern Head(x) <- x :: _

pattern Pos(n) <- (positive -> Just(n)) where {
  fn Pos(n) = abs(n)
}

pattern Point { px, py } = (px, py)

pattern Zero = 0

pattern (:>)(a, b) = (a, b)

pattern Shown : () => Show<a> => a -> Showy
pattern Shown(x) = MkShowy(x)
```

```haskell
pattern Pair :: a -> b -> (a, b);
pattern Pair x y = (x, y);

pattern Head x <- x : _;

pattern Pos n <- (positive -> Just n) where {
  Pos n = abs n
};

pattern Point { px, py } = (px, py);

pattern Zero = 0;

pattern (:>) a b = (a, b);

pattern Shown :: () => Show a => a -> Showy;
pattern Shown x = MkShowy x
```

- `=` defines a synonym that works as a pattern and as an expression; `<-`
  one that is a pattern only.
- `<- pat where { fn Name(...) = ... }` adds the function that builds a value.
  The `where` block contains only clauses of that function; this is the one
  place where the name after `fn` is upper-case. The builder takes no inline
  annotations: its type is the type of the pattern synonym.
- `pattern Name { field, ... }` declares a record pattern synonym.
- An operator name is written in parentheses, with the parameters behind it:
  `pattern (:>)(a, b)`. The infix form of the head is not available.
- `pattern Name : type` is the signature; several names can share one. The
  required context comes first and the provided context second, as in
  Haskell.
- In export and import lists a pattern synonym is `pattern Name`, or it is
  bundled with a type: `Shape(.., Square)`.
- `PatternSynonyms` is switched on. A pattern synonym can only be declared
  at the top level.

## Foreign and default declarations

```curly
foreign import ccall unsafe "math.h sin" c_sin : CDouble -> CDouble
foreign import capi "stdlib.h abs" c_abs : CInt -> CInt
foreign import ccall "wrapper" mkCallback : (CInt -> IO<CInt>) -> IO<FunPtr<CInt -> IO<CInt>>>
foreign export ccall hsAdd : CInt -> CInt -> CInt

default (Integer, Double)
```

```haskell
foreign import ccall unsafe "math.h sin" c_sin :: CDouble -> CDouble;
foreign import capi "stdlib.h abs" c_abs :: CInt -> CInt;
foreign import ccall "wrapper" mkCallback :: (CInt -> IO CInt) -> IO (FunPtr (CInt -> IO CInt));
foreign export ccall hsAdd :: CInt -> CInt -> CInt;

default (Integer, Double)
```

Everything between `import` or `export` and the name (calling convention,
safety, the entity string) is copied as it is. The name is the last word
before the colon; the type is a curly type. `CApiFFI` and the other
extensions a calling convention needs are yours to enable.

## Lists and other expressions

| curly | Haskell | |
|---|---|---|
| `[1, 2, 3]`, `[]`, `x :: xs` | `[1, 2, 3]`, `[]`, `x : xs` | |
| `[1 .. 10]`, `[1, 3 .. 9]`, `[1 ..]` | the same | |
| `[x * 2 \| let x <- xs, even(x), let y = x + 1]` | `[x * 2 \| x <- xs, even x, let { y = x + 1 }]` | generators are `let p <- e` |
| `[a \| let a <- xs \| let b <- ys]` | `[a \| a <- xs \| b <- ys]` | parallel branches; `ParallelListComp` is switched on |
| `(a, b, c)`, `()` | the same | |
| `(e : T)` | `(e :: T)` | annotation; needs the parentheses |
| `{ let y = f(x); y + 1 }` | `(let { y = f x } in y + 1)` | there is no `let ... in`; use a block |
| `_`, `_name` | the same | typed holes (but see the `_` placeholder) |
| `{-# SCC "x" #-} f(x)` | `{-# SCC "x" #-} f x` | |

A generator without its `let` (`[a | a <- xs]`, Haskell's notation) is the
error `syntax/stray-bind-arrow`, reported at the arrow.

In a list comprehension leave a space before the `|` when the element
expression is the variable `hs`: `[hs| ` starts a raw block.

## Pragmas and language extensions

Pragmas are written as in Haskell, `{-# ... #-}`, in the position where they
stand in Haskell: file header pragmas (`LANGUAGE`, `OPTIONS_GHC`,
`OPTIONS_HADDOCK`), declaration pragmas (`INLINE`, `NOINLINE`, `INLINABLE`,
`SPECIALIZE`, `RULES`, `ANN`, `COMPLETE`, `MINIMAL`, `DEPRECATED`, `WARNING`),
and the ones that precede a type, an instance head, an import or an
expression (`UNPACK`, `OVERLAPPING`, `SOURCE`, `SCC`, ...).

Four declaration pragmas contain types or expressions. Their content is
written in curly notation and translated, with every name at its source
position:

| curly | Haskell |
|---|---|
| `{-# SPECIALIZE f : Map<Int, a> -> a #-}` | `{-# SPECIALIZE f :: Map Int a -> a #-}` |
| `{-# SPECIALIZE INLINE [1] f : Int -> Int, Bool -> Bool #-}` | `{-# SPECIALIZE INLINE [1] f :: Int -> Int, Bool -> Bool #-}` |
| `{-# SPECIALIZE instance Eq<T<Int>> #-}` | `{-# SPECIALIZE instance Eq (T Int) #-}` |
| `{-# RULES "map/map" forall f g xs. map(f, map(g, xs)) = map(f . g, xs) #-}` | `{-# RULES "map/map" forall f g xs. map f (map g xs) = map (f . g) xs #-}` |
| `{-# ANN f Just("note") #-}`, `{-# ANN type T "note" #-}`, `{-# ANN module "note" #-}` | `{-# ANN f (Just "note") #-}`, ... |
| `{-# COMPLETE P, Q : T #-}` | `{-# COMPLETE P, Q :: T #-}` |

`SPECIALISE` is accepted as well. A binder of a rule may have a type,
`forall (x : Int) y.`; a rule may have a phase, `"name" [2] forall ...`. The
rules of one `RULES` pragma are separated like statements, by a line break or
a `;`, and a rule may continue on the next line after its name, after
`forall ... .` and around its `=`. Writing `::` where the pragma takes `:` is
the error `syntax/pragma-double-colon`.

Every other pragma is copied unchanged, whatever it contains. In front of
the `module` line every pragma belongs to the file header, whatever its name
(`{-# HLINT ... #-}`, for example).

```curly
{-# LANGUAGE ScopedTypeVariables #-}
module Fast (double)

{-# INLINE [1] double #-}
{-# SPECIALIZE double : Int -> Int #-}
fn double<a>(x: a): a where Num<a> = x + x

{-# RULES
"double/double" forall (x : Int). double(double(x)) = 4 * x
  #-}
```

### The automatic `LANGUAGE` pragma

Every generated file starts with a `LANGUAGE` pragma written by the
translator. It always contains `LexicalNegation`. The other extensions in it
are those whose only effect is to allow a piece of syntax that the file
actually uses:

`BangPatterns`, `BinaryLiterals`, `DefaultSignatures`, `DerivingStrategies`,
`DerivingVia`, `EmptyCase`, `EmptyDataDecls`, `ExistentialQuantification`,
`ExplicitForAll`, `ExplicitNamespaces`, `GADTSyntax`, `HexFloatLiterals`,
`InstanceSigs`, `KindSignatures`, `LambdaCase`, `MultiWayIf`,
`NamedFieldPuns`, `NumericUnderscores`, `OverloadedRecordDot`,
`PackageImports`, `ParallelListComp`, `PatternSynonyms` (a pattern synonym,
or `pattern P` in an import or export list), `QualifiedDo`, `RecordWildCards`,
`RecursiveDo`, `StandaloneDeriving`, `TupleSections`, `TypeApplications`,
`TypeOperators` (an operator, a name in backticks or `~` in a type),
`ViewPatterns`.

Everything else is yours to enable, in the file header or in the cabal file:
extensions that affect type checking or that GHC does not treat as syntax
alone (`GADTs`, `TypeFamilies`, `TypeFamilyDependencies`, `RankNTypes`,
`DataKinds`, `ScopedTypeVariables`, `MultiParamTypeClasses`,
`FunctionalDependencies`, `FlexibleInstances`, `StandaloneKindSignatures`,
`RoleAnnotations`, `CApiFFI`, `OverloadedStrings`, `StrictData`, ...).
`GHC2021` as the default language is a good base.

One restriction on the file header: `NoLexicalNegation` is an error
(`syntax/no-lexical-negation`), in a `LANGUAGE` pragma and as an `-X` flag in
an `OPTIONS_GHC` pragma alike. The two are one list of switches, and the last
one that names an extension decides.

## Extensions that change the lexing

Some GHC extensions change how a file is split into tokens. curly's lexer
follows them: with the extension on, the spelling means what it means in
Haskell, and with the extension off it is read as before, as an operator or
a bracket. Using a construct without its extension is an error that names
the extension (`syntax/extension-off`).

An extension is switched in three places, which form one list; the last
switch that names an extension decides:

- `-X EXT` on the command line of `curly check`, `curly build`, `curly-lsp`
  or the `-pgmF` preprocessor, for what the cabal file turns on for the whole
  package (`default-extensions`);
- a `LANGUAGE` pragma in the file header;
- an `-X` flag in an `OPTIONS_GHC` pragma in the file header.

The file header ends at the `module` line or, in a file without one, at the
first declaration. A pragma further down does not change the lexing.

| Extension | What it adds |
|---|---|
| `MagicHash` | names and literals that end in `#` |
| `UnboxedTuples`, `UnboxedSums` | the brackets `(#` and `#)` |
| `OverloadedLabels` | `#name` |
| `ImplicitParams` | `?name`, `let ?name = e` |
| `LinearTypes` | `a %1 -> b`, `a %m -> b` |
| `QuasiQuotes` | `[name\| text \|]` |
| `TemplateHaskell` | splices, quotation brackets, name quotes |
| `TemplateHaskellQuotes` | quotation brackets and name quotes; splices only inside a quotation |
| `CPP` | preprocessor directives |
| `MultilineStrings` | `"""` strings, copied to the output as they are |
| `Arrows`, `StaticPointers`, `TransformListComp` | nothing; see [below](#extensions-without-a-notation) |

`NegativeLiterals` changes nothing in curly: negation is always that of
`LexicalNegation`.

### `MagicHash` and unboxed tuples and sums

Under `MagicHash` a name may end in `#`, and so may a literal: `1#`, `2##`,
`'c'#`, `"s"#`, `1.5##`. The hash belongs to the token.

Under `UnboxedTuples` or `UnboxedSums`, `(#` and `#)` are brackets, in
expressions, patterns and types: `(# a, b #)`, `(# #)`, and for a sum
`(# Int | Bool #)` with the alternatives `(# x | #)` and `(# | y #)`.

```curly
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Unboxed (sumProd, divide)

import GHC.Exts (Int(I#), Int#, quotRemInt#, (*#), (+#))

fn sumProd(a: Int#, b: Int#): (# Int#, Int# #) = (# a +# b, a *# b #)

fn divide(a: Int, b: Int): (Int, Int) = match ((a, b)) {
  (I#(x#), I#(y#)) -> match (quotRemInt#(x#, y#)) {
    (# q#, r# #) -> (I#(q#), I#(r#))
  }
}
```

```haskell
sumProd :: Int# -> Int# -> (# Int#, Int# #)
sumProd a b = (# a +# b, a *# b #)

divide :: Int -> Int -> (Int, Int)
divide a b = case ((a, b)) of {
  (I# x#, I# y#) -> case (quotRemInt# x# y#) of {
    (# q#, r# #) -> (I# q#, I# r#) } }
```

Two things to know:

- A token that ends in `#` is not followed directly by a prefix symbol:
  `x#-1` and `p#.f` are errors (`lex/after-magic-hash`). Write `x# - 1` and
  `(p#).f`.
- `(#` is the bracket whatever follows it, as in GHC. An operator section or
  an operator name that starts with `#` needs a blank: `( # )`, `( #. x)`,
  and a label in an argument list is written `f( #name)`.

### Overloaded labels

Under `OverloadedLabels`, `#name` is a label: one token, written without a
blank and not directly after an operand.

```curly
{-# LANGUAGE OverloadedLabels #-}
module Labels (width, both)

let width = #width

fn both(f) = (f(#left), f(#right))
```

The operator `#` is still there, with a blank on both sides (`a # b`).
`a#b` is the error `lex/tight-label`, and `a #b`, a label directly after an
operand, is `syntax/prefix-after-operand`: arguments go in parentheses. The
name of a label is an identifier; the quoted form `#"any text"` is not
available.

### Implicit parameters

Under `ImplicitParams`, `?name` is an implicit parameter. It is used like a
variable, bound by a statement of a block, and declared by a constraint.

```curly
{-# LANGUAGE ImplicitParams #-}
module Greeting (greet, formal)

fn greet(who: String): String where (?greeting : String) = ?greeting ++ ", " ++ who

fn formal(who: String): String = {
  let title = "dear "
  let ?greeting = "good day"
  greet(title ++ who)
}
```

```haskell
greet :: (?greeting :: String) => String -> String
greet who = ?greeting ++ ", " ++ who

formal :: String -> String
formal who = let { title = "dear " } in let { ?greeting = "good day" } in
  greet (title ++ who)
```

- `let ?x = e` is a statement of a block, pure or monadic, and the parameter
  is in scope in the statements after it. It is a group of its own: it is
  not merged with the `let` statements around it, and it takes no type
  annotation. Anywhere else, at the top level or in a `where`, it is the
  error `syntax/implicit-param-binding`.
- The constraint is `(?x : T)`, in its parentheses, in a signature, in a
  `where` clause of a function head, or among other constraints:
  `(?x : Int, Show<a>) => a -> String`.
- The operator `?` needs a blank on both sides. `a?b` is
  `lex/tight-implicit-param`, `a ?b` is `syntax/prefix-after-operand`.

### Linear types

Under `LinearTypes`, a `%` in front of a type marks the multiplicity of the
arrow that follows: `a %1 -> b`, `a %m -> b`, `a %'Many -> b`. It is written
as in Haskell, with a blank before the `%` and none after it, wherever a
function type is written: in signatures, in inline annotations, and between
the fields of a GADT constructor.

```curly
{-# LANGUAGE LinearTypes, GADTs #-}
module Linear (swap, apply, Box(..))

swap : (a, b) %1 -> (b, a)
fn swap((x, y)) = (y, x)

fn apply<a, b>(f: a %1 -> b, x: a): b = f(x)

data Box<a> where {
  Box : a %1 -> Box<a>
}
```

In an expression `%` is an ordinary operator and wants a blank on both
sides or on neither; `a %b` is `syntax/operator-spacing`.

### Quasi-quotes

Under `QuasiQuotes`, `[name|` starts a quasi-quote when nothing separates
the bracket, the name and the bar. The name may be qualified. Everything up
to the first `|]` is the text of the quote; it is not curly, and it is
copied to the output character for character, line breaks included. A
quasi-quote stands where an expression, a pattern or a type can stand, and
at the top level as a declaration.

```curly
{-# LANGUAGE QuasiQuotes #-}
module Queries (byName, Row, isAll)

import Database.Quoters (row, sql)

[row|name text, age int|]

let byName = [sql|
  select * from people   -- this is SQL, not curly
  where name = ?
|]

fn isAll([sql|*|]) = True
fn isAll(_) = False
```

`[hs|` is always a raw block. A list comprehension over a variable needs a
blank, as in Haskell: `[x | let x <- xs]`. When `TemplateHaskell` is on as
well, `[e|`, `[d|`, `[t|` and `[p|` are quotation brackets, not quasi-quotes.
A quote that is not closed is `lex/unterminated-quasi-quote`.

### Template Haskell

Under `TemplateHaskell`:

| | curly | Haskell |
|---|---|---|
| splice | `$name`, `$(f(x))` | `$name`, `$(f x)` |
| typed splice | `$$name`, `$$(f(x))` | `$$name`, `$$(f x)` |
| expression quotation | `[\| f(x) \|]`, `[e\| f(x) \|]` | `[\| f x \|]` |
| typed quotation | `[\|\| f(x) \|\|]` | `[\|\| f x \|\|]` |
| type quotation | `[t\| Maybe<Int> \|]` | `[t\| Maybe Int \|]` |
| pattern quotation | `[p\| Just(x) \|]` | `[p\| Just x \|]` |
| declaration quotation | `[d\| fn f(x) = x \|]` | `[d\| f x = x \|]` |
| name quote | `'f`, `'Just`, `'(+)`, `''Maybe` | the same |

What stands inside a splice or a quotation is curly notation and is
translated like any other code, with its positions. A splice stands where an
expression, a pattern or a type can stand, and at the top level as a
declaration. The declarations of `[d| ... |]` are separated like the
declarations of a file, by line breaks or `;`.

```curly
{-# LANGUAGE TemplateHaskell #-}
module Generated (cube, names, Colour(..))

import Gen (describe, mkConst, power)

data Colour = Red | Green

$(mkConst("seven", 7))

$([d|
  fn double(n: Int): Int = n * 2
  let limit: Int = 10
|])

fn cube(x: Int): Int = $(power(3))(x)

let names: [String] = [$(describe('cube)), $(describe('Red)), $(describe(''Colour))]
```

```haskell
data Colour = Red | Green

$(mkConst "seven" 7)

$([d|
  double :: Int -> Int
  double n = n * 2
  limit :: Int
  limit = 10
  |])

cube :: Int -> Int
cube x = $(power 3) x

names :: [String]
names = [$(describe 'cube), $(describe 'Red), $(describe ''Colour)]
```

- A splice is the prefix form of `$`: no blank after it, and not directly
  after an operand. `f $ x` and `f$x` are the operator, as before.
  `f $x` is `syntax/prefix-after-operand`; write `f($x)`.
- After `$` or `$$` comes a name or a parenthesis; anything else is
  `syntax/splice-form`.
- A declaration splice needs its `$`. The bare form of Haskell, a top-level
  line `makeLenses(''T)`, is `syntax/bare-splice`: write `$(makeLenses(''T))`.
- A character literal wins over a name quote: `'a'` is a character. The name
  follows its tick directly (`' f` is `syntax/name-quote`).
- `TemplateHaskellQuotes` gives the quotations and the name quotes. A splice
  is then allowed inside a quotation, `[| $x + 1 |]`, and nowhere else.

### CPP

Under `CPP`, a line whose first character is `#`, followed by the name of a
directive (`if`, `ifdef`, `ifndef`, `elif`, `else`, `endif`, `define`,
`undef`, `include`, `error`, `warning`, `line`, `pragma`), is a preprocessor
directive. A directive that ends in a backslash continues on the next line.
The line is copied to the output unchanged, in the first column of a line of
its own, and the lines around it keep their positions.

A directive ends the statement before it and stands between the items of a
sequence: between the pragmas of the file header, the imports, the
declarations of a file, the members of a class or an instance, the
constructors of a GADT-style declaration, the statements of a block and the
alternatives of a `match`. Each branch of a conditional has to hold complete
items.

```curly
{-# LANGUAGE CPP #-}
module Compat (order, describe, limit)

#if MIN_VERSION_base(4,8,0)
import Data.List (sortOn)
#else
import Data.List (sortBy)
import Data.Ord (comparing)
#endif

#define LIMIT 10

let limit: Int = LIMIT

#if MIN_VERSION_base(4,8,0)
fn order(xs: [(Int, String)]): [(Int, String)] = sortOn(fst, xs)
#else
fn order(xs: [(Int, String)]): [(Int, String)] = sortBy(comparing(fst), xs)
#endif

fn describe(n: Int): String = match (n) {
#ifdef WITH_ZERO
  0 -> "zero"
#endif
  _ -> "something"
}
```

```haskell
#if MIN_VERSION_base(4,8,0)
import Data.List (sortOn);
#else
import Data.List (sortBy);
import Data.Ord (comparing);
#endif

#define LIMIT 10

limit :: Int;
limit = LIMIT;

#if MIN_VERSION_base(4,8,0)
order :: [(Int, String)] -> [(Int, String)];
order xs = sortOn fst xs;
#else
order :: [(Int, String)] -> [(Int, String)];
order xs = sortBy (comparing fst) xs;
#endif

describe :: Int -> String;
describe n = case (n) of {
#ifdef WITH_ZERO
  0 -> "zero";
#endif
  _ -> "something"
}
```

What curly does and does not do with the preprocessor:

- curly does not run it and does not evaluate conditions. It reads the items
  of every branch, so all branches have to be valid curly.
- A directive inside parentheses, a list, type arguments or the middle of an
  expression is the error `cpp/directive-position`. Move the conditional out
  to whole declarations, statements or alternatives.
- A block that contains a directive is translated to a `do` block with one
  `let` per binding, also where it is pure (GHC accepts a `do` that ends in
  an expression for any type). Bindings on the two sides of a directive
  cannot refer to each other recursively, and the check for duplicate
  definitions is off in such a block.
- A macro without parameters is an identifier to curly and reaches the
  preprocessor as written. A macro with parameters cannot be called from
  curly code: `F(a, b)` is a curly call and comes out as `F a b`. Call it
  inside a raw block.
- The `#` has to be in the first column. `# define` with blanks after the
  hash is read, a directive indented by blanks is not.
- In the generated file the positions are given with `#line` directives
  instead of `LINE` pragmas, because the preprocessor would not keep the
  pragma on its line. `#include` is resolved by GHC from the generated file:
  name the directory in `include-dirs`.
- The `-pgmF` preprocessor cannot be used for such a file (`pgmf/cpp`); use
  `curly build`.

### Extensions without a notation

Arrow notation (`Arrows`), `static` forms (`StaticPointers`) and the
`then group by` family of comprehensions (`TransformListComp`) have no curly
notation. Write them in a [raw block](#raw-blocks) and switch the extension
on in the file header. While the extension is on, the words it reserves in
Haskell cannot be used as names in the curly code of the file either
(`lex/extension-keyword`): `proc` and the operators `-<`, `>-`, `-<<`, `>>-`
under `Arrows`, `static` under `StaticPointers`, `by` and `using` under
`TransformListComp`.

## Raw blocks

A raw block is the escape hatch: Haskell text that is copied into the output
as it is.

```text
[hs| haskell text |]
[hs:TAG| haskell text that may contain |] |TAG]
```

The short form ends at the first `|]`. The long form takes any identifier as
its tag and ends at `|` followed by the tag and `]`.

The position of the block decides what its content has to be. curly does not
parse the content.

| Position | Content | Written to the output as |
|---|---|---|
| declaration: top level, `where { }`, class and instance bodies, among the declarations of a block | one or more Haskell declarations | the text, with separators added |
| among the imports | import declarations | the text |
| expression | one expression | `( text )` |
| type | one type | `( text )` |
| pattern | one pattern | `( text )` |

A raw block that is the last statement of a block is read as an expression;
anywhere else in a block it is a declaration. There is no raw form for a
single `match` alternative, constructor declaration or export item; put the
whole enclosing declaration in a raw block.

```curly
{-# LANGUAGE GADTs, StandaloneDeriving, TypeFamilies #-}
module Raw (Expr(..), eval, pairs)

import Data.List (sortOn)
[hs| import Data.Map qualified as M |]

[hs|
data Expr a where
  IntE  :: Int -> Expr Int
  BoolE :: Bool -> Expr Bool

deriving instance Show (Expr a)
|]

class Container<f> {
  [hs| type Elem f |]
  cmap : (Elem<f> -> Elem<f>) -> f -> f
}

fn eval<a>(e: Expr<a>): a = match (e) {
  IntE(n) -> n
  BoolE(b) -> b
}

fn apply(f: [hs| forall x. x -> x |], n: Int): Int = f(n)

fn pairs(m) = sortOn(fst, [hs| M.toList m |])

let bars = [hs:END| [c | c <- "|]", c == '|'] |END]
```

```haskell
{-# LANGUAGE GADTs, StandaloneDeriving, TypeFamilies #-}
module Raw (Expr(..), eval, pairs) where {

import Data.List (sortOn);
import Data.Map qualified as M;

data Expr a where
  IntE  :: Int -> Expr Int
  BoolE :: Bool -> Expr Bool

; deriving instance Show (Expr a)
;

class Container f where {
  type Elem f;
  cmap :: (Elem f -> Elem f) -> f -> f
};

eval :: forall a. Expr a -> a; eval e = case (e) of {
  IntE n -> n;
  BoolE b -> b
};

apply :: (forall x. x -> x) -> Int -> Int; apply f n = f n;

pairs m = sortOn fst (M.toList m);

bars = ([c | c <- "|]", c == '|'])
}
```

Rules:

- **The text stays where it is.** Raw text keeps its lines and columns in the
  output; the delimiters are replaced by white space or parentheses of the
  same width. Errors that GHC reports inside a raw block therefore point at
  the right place, and layout inside the block works as written.
- **A declaration block is laid out by its first line.** The generated module
  uses explicit braces, in which GHC inserts no semicolons, so the translator
  adds them: the column of the first token of the block is the base column,
  and every later line that starts in that column outside of brackets starts
  a new declaration. Lines indented further continue the declaration, and
  `where`, `do`, `of` blocks inside it are laid out by GHC as usual. A line
  that starts to the left of the base column is an error (`raw/dedent`).
- A declaration block that ends inside an open layout block must be the last
  thing on its line (`raw/code-after-block`).
- **Extensions are shared with the rest of the file.** A raw block is compiled
  under the same `LANGUAGE` set as the curly code around it, including
  `LexicalNegation` always and `OverloadedRecordDot` when the file uses field
  access. Inside a raw block write composition with spaces (`f . g`),
  parenthesise negations (`(-x) ^ 2` or `-(x ^ 2)`), and do not start a line
  of a `do` block with `- x`.
- Extensions that the raw text needs are yours to enable, in the file header
  or in the cabal file. One that changes the lexing applies to the curly code
  of the file as well (see
  [Extensions that change the lexing](#extensions-that-change-the-lexing)),
  and one that the cabal file enables has to be passed to curly with `-X`.
- `[hs|` always starts a raw block, whatever extensions are on.

Two more escape routes need no syntax: a `.curly` module is an ordinary
module, so a component can mix it freely with hand-written `.hs` modules; and
pragmas are passed through unchanged, so a new pragma needs no support from
curly.

## Unsupported Haskell features

The constructs below are not supported at present. The usual way around is
a raw block, as in the previous section; where that does not work, the table
says so.

| Haskell feature | Reported as | What to do |
|---|---|---|
| Arrow notation, `TransformListComp`, `static` | not parsed | raw expression block, with the extension in the file header |
| A declaration splice without `$` | `syntax/bare-splice` | `$(...)` |
| A quoted label, `#"text"` | `syntax/quoted-label` | raw expression block |
| A preprocessor directive inside an expression or a bracket | `cpp/directive-position` | conditionals around whole declarations, statements or alternatives; or a raw block |
| A call of a preprocessor macro with parameters | none: it is read as a curly call | raw block |
| Several implicit parameters bound at once (`let ?x = 1; ?y = 2`) | `let ?x` statements bind one after the other | raw expression block |
| `import M qualified` | `syntax/import-qualified-post` | `import qualified M`, or a raw block among the imports |
| An unqualified import with an alias (`import M as N`, `import M as N (x)` in Haskell's sense) | `import M as N` is read as a qualified import; with a list `syntax/import-alias-list` | a raw block among the imports |
| Infix definitions (`a <+> b = ...`, ``a `plus` b = ...``), also in `let`, `where` and instance bodies | `syntax/infix-definition`, `syntax/operator-in-pattern` | `fn (<+>)(a, b) = ...`, `fn plus(a, b) = ...` |
| An operator bound as a pattern (`let (<+>) = f`) | `syntax/operator-binding` | `fn (<+>)() = f` |
| Infix head of a pattern synonym (`pattern x :> y = ...`) | `syntax/pattern-infix-head` | `pattern (:>)(x, y) = ...` |
| An operator constructor in prefix form in a pattern (`(:+)(a, b)`) | `syntax/operator-constructor-prefix` | `a :+ b` |
| Record construction or patterns with an operator constructor (`(:+:) { l = 1 }`) | `syntax/operator-constructor-record` | positional form, or a raw block |
| n+k patterns | `syntax/n-plus-k-pattern` | a variable and a guard |
| Or-patterns (`(p1; p2)`) | `syntax/or-pattern` | one alternative for each pattern, or a raw block |
| `data T :: K = ...` (a kind signature with ordinary constructors) | `syntax/kind-signature-body` | GADT form, or kinds on the binders: `data T<a: K> = ...` |
| `type data` | `syntax/type-data` | raw declaration block |
| Datatype contexts (`data Eq a => T a`) | `syntax/datatype-context` | a constraint on the functions or on a constructor |
| A pragma between `data` or `newtype` and the name (`CTYPE`) | `syntax/declaration-head-pragma` | raw declaration block |
| `default Num (Int)` (`NamedDefaults`) | `syntax/named-default` | raw declaration block |
| Nested field update (`r { a.b = v }`, `OverloadedRecordUpdate`) | `syntax/nested-field-update` | nested updates `{ ...r, a = { ...r.a, b = v } }`, or a raw expression block |
| A qualified `mdo` (`M.mdo`) | `syntax/qualified-mdo` | raw expression block; `mdo { }` and `M.do { }` are available |
| A multiplicity on a `let` (`let %1 x = e`) | `syntax/linear-let` | raw expression block |
| The `UnicodeSyntax` spellings of reserved symbols (`∷`, `⇒`, `→`, `←`, `∀`, `★` and the arrow tails), in a file that switches the extension on | `lex/unicode-syntax` | the ASCII spelling; without the extension these are ordinary operator characters |
| The kind `*` | `syntax/star-kind` | `Type`; with `NoStarIsType` in the file header `*` is the type operator |
| Haddock section headings and named chunks in an export list | lint `export-doc-heading` when written as `///` comments | not available |
| Literate Haskell, `.hs-boot` files | | write them in Haskell |

A handful of Haskell spellings that have a curly counterpart are recognised
where an expression or a body is expected, and the diagnostic names the
counterpart:

| Written | Diagnostic | Write instead |
|---|---|---|
| `\x -> e`, `\case`, `case e of`, `do`, `let ... in`, `if ... then` | `syntax/haskell-syntax` | `x => e`, `match { }`, `match (e) { }`, a block `{ }`, a block with `let` statements, `if (c) a else b` |
| `class C a where`, `instance C T where` | `syntax/body-where` | braces directly after the head |
| `module M where` | `syntax/module-where` | `module M` |

## Haskell feature coverage

How each feature of Haskell and GHC is written. *Native*: curly has its own
notation, described in this document. *Pass-through*: the Haskell text is
valid curly as it stands (apart from calls, type arguments and `:`), and is
copied. *Raw block only*: no notation; the Haskell goes into `[hs| ... |]`.
Every native and pass-through row except type abstractions is exercised by
a program of the compile test suite.

| Feature | Status | Notes |
|---|---|---|
| Functions, operators, `where`, guards, local fixity declarations | native | definitions are always in prefix form: `fn (<+>)(a, b)` |
| Signatures, local signatures, `forall`, higher-rank types (`RankNTypes`, `ImpredicativeTypes`) | native | `f : forall a. [a] -> Int`, or inline annotations |
| Partial type signatures | pass-through | `_` in a signature or an annotation, `_ =>` as an extra-constraints wildcard |
| Typed holes | pass-through | `_name` anywhere; a bare `_` as a whole argument is a placeholder, so the hole is `(_)` there |
| Equality constraints `a ~ b`, `a ~~ b` | pass-through | in a context or a `where` constraint list |
| Type applications, in expressions and constructor patterns | native | `read@Int(s)`, `Just@Int(n)`; no space around `@` |
| Type abstractions (`TypeAbstractions`) | native | `fn f(@a, x)`, `(@t) => e`; needs a GHC that has the extension |
| `if`, `MultiWayIf` | native | `if (c) a else b`, `if { | c -> a }` |
| `case`, `LambdaCase`, `\cases` | native | `match (e) { }`, `match { }`, `fn { (a, b) -> e }` |
| View patterns, pattern signatures, bang and lazy patterns, as-patterns | native | `(f -> p)`, `(x : T)`, `!x`, `~x`, `x@p` |
| Record puns and wildcards | pass-through | `P { x, y = q }`, `P { .. }` |
| Record update | native | `{ ...r, x = 1 }`; under `OverloadedRecordUpdate` it uses the `getField` and `setField` in scope |
| `OverloadedRecordDot`, `DuplicateRecordFields`, `NoFieldSelectors` | pass-through | `r.x`, `(.x)`, `(.x.y)` |
| `do`, `mdo`, `rec`, `QualifiedDo`, `ApplicativeDo` | native | a block `{ }`, `mdo { }`, `rec { }`, `M.do { }`; a qualified `mdo` is not supported |
| List comprehensions, parallel comprehensions, monad comprehensions | native | `[e | let x <- xs]` |
| `TransformListComp`, arrow notation, `static` | raw block only | |
| Operator sections, backtick sections, tuple sections | pass-through | `(+ 1)`, `` (`div` 2) ``, `(, x)` |
| Enumerations | pass-through | `[a ..]`, `[a, b .. c]` |
| Negation | native | `LexicalNegation` is always on |
| Numeric literals: hexadecimal, octal, binary, underscores, hexadecimal floats, exponents | pass-through | `NegativeLiterals` and `NumDecimals` change nothing in the notation |
| Character and string literals, all escapes, string gaps | pass-through | |
| `OverloadedStrings`, `OverloadedLists`, `RebindableSyntax` | pass-through | literals, `if` and blocks become what GHC makes of them; under `RebindableSyntax` a literal `-5` is `fromInteger(-5)` |
| Names and operators outside ASCII | pass-through | `UnicodeSyntax` spellings of reserved symbols are not supported |
| `data`, `newtype`, records, strictness and `UNPACK`, empty data types | native | |
| Existential and GADT-style constructors, kind signatures | native | |
| Deriving clauses with strategies and `via`, standalone deriving | native | |
| Type operators, infix or prefix heads (`data a :+: b`, `data (:+:)<a, b>`) | native | `*` is a type operator under `NoStarIsType` |
| Promoted constructors, type-level literals and lists (`DataKinds`) | native | `'Z`, `'[a, b]`, `'(a, b)` |
| Type synonyms, type and data families, role annotations | native | |
| `type data`, datatype contexts | not supported | `type data` in a raw block |
| Classes, instances, functional dependencies, default signatures, associated types, quantified constraints | native | |
| Pattern synonyms | native | the head in prefix form |
| `foreign` and `default` declarations | native | `default` for a named class: raw block |
| Imports: `qualified`, `as`, `hiding`, `safe`, package imports, `{-# SOURCE #-}` | pass-through | `qualified` before the module name only |
| Import and export namespaces `type`, `pattern` | pass-through | |
| Pragmas in the file header, on declarations, in front of expressions | native | types and expressions inside `SPECIALIZE`, `RULES` and `ANN` are in curly notation |
| `MagicHash`, unboxed tuples and sums, overloaded labels, implicit parameters, linear types | native | quoted labels and a multiplicity on `let`: raw block |
| Template Haskell, quasi-quotes | native | |
| CPP | native | directives around whole declarations, statements and alternatives |
| Haddock comments | native | `///`, `//^`, `/** */` on modules, exports, declarations, constructors, fields, arguments and methods; no section headings or named chunks |
| n+k patterns, or-patterns | not supported | |
| Literate Haskell, `.hs-boot` files | not supported | written in Haskell |

When the cabal file enables an extension that changes the lexing, GHC
applies it to the whole generated file. Tell curly with `-X`, so that both
read the file the same way.
