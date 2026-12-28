# curly

curly is another syntax for Haskell, for people used to languages with
braces: `f(x, y)` calls, `x => e` lambdas, `Map<k, v>` types, and blocks
instead of layout. It also has `for`, `while`, `return` and `var`, which work
in pure functions too.

```curly
module Main

import Data.List { sortOn }
import Data.Map.Strict as Map { Map }
import Data.Ord { Down(..) }

fn count<k>(items: [k]): Map<k, Int> where Ord<k> {
  var counts = Map.empty
  for (let item in items) {
    counts = Map.insertWith((+), item, 1, counts)
  }
  counts
}

let main: IO<Unit> = do {
  let text = getContents?
  let top = count(words(text)) |> Map.toList |> sortOn(((_, n)) => Down(n)) |> take(3)
  for (let (word, n) in top) {
    putStrLn("${word}: #{n}")
  }
}
```

A `.curly` file is translated to Haskell source, which GHC compiles. The
semantics, the type system and the libraries stay Haskell's: `count` above is
a pure function, and it means the same as

```haskell
count :: Ord k => [k] -> Map k Int
count items = foldl' (\counts item -> Map.insertWith (+) item 1 counts) Map.empty items
```

You can [try it in the browser](https://aisk.github.io/curly/).

## Features

**Data types and pattern matching.** Constructors and records are declared in
braces and taken apart with `match`.

```curly
data Shape deriving Show, Eq {
  Circle(Double),
  Rect { width: Double, height: Double },
}

fn area(s: Shape): Double = match (s) {
  Circle(r) -> pi * r * r
  Rect { width, height } -> width * height
}
```

**Loops and early return in pure code.** `for`, `while`, `var`, `return`,
`break` and `continue` are translated to folds and recursion. No mutable cell
is involved, and the type of the function doesn't change.

```curly
fn firstLarge(limit: Double, shapes: [Shape]): Maybe<Shape> {
  for (let s in shapes) {
    if (area(s) > limit) { return Just(s) }
  }
  Nothing
}
```

**`?` runs an action.** It takes the result of an action where Haskell has
`<-` in a `do` block. In a string, `${…}` inserts
a string and `#{…}` shows any other value.

```curly
fn greet(name: String): IO<Unit> {
  let line = getLine?
  putStrLn("${name} says ${line}, #{length(line)} characters")
}
```

**The rest of Haskell.** Type classes, GADTs, type families, `forall`,
deriving, list comprehensions and Template Haskell splices all have a curly
notation. A curly module can import any Haskell module and be imported by one,
so the two can be mixed in one package.

**Errors in your own source.** GHC's errors point to the line and column in
the `.curly` file. `curly diag` also shows their types in curly notation and
adds hints for common mistakes.

**Tools.** There is a formatter, a linter, a language server that can work
with haskell-language-server, and support for cabal and stack.

## Getting started

curly is not on Hackage yet. With GHC 9.4 or later and cabal, install it from
a checkout of this repository:

    cabal install curly curly-lsp

This gives you `curly`, which checks, translates and formats `.curly` files,
and `curly-lsp`, a language server. To use curly in a cabal package, start
from one of the [examples](examples).

## Documentation

- Tutorial, no Haskell needed: [English](docs/tutorial/en.md),
  [日本語](docs/tutorial/ja.md), [中文](docs/tutorial/zh.md)
- [Language guide](docs/language.md): every construct next to its Haskell
- [Tooling guide](docs/tooling.md): the commands, cabal and stack setup
- [Editor setup](editors/README.md): VS Code and Neovim
- [Design decisions](docs/decisions.md) and the [roadmap](docs/roadmap.md)
- [Working on curly](CONTRIBUTING.md): the tests and the source layout
