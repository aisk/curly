# curly

[Try it in the browser](https://aisk.github.io/curly/).

curly is a surface syntax for Haskell that looks like the languages with
braces: `fn`, `f(x, y)` calls, `x => e` lambdas, `Map<k, v>` type arguments,
blocks instead of layout. A `.curly` file is translated to ordinary Haskell
source text, which GHC compiles; the semantics, the type system and the
libraries are Haskell's. The translation keeps the source positions, so GHC's
errors point into the `.curly` file.

```curly
module Shapes

import Data.List { sortOn }

export data Shape deriving Show, Eq {
  Circle(Double),
  Rect { width: Double, height: Double },
}

export fn area(s: Shape): Double = match (s) {
  Circle(r) -> pi * r * r
  Rect { width, height } -> width * height
}

export fn describe<a>(label: String, x: a): String where Show<a> = "${label}: #{x}"

export fn firstLarge(limit: Double, shapes: [Shape]): Maybe<Shape> {
  for (let s in sortOn(area, shapes)) {
    if (area(s) > limit) { return Just(s) }
  }
  Nothing
}

export fn totalArea(shapes: [Shape]): IO<Double> {
  let sorted = shapes |> sortOn(area)
  mapM_(s => putStrLn(describe("shape", s)), sorted)
  pure(sum(map(area, sorted)))
}
```

is translated to the equivalent of

```haskell
module Shapes (Shape(..), area, describe, firstLarge, totalArea) where

import Data.List (sortOn)

data Shape
  = Circle Double
  | Rect { width :: Double, height :: Double }
  deriving stock (Show, Eq)

area :: Shape -> Double
area s = case s of
  Circle r -> pi * r * r
  Rect { width, height } -> width * height

describe :: forall a. Show a => String -> a -> String
describe label x = label <> ": " <> show x

firstLarge :: Double -> [Shape] -> Maybe Shape
firstLarge limit shapes =
  foldr (\s next -> if area s > limit then Just s else next) Nothing (sortOn area shapes)

totalArea :: [Shape] -> IO Double
totalArea shapes = do
  let sorted = sortOn area shapes
  mapM_ (\s -> putStrLn (describe "shape" s)) sorted
  pure (sum (map area sorted))
```

(The real output uses explicit braces and semicolons and has `LINE` and
`COLUMN` pragmas in it; it is meant for GHC, not for reading. `curly-tools
to-hs --pretty` prints a version for readers.)

## Status

Early. The translator, the command line tool with a formatter and a small
language server exist and are tested against GHC 9.6.6, but nothing is
released.

Supported: modules, imports and `export`; `let` and `fn` bindings with inline
annotations and `where` constraints, local definitions; calls, lambdas,
blocks, `match`, `if`, `let ... else`, pipes, string interpolation and
multi-line strings; `for`, `while`, `return`, `break`, `continue` and `var`,
in pure functions too; `try` with `catch` and `finally`, in `IO`; list
comprehensions, operators and fixity declarations, type arguments; patterns
including records; `data` (plain, records, constructors with their own
types, strict fields), `newtype`, type synonyms and type families; classes
and instances, deriving; `foreign` imports; types with `forall`, contexts
and promoted constructors; documentation comments; splices and
quasi-quotes.

The set of language extensions is fixed. The one choice a project has is
whether string literals can be `Text`, in `curly.toml`. There is no
preprocessor and no way to write Haskell inside a curly file: what curly has
no notation for goes into a Haskell module of the same package.
[docs/language.md](docs/language.md) has the details.

curly's own diagnostics (syntax errors and lint findings) have messages in
English; the rule identifier in brackets, such as
`[syntax/expected-declaration]`, is stable.

## Documentation

- [docs/tutorial/en.md](docs/tutorial/en.md): a tutorial for programmers who
  come from other languages and know little or no Haskell, from the first
  program to a project with cabal
  ([日本語](docs/tutorial/ja.md), [中文](docs/tutorial/zh.md)).
- [docs/language.md](docs/language.md): the language, construct by construct,
  next to the Haskell it stands for.
- [docs/tooling.md](docs/tooling.md): `curly check` and `curly build`, the
  formatter (`curly fmt`), using curly in a cabal package and changing from
  one layout to the other (`curly migrate`), how positions are mapped, the
  lint, GHC's diagnostics in the terms of the source and with hints
  (`curly diag`), the language server, `curly-tools to-hs`.
- [editors/](editors/README.md): attaching `curly-lsp` to an editor; a VS Code
  extension with a grammar for syntax highlighting; a tree-sitter grammar,
  for highlighting in Neovim.
- [examples/gen-dir](examples/gen-dir) and [examples/pgmf](examples/pgmf):
  two small packages, one for each way of building with curly.
- [examples/cabal-custom](examples/cabal-custom) and
  [examples/cabal-hooks](examples/cabal-hooks): templates for a package whose
  setup program runs curly during `cabal build`, with `build-type: Custom`
  and with `build-type: Hooks` (cabal-install 3.14 or later).

## Building

GHC 9.4 or later is needed; GHC 9.6.6 and cabal 3.12 are the main tested
toolchain. curly-tools and the `compile` suite use the `ghc` library and
build with GHC 9.6 only; with another compiler `cabal build all` leaves them
out. The Haskell that `curly` writes can be tested with other compilers (see
below).

    cabal build all
    cabal run curly -- check path/to/File.curly
    cabal install curly curly-lsp

The commands:

    curly check FILE|DIR...              diagnostics, nothing is written
    curly build [SOURCE-DIR...]          translate a source tree to Haskell files
    curly fmt [-w | --check] FILE|DIR... format curly source
    curly diag -- COMMAND...             run a build; GHC's types in curly notation, with hints
    curly migrate --to=pgmf|gen [DIR...] change between the two project layouts
    curly-lsp                            the language server
    curly-tools to-hs [--pretty] FILE    curly to Haskell, for GHC or for readers

Each prints its options with `--help`.

`curly build --watch` polls the modification times of the sources by default,
so that the tool depends on GHC's boot libraries only. With the cabal flag
`fsnotify` it uses file system notifications instead:

    cabal build curly --constraint='curly +fsnotify'

## Tests

    cabal test all

| Suite | Package | What it does |
|---|---|---|
| `fast` | curly-core | lexer, parser, emitter golden files, `curly.toml`, invariant checker, lint, the formatter (golden files, its guarantees on every `.curly` file of the repository and on generated input), property tests, the code blocks of `docs/`, the diagnostics the tutorial shows for its wrong examples and the equality of the code blocks of its translations, and the parser, the hints and the rewriting for GHC's diagnostics on output recorded from GHC 9.4.8, 9.6.6 and 9.12.4; no compiler involved |
| `loops` | curly-core | the conditions under which the language has `var` and `while`: no package or mutable cell behind them, no change to the type of a function, no helper functions left after optimisation, as fast as a tail-recursive function |
| `cli` | curly | runs the `curly` executable: `build`, `check`, `diag`, `fmt`, `migrate`, the `-pgmF` entry point |
| `compile` | curly | runs GHC on the emitter's output: programs are compiled with `-Wall -Werror` and run, positions are compared with GHC's lexer, planted errors must be reported at the curly token, formatted programs must print what they printed before, the example packages are built, the code blocks of the tutorial are compiled, its programs must print the output it shows and GHC must report the messages it shows |
| `lsp` | curly-lsp | the protocol, the position conversion, the outline, formatting, the diagnostics of a build, the proxy for haskell-language-server against a scripted stand-in, the server as a process (one test translates a file and runs GHC on it) |
| `heavy` | curly-tools | `to-hs --pretty` on sample files: GHC's parser compares the result with the plain translation, and both are compiled and run; the command line of `curly-tools` |

`compile` needs `ghc-9.6.6` (or the compiler named by `CURLY_TEST_GHC`) and
`cabal` on the PATH, `lsp` needs that compiler too, `heavy` and `loops` need
`ghc`; `loops` takes a list of other compilers from `CURLY_TEST_GHCS`. With

    CURLY_TEST_OTHER_GHCS="ghc-9.4.8 ghc-9.12.4" cabal test curly:test:compile

the test programs are also built and run with those compilers; the same
variable makes `lsp` repeat its build test with them.

The `build-type: Hooks` example needs a newer cabal than the tested
toolchain and a package from Hackage, so `compile` builds it only when it is
told what to use:

    CURLY_TEST_HOOKS="cabal-3.14.2.0 ghc-9.12.4" cabal test curly:test:compile

names a cabal-install (3.14 or later) and a compiler that comes with the
Cabal library 3.14. cabal is run with `--offline`: `Cabal-hooks` has to be in
its store or its download cache already.

`lsp` talks to a real haskell-language-server only when it is told which:

    CURLY_TEST_HLS="haskell-language-server-9.12.4 ghc-9.12.4 cabal-3.14.2.0" cabal test curly-lsp:test:lsp

names a haskell-language-server, the compiler it was built for and a cabal.
The test opens a copy of `examples/gen-dir` through `curly-lsp --hls` and
checks a planted type error, hover, definitions, references and completion
at the positions of the `.curly` files; it prints how long the answers took
and how much memory the language server used. It needs no network.

Every compiler, build tool and generated program a suite starts has a time
limit and is killed with its process group when it is reached, so a hang
fails the test; the generated programs also run with a heap limit.

The `.curly` files of the repository and the `curly` code blocks of `docs/`
are kept formatted, and `fast` fails when `curly fmt` would change one. The
few test inputs whose odd layout is the point are listed in
`curly-core/test/FormatTests.hs`.

Golden files live in `curly-core/test/golden`; run the suite with
`--test-options=--accept` to update them after an intended change.

## Layout

    curly-core/   library: lexer, syntax tree, parser, emitter, invariant
                  checker, lint; test-suites `fast` and `loops`
    curly/        the `curly` executable; test-suites `cli` and `compile`
    curly-lsp/    the `curly-lsp` language server; test-suite `lsp`
    curly-tools/  `curly-tools to-hs`, which needs GHC's parser;
                  test-suite `heavy`
    curly-web/    the playground: curly-core as WebAssembly and a static page
    editors/      editor configuration for curly-lsp, the VS Code extension,
                  the tree-sitter grammar
    examples/     minimal packages built with curly, one for each way
    docs/         tutorial, language guide and tooling guide
