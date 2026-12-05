# curly tooling

This document describes the programs that come with curly and how to use them
in a project. The language itself is described in [language.md](language.md).

| Program | Package | Purpose |
|---|---|---|
| `curly check` | `curly` | print the diagnostics of files without writing anything |
| `curly build` | `curly` | translate a source tree to a directory of Haskell files |
| `curly ORIGINAL INPUT OUTPUT` | `curly` | the same translation as a GHC preprocessor (`-pgmF`) |
| `curly diag` | `curly` | run a build command, show the types in GHC's messages in curly notation and add hints to its diagnostics |
| `curly fmt` | `curly` | format curly source files |
| `curly migrate` | `curly` | move a package from the generated-directory layout to the preprocessor layout, or back |
| `curly-lsp` | `curly-lsp` | language server: curly's diagnostics in an editor, the outline of a file, formatting; if that is switched on, GHC's diagnostics from the build, or types, hover, completion and definitions from a haskell-language-server it runs |
| `curly-tools from-hs` | `curly-tools` | translate Haskell source to curly |
| `curly-tools to-hs` | `curly-tools` | translate one curly file to Haskell on standard output, for GHC or, with `--pretty`, for readers |
| `curly-tools corpus` | `curly-tools` | try `from-hs` on many Haskell files and count what converts |

Every program and every subcommand prints its usage with `--help` or `-h`, on
standard output and with exit code 0.

`curly` and `curly-lsp` depend only on libraries that ship with GHC.
`curly-tools` uses the `ghc` library and has to be built with GHC 9.6.

curly translates text to text and knows nothing about types; type errors come
from your normal build. Two programs can run that build for you and read its
output: `curly diag` on the command line, and `curly-lsp` when it is told to.
`curly-lsp` can also start a haskell-language-server for the generated
Haskell and pass on what it knows. Nothing else runs a compiler, and neither
of the two does unless it is switched on.

## `curly check`

```sh
curly check [OPTIONS] FILE...
```

Parses and lints the files and prints the diagnostics on standard error. A
clean file prints nothing. The exit code is 0 when there is no error, 1 when
there is one (warnings do not count), 2 for a usage error. Files must be
UTF-8.

| Option | |
|---|---|
| `--dump-tokens` | print the token stream, one token per line: index, span, kind, text, then for a whitespace-sensitive symbol its class (`prefix`, `tight`, `loose`) and the flags `ws-before`, `ws-after`, `first-on-line`. Automatic semicolons appear as `TkSemi auto`. |
| `--dump-cst` | print the syntax tree, one node or token per line, indented |
| `--gen-dir DIR` | also check that `DIR`, the output directory of `curly build`, holds output generated from the current content of each file (see below) |
| `-X EXT` | an extension that is on without being named in the files; see [Extensions from the cabal file](#extensions-from-the-cabal-file) |
| `--lint=...`, `--no-lint=...`, `--lint-warn=...`, `--lint-error=...` | see [Lint](#lint) |

`--dump-tokens` is the quickest way to see how a line was split into
statements or whether a `-` was read as prefix or infix.

`curly check` reports what `curly build` would report. A few errors are
found only when a file is translated (`emit/...`, `raw/...`), so a file
without a syntax or lint error is translated too and the result is thrown
away. `curly-lsp` does the same.

### Extensions from the cabal file

Some extensions change how curly splits a file into tokens: `TemplateHaskell`,
`TemplateHaskellQuotes`, `QuasiQuotes`, `MagicHash`, `UnboxedTuples`,
`UnboxedSums`, `OverloadedLabels`, `ImplicitParams`, `LinearTypes`, `CPP`,
`MultilineStrings`, `Arrows`, `StaticPointers`, `TransformListComp`. curly
reads them from the header of each file. One that the cabal file turns on
for the whole package (`default-extensions`) is not in the file, so it has
to be given on the command line:

```sh
curly build -X TemplateHaskell -X MagicHash
curly check -XQuasiQuotes src/Queries.curly
```

`-X EXT` and `-XEXT` are the same; `-X NoEXT` switches an extension off; the
option may be repeated. `curly check`, `curly build`, `curly-lsp` and the
`-pgmF` preprocessor (`-optF -XEXT`) take it. A pragma in the file comes
after the command line and wins. Any extension name is accepted, and the
ones that do not concern the lexer are ignored. `curly build` records the
list in its manifest.

## `curly build`

```sh
curly build [OPTIONS] [SOURCE-DIR...]
```

Translates every `.curly` file below the source directories (default `src`)
to a `.hs` file below the output directory (default `gen`):
`src/Data/Queue.curly` becomes `gen/Data/Queue.hs`. Paths are relative to the
current directory, which should be the package root. Directories whose name
starts with a dot are skipped. Two source files that map to the same output
are an error.

```text
$ curly build
src/Data/Shape.curly -> gen/Data/Shape.hs
curly: 1 file(s) translated, 1 written, 0 unchanged, 0 removed
```

- Every run translates all files, and writes only the ones whose content
  changed, so GHC does not recompile what did not change.
- A file with an error (a syntax error, or a lint finding at level error)
  prints its diagnostics and is not written; its previous output, if any, is
  kept. The other files are still generated, and the exit code is 1.
- `gen/.curly-manifest` lists the outputs with their sources. When a source
  file is deleted or renamed, the next build removes its output (and
  directories that become empty). Only files named in the manifest are ever
  removed; other files in the output directory are left alone.
- Each generated file ends with a comment line `-- curly-source-hash: ...`,
  a hash of the bytes of its source.

| Option | |
|---|---|
| `-o DIR`, `--out-dir DIR` | output directory (default `gen`) |
| `--check` | write nothing; translate, compare with the output directory, list every file that is missing, out of date, or left over from a deleted source, and exit with 1 if there is any. For CI. |
| `--watch` | after the build, keep running and translate files as they change |
| `--check-output` | run the invariant checker on every generated file (see [Emission invariants](#emission-invariants)); a violation fails the file |
| `--line-path=relative\|absolute` | how the `LINE` pragmas spell the path: relative to the current directory (default) or absolute |
| `--line-target=source\|self` | which file the `LINE` pragmas name: the `.curly` file (default) or the generated file itself |
| `--positions=full\|header` | `full` (default): exact lines and columns. `header`: only the `LINE` pragma at the top of the file. |
| `-q`, `--quiet` | do not list the files written |
| lint options | see [Lint](#lint) |

`--line-path`, `--line-target` and `--positions` change the content of the
generated files. Give each combination its own output directory (`-o`); the
default `gen` is the one to build and distribute.

- `--line-path=absolute` is for a GHC process whose working directory is not
  the package root. GHC opens the file named in a diagnostic relative to its
  own working directory to print the source excerpt.
- `--line-target=self` keeps curly's line and column numbers but names the
  generated file. It is meant for coverage builds: hpc records nothing for a
  module whose positions name a different file than the one compiled. The
  price is that GHC's messages say `gen/Foo.hs`.
- `--positions=header` is meant for documentation builds: Haddock's
  hyperlinked source loses its links in files with `COLUMN` pragmas. With it,
  columns in GHC's messages are approximate, and a generated signature is not
  on the line of its annotations. Multi-line raw blocks keep their `COLUMN`
  pragmas even in this mode, because Haskell layout depends on them.

### `--watch`

`curly build --watch` does a normal build and then keeps running. Whenever a
`.curly` file below the source directories appears, changes or disappears, it
translates that file, or removes its output, and updates the manifest. A file
with errors is reported and its old output kept; the process goes on.

```text
curly: watching src (polling); Ctrl-C to stop
src/Data/Shape.curly -> gen/Data/Shape.hs
curly: 1 changed, 1 written, 0 removed
```

By default changes are found by polling the modification times and sizes of
the sources a few times a second, so that `curly` needs nothing beyond GHC's
boot libraries. Built with the cabal flag `fsnotify`, it uses file system
notifications instead:

```sh
cabal build curly --constraint='curly +fsnotify'
```

`curly build --help` says which of the two a binary uses. `--watch` cannot be
combined with `--check`, and it does not notice a change of the command line
options or of curly itself: restart it.

## `curly fmt`

```sh
curly fmt FILE                    # the formatted text on standard output
curly fmt -w FILE|DIR...          # rewrite the files in place
curly fmt --check FILE|DIR...     # write nothing; list what is not formatted
curly fmt --stdin                 # from standard input to standard output
```

A directory stands for the `.curly` files below it; directories whose name
starts with a dot are skipped. `-w` (`--write`) prints the files it changed
and leaves a file that is formatted already untouched, modification time
included. `--check` prints the files that `-w` would change and exits with 1
if there is one, which is what a CI job wants. `--stdin --check` prints
`<stdin>` in that case. `-X EXT` names extensions that are on without being
named in the files, as for `curly check`, and `--width N` changes the width
the formatter aims at.

| Exit code | |
|---|---|
| 0 | nothing to report |
| 1 | a file has syntax errors, is not valid UTF-8 or cannot be read; with `--check`, a file is not formatted |
| 2 | usage error |

A file with syntax errors is not formatted. Its errors are printed as `curly
check` prints them, the file is left as it is, and the other files are still
done.

The formatter changes the white space between tokens, and two things besides:
an explicit `;` at the end of a line goes when the line break alone ends the
statement, and a comma in front of a closing bracket on the same line goes
too. It never reorders, adds or removes anything else, and it does not join
lines: where you break a line is yours to decide, and it only adds breaks to
lines that are too wide.

```curly
module Tidy (area, describe)

data Shape = Circle { radius: Double } | Square { side: Double }

fn area(s: Shape): Double = match (s) {
  Circle { radius } -> pi * radius * radius
  Square { side } -> side * side
}

fn describe(shapes: [Shape]): String =
  "areas: "
    ++ show(map(area, shapes))
    ++ ", the largest: "
    ++ show(maximum(map(area, shapes)))
    ++ ", in all: "
    ++ show(sum(map(area, shapes)))
```

The style:

- Two columns for every level of nesting, measured from the line that opens
  the bracket. A closing bracket that starts a line stands under the start
  of the line that opened it. A continuation line is two columns in from the
  start of its statement or declaration.
- One blank between tokens, with the exceptions that make curly read as it
  does: none inside `( )`, `[ ]` and `< >`, one inside `{ }`; none between a
  function, a constructor or a type and its `(` or `<`; none before `,` and
  `;`; `x: T` for the annotation of a parameter, a result, a binding and a
  field, ` : ` in a signature, a kind annotation and `(e : T)`.
- Operators keep the blanks that give them their meaning. `a - b`, `-x`,
  `r.field`, `f . g`, `f@Int`, `x @y`, `!x` and `$(splice)` are different
  tokens to curly depending on the blanks around them, so a blank next to
  one of these symbols is never added or taken away; only a run of several
  blanks becomes one. The same holds around `..` in a range.
- At most one empty line in a row, none after an opening bracket or before a
  closing one, none at the start of the file, one line break at its end. No
  blanks at the end of a line.
- Comments stay where they are: a comment behind code stays behind it, at
  the distance it had, and a comment on its own line is indented like the
  line after it. The text of a comment is never changed, and a line that is
  too wide because of a comment is not broken.
- A line wider than 100 columns is broken, at the outermost place that
  helps: behind the `=`, `->` or `=>` that starts a right-hand side; at the
  commas of a bracketed list, one item to a line, the closing bracket on a
  line of its own; in front of the operators of a chain, those that bind
  loosest first; in front of the arrows of a type; in front of the `|` of a
  data declaration; in front of `else`; in a comprehension in front of the
  `|` and behind every comma after it. A line is only broken where the break
  cannot end a statement: an operator or an arrow goes to the start of the
  new line and an opening bracket never does.
- The guards of an alternative that follow the first one on lines of their
  own stand under it.
- Trailing commas are not added. One that is followed by a line break is
  kept.
- Not touched at all: string and character literals, quasi-quotes, raw
  blocks `[hs| ... |]`, preprocessor directives, pragmas. A line on which a
  raw block starts that goes on over several lines keeps its indentation and
  everything in front of the block as well, because the layout of the
  Haskell inside depends on the column where it starts.
- Nothing is rewritten: a signature stays a signature and an inline
  annotation stays inline, `f()` stays `f()`, `{}` and `{ }` both stay, and
  parentheses are neither added nor removed.

Formatting is idempotent, and it cannot change the program: before the
formatter returns a text it parses it again and compares the tokens, their
prefix, tight or loose reading, the semicolons and the comments with those
of the input. If that comparison failed the file would be reported with
`[internal/format]` and left alone, which is a bug to report.

The formatter is the function `formatSource` of the module `Curly.Format` in
curly-core; `curly-lsp` and `curly-tools from-hs` use it too.

## Using curly in a cabal project

There are two layouts, and they are what the rest of this document means by
a curly project: the generated directory and the `-pgmF` preprocessor. A
module uses one or the other; a component can mix both, and can mix either
with ordinary `.hs` modules. [`curly migrate`](#changing-the-layout-curly-migrate)
moves a package from one to the other.

A third way keeps the `.curly` files and has cabal run curly while it builds:
see [Translation by the setup program](#translation-by-the-setup-program). It
asks more of cabal and of whoever builds the package, and is there for
projects that want neither a generated directory nor sources named `.hs`.

| | sources | who runs curly | a source distribution needs curly | HLS |
|---|---|---|---|---|
| generated directory | `src/Foo.curly` | you: `curly build` | no | behind `curly-lsp`, for the `.curly` files |
| `-pgmF` preprocessor | `src/Foo.hs` with an `OPTIONS_GHC` line | GHC | yes | works |
| setup program (`Custom`, `Hooks`) | `src/Foo.curly` | cabal, before it compiles | yes | does not see the curly modules |

### Generated directory

The sources are `.curly` files, `curly build` writes Haskell files to `gen/`,
and cabal builds an ordinary package from `gen/`.
[examples/gen-dir](../examples/gen-dir) is a minimal package set up this way.

```cabal
extra-source-files:
    src/Main.curly
    src/WordFreq/Count.curly

executable wordfreq
    hs-source-dirs:   gen
    main-is:          Main.hs
    other-modules:    WordFreq.Count
    build-depends:    base, containers
```

```sh
curly build
cabal run wordfreq
```

The package stays `build-type: Simple`, and nothing about it is special to
cabal, Haddock or `cabal sdist`. List the `.curly` files in
`extra-source-files`: the `LINE` pragmas point at them, so they should travel
with the generated files. A source distribution that contains both builds
without curly installed.

Limits:

- It is one more step, and **`gen/` goes stale silently.** If a `.curly` file
  is edited and `curly build` is not run again, cabal and GHC compile the old
  Haskell without complaint, and GHC's source excerpts show the new curly
  text next to errors from the old code. Run `curly build --watch` while
  developing, and `curly build --check` in CI. `curly check --gen-dir gen FILE`
  answers the narrower question whether the output for `FILE` was generated
  from its current content (it compares the recorded source hash and reports
  `gen/stale`, `gen/missing` or `gen/no-manifest`); unlike
  `curly build --check` it does not notice a hand-edited output, a different
  curly version or different options.
- In GHCi, `:reload` only rereads the files in `gen/`; keep
  `curly build --watch` running next to it.
- Coverage with hpc needs a build with `--line-target=self` (see above).
- HLS on its own sees the generated files, not the `.curly` files, and what
  it says about `gen/Foo.hs` is in the lines and columns of `src/Foo.curly`.
  Do not attach it to this layout directly: let `curly-lsp` run it, which
  gives hover, completion and go-to-definition in the `.curly` files (see
  [Types from haskell-language-server](#types-from-haskell-language-server)).

### `-pgmF` preprocessor

The file is named `Foo.hs`, contains curly source, and starts with

```text
{-# OPTIONS_GHC -F -pgmF curly #-}
```

GHC then runs `curly` on the file before compiling it. There is no generated
directory and nothing that can go stale. [examples/pgmf](../examples/pgmf) is
a minimal package set up this way.

GHC calls `curly ORIGINAL INPUT OUTPUT`. The `LINE` pragma of the output names
`ORIGINAL` exactly as GHC passed it, and so do curly's own diagnostics. The
`-F`, `-pgmF` and `-optF` flags are removed from the `OPTIONS_GHC` pragma in
the output. Options are passed with `-optF`: `--positions=header`,
`--check-output` and the lint options.

```text
{-# OPTIONS_GHC -F -pgmF curly -optF --no-lint=nullary-lambda #-}
```

Limits:

- `curly` must be on the `PATH` of whatever runs GHC: cabal, GHCi, HLS. Every
  environment that compiles the package needs it, which makes this layout
  unsuitable for a library that is published as source.
- No CPP. cpp would run before the preprocessor and damage curly source;
  curly refuses input that starts with a cpp line marker, and a file that
  switches `CPP` on (`pgmf/cpp`). Such a file needs `curly build`, whose
  output GHC then preprocesses.
- The `OPTIONS_GHC` pragma, and any `LANGUAGE` pragma, must come before the
  first curly comment. GHC reads the file header with Haskell's lexical
  rules, stops at `//`, and would not call the preprocessor at all.
- Enable it per file. `-F -pgmF curly` in `ghc-options` would send every
  `.hs` file of the component through curly.
- The extension says Haskell and the content is not: editors highlight the
  file as Haskell, and source-based Haskell tools (formatters, hlint) do not
  work on it.
- GHC shows the preprocessor's standard error in its own output and labels
  each diagnostic as an error. A curly lint *warning* therefore appears under
  an `error:` heading although compilation goes on.
- A source file named `build`, `check`, `diag`, `fmt` or `migrate` cannot be
  used: those first arguments select the subcommands.

In return, HLS works on these files, since to GHC they are Haskell modules
with a preprocessor. When curly rejects a file, HLS shows only an unlocated
"preprocessor failed" message; `curly-lsp` running next to it shows where the
error is.

### Changing the layout: `curly migrate`

```sh
curly migrate --to=pgmf [OPTIONS] [SOURCE-DIR...]
curly migrate --to=gen [OPTIONS] [SOURCE-DIR...]
```

Moves the curly modules below the source directories (default `src`) from
one layout to the other. Like `curly build` it is run in the package root.

`--to=pgmf` turns every `src/Foo.curly` into `src/Foo.hs`: the same bytes
behind the line `{-# OPTIONS_GHC -F -pgmF curly #-}`. Then it removes what
`curly build` generated for these files, the manifest, and the output
directory if nothing else is in it.

`--to=gen` turns every `.hs` file whose `OPTIONS_GHC` line makes curly the
preprocessor into a `.curly` file without that line, and runs `curly build`.
Other options of the line stay in an `OPTIONS_GHC` pragma. Haskell files
without such a line are not touched.

```text
$ curly migrate --to=pgmf
src/Main.curly -> src/Main.hs
src/WordFreq/Count.curly -> src/WordFreq/Count.hs
removed gen/Main.hs
removed gen/WordFreq/Count.hs
removed gen/.curly-manifest
removed gen/
curly: 2 file(s) are curly sources named .hs now. The cabal file needs these edits:
  hs-source-dirs:      put src in place of gen
  extra-source-files:  take out src/Main.curly, src/WordFreq/Count.curly
  build-tool-depends:  curly has to be on the PATH of whatever runs GHC. `build-tool-depends: curly:curly`
                       provides it for cabal's own builds; GHCi and HLS need an installed curly.
  ghc-options:         nothing to add: each file has its own OPTIONS_GHC line. `-F -pgmF curly` here
                       would send every .hs file of the component through curly.
```

The cabal file is yours: the command never edits it, and prints what has to
change in `hs-source-dirs`, `extra-source-files`, `build-tool-depends` and
`ghc-options`.

| Option | |
|---|---|
| `--to=pgmf`, `--to=gen` | the layout to convert to; one of them is required |
| `-o DIR`, `--out-dir DIR` | the output directory of `curly build` (default `gen`) |
| `-n`, `--dry-run` | change nothing; print what would be done |

- Everything is checked before anything is changed. If a file is in the way
  (a `Foo.hs` next to `Foo.curly`, a `gen/Foo.hs` that `curly build` did not
  write), the command says so, changes nothing and exits with 1.
- A generated file is removed only if the manifest lists it and its last
  line still carries the source hash the manifest has for it. A file that
  was edited by hand, and any file the manifest does not know, stays, and
  with it the output directory.
- Run a second time, either direction finds nothing to convert and does
  nothing. Converting to the preprocessor layout and back gives the tree the
  first conversion started from, generated files and manifest included.
- The options that `curly build` recorded in the manifest (`-X`,
  `--positions=header`) become `-optF` arguments of the new line, and
  `--to=gen` gives the `-optF` arguments of the files to `curly build` and
  prints the command to use from then on. `curly build` has one set of
  options for all files, so files that pass different arguments are not
  converted until they agree.
- A `.curly` file that uses CPP is not converted by `--to=pgmf`, because the
  preprocessor layout cannot have it. It stays a generated module, the
  manifest keeps its entry, and the command says that `gen` stays.
- `--to=gen` recognises an `OPTIONS_GHC` pragma that stands alone on one
  line at the top of the file, after blank lines and other one-line pragmas
  at most. A file that names curly as its preprocessor in another shape is
  reported and left alone.
- If a converted file does not translate, the files are converted all the
  same, the errors of `curly build` are printed and the exit code is 1; run
  `curly build` again when they are corrected.

### Translation by the setup program

cabal can run curly itself, on `.curly` files that stay where they are, if
the package brings a setup program that tells it how. There are two
interfaces for that, and a template for each:

- [examples/cabal-custom](../examples/cabal-custom): `build-type: Custom`
  with a `Setup.hs` that registers curly as the preprocessor for the suffix
  `.curly`. It works with every cabal-install that builds `Custom` packages;
  the file was built with the Cabal library 3.8, 3.10 and 3.14.
- [examples/cabal-hooks](../examples/cabal-hooks): `build-type: Hooks` with a
  `SetupHooks.hs` that gives cabal a pre-build rule for every curly module.
  It needs cabal-install 3.14 or later, the Cabal library 3.14 and the
  package `Cabal-hooks`, which cabal fetches from Hackage; it was built with
  cabal-install 3.14.2, GHC 9.12.4 and Cabal-hooks 3.14 and with nothing
  else.

Both translate into `dist-newstyle`, call `curly` from the `PATH`, and want
the same four things in the cabal file:

```cabal
build-type:         Custom
extra-source-files:
    src/**/*.curly

custom-setup
    setup-depends:    base >=4.17 && <5, Cabal >=3.8 && <3.15

executable shapes-custom
    hs-source-dirs:   app, src
    main-is:          Main.hs
    other-modules:    Shapes.Area, Shapes.Report
    autogen-modules:  Shapes.Area, Shapes.Report
```

- `extra-source-files` is what makes cabal notice that a `.curly` file
  changed, and what puts the sources into `cabal sdist`.
- Every curly module is listed twice, as a module and under
  `autogen-modules`. With `Hooks` a module that is missing there gets no
  rule; with `Custom` the build works without it and `cabal sdist` does not.
- The file `main-is` names has to exist, so the entry point is a small
  Haskell file.

What they have in common with each other and not with the two layouts above:

- The source distribution has `.curly` files and no Haskell for them, so
  building it needs curly (and, for `Hooks`, cabal-install 3.14 and
  `Cabal-hooks`). For a package that goes to Hackage use the generated
  directory.
- In GHCi the translation happens when the session starts. `:reload` after an
  edit compiles the old translation again.
- The translation goes through the `-pgmF` entry point, so a module cannot
  use CPP. Options for curly are written into the setup program
  (`curlyOptions`).
- HLS cannot open the translated modules.

Where they differ:

| | `Custom` | `Hooks` |
|---|---|---|
| a `.curly` file changed | that file is translated again | every curly module is translated again; GHC compiles those that came out different |
| another version of curly, other `curlyOptions` | no effect until the source changes or `dist-newstyle` is removed | in effect at the next build that cabal has a reason to run |
| stack | builds `Custom` packages (the template was not tried with it) | does not build `Hooks` packages |

The two READMEs have the details.

## Position mapping

GHC's errors and warnings for generated code point at the `.curly` file, line
and column:

```text
src/Data/Shape.curly:7:21: error: [GHC-83865]
    • Couldn't match expected type ‘Double’ with actual type ‘Int’
    • In the second argument of ‘(*)’, namely ‘length h’
      In the expression: w * length h
      In a case alternative: Rect w h -> w * length h
  |
7 |   Rect(w, h) -> w * length(h)
  |                     ^^^^^^^^
```

The message text is GHC's and uses Haskell notation; the position and the
excerpt are curly's. (`curly diag` and `curly-lsp` show the types of such a
message in curly notation.)

This works because the translator rewrites the source in place instead of
pretty-printing a syntax tree. Each token stays on its line; text that is
removed (`fn`, `let`, the parentheses and commas of a call, a parameter's
annotation) is replaced by white space; and where a replacement has a
different width, a `COLUMN` pragma puts the next token back on its column.
The start of a generated file looks like this:

```haskell
{-# LINE 1 "src/Data/Shape.curly" #-}
{-# LANGUAGE LexicalNegation #-}{-# COLUMN 1 #-}module Data.Shape (area, total) where {

data Shape = Circle Double  | Rect Double  Double;

   area :: Shape ->Double;{-# COLUMN 4 #-}area s                 = case  (s) of {
  Circle r  -> pi * r * r;
  Rect w  h  -> w * length h
};
```

- The first physical line is the `LINE` pragma. The automatic `LANGUAGE`
  pragma is on the second physical line, which is source line 1, followed by
  `COLUMN 1`, so it takes up no line of its own.
- All layout is explicit braces and semicolons, so the columns of the output
  are free to follow the source.
- A signature generated from inline annotations is placed on the line of the
  function head, and each of its type tokens is mapped back to the token in
  the annotation it came from. A misspelt type in an annotation is reported
  where you wrote it. When the head spans several lines, the signature is
  split over several physical lines with a `LINE` pragma of its own for each
  change of line; after such a head, physical line numbers of the generated
  file no longer equal source line numbers (the mapped ones still do).
- Raw blocks are copied to the same lines and columns.

Conventions, which are GHC's:

- Lines and columns start at 1.
- A column is a count of Unicode code points, not of bytes or UTF-16 units.
- A tab advances to the next column of the form 8k + 1. A tab in a source
  file gets one warning per file (`lex/tab`).
- curly's own diagnostics use the same conventions and the same
  `file:line:col:` shape.

What is guaranteed, and checked by the invariant checker and the test suite:
every identifier, every literal, every operator (backtick operators
included) and every reserved symbol of the source starts, in the generated
file, at its source line and column. The reserved symbols are `=`, `|`,
`<-`, `->`, `=>`, `@`, `..` and `:`. Three of the symbols come out under
another spelling, at the same place: `:` is written `::`, the list cons `::`
is written `:`, and the `=>` of a lambda is written `->`.

Two kinds of symbol have no counterpart in the output, so there is nothing
to compare:

- the `:` of an inline annotation in a function head (`fn f(x: A): R`). The
  head becomes a signature and a clause; the types move into the signature,
  which has a `::` and arrows of its own, and the colons are dropped;
- the `=>` of a lambda without parameters (`() => e`), which is just `e`.

Punctuation that the translation removes or supplies is not part of the
guarantee either: commas, the parentheses of calls and parameter lists, the
braces and semicolons of blocks, the angle brackets of type arguments, the
`...` of a spread, and keywords (`fn`, `let` and `match` have no Haskell
token at their position).

What is not guaranteed:

- The *end* of a span can be a column short, for example for an expression
  that ends with a call, whose `)` is not in the output.
- A token that directly follows a whitespace-sensitive symbol can be off by a
  column or so when the operand in front of the symbol had to be
  parenthesised. No pragma can be placed between the two without changing
  the meaning.
- A diagnostic about a generated signature as a whole has the right line and
  an approximate column range.
- With `--positions=header`, columns are not exact at all.

## Emission invariants

The translator's output has to satisfy the rules below. `Curly.Check`, a
checker that shares no code with the emitter, verifies most of them on a
generated file by lexing it again and comparing it with the source;
`curly build --check-output` runs it. A violation is a bug in curly and is
reported as `internal/invariant` with the rule identifiers.

- **E1** One file name, lines preserved. The first line is
  `{-# LINE 1 "path" #-}`. Every source token is on its source line. Further
  `LINE` pragmas appear only inside the head of a function or binding with
  inline annotations; each stands alone on its physical line and carries the
  same path as the header. The mapped start positions of the declarations of
  a body do not decrease. In a file that switches `CPP` on, the preprocessor
  would not leave a pragma on its line, so `#line n "path"` directives take
  the place of the `LINE` pragmas: the automatic `LANGUAGE` pragma has the
  first line to itself, `#line 1 "path"` follows, and a later `#line` may
  also stand directly in front of a directive of the source, which is on a
  line of its own in the first column. *Checked.*
- **E2** Columns preserved. Every identifier and literal of the source is at
  its source column, restored with `COLUMN n` (n ≥ 1) where needed, with the
  exception for tokens that touch a sensitive symbol described above. Nothing
  stands between a layout keyword (`where`, `of`, `do`, `let`; `mdo` and
  `rec` in a file with `RecursiveDo` on, `rec` and `proc ... do` with
  `Arrows`) and its `{`.
  *Checked.*
- **E3** No comments and no glued symbols. The output contains no comment
  other than the documentation comments of the source and what a raw block
  contains, and rewriting never makes two symbols run together into another
  operator or into `--`, `{-` or `-}` (`{-1}` is written `{ -1}`). *Checked.*
- **E4** Occurrence classes preserved. Every whitespace-sensitive symbol
  (`-`, `!`, `~`, `@`, `$`, `$$`, `.`, `%`, `?`, `#`) is prefix, tight or
  loose in the output as it is in the source. Where removing a call's `)`
  would change that, the operand is parenthesised: `f(x)-y` becomes
  `(f x)-y`, `f(x).y` becomes `(f x).y`. The one intended change is the `@`
  of a type application, tight in the source and prefix in the output.
  *Checked;* whether an `@` is a type application is taken from the source
  tree.
- **E5** Negation is parenthesised where GHC needs it: `-f(x)` becomes
  `-(f x)`, `(* -x)` becomes `(* (-x))`, and a negative literal in a pattern
  becomes `(-1)`. *Not checked lexically; covered by compile tests.*
- **E6** A raw declaration block gets the semicolons that GHC's layout
  algorithm would have inserted at its outermost level. *Not checked
  lexically; covered by compile tests.*
- **E7** Placeholder parameters are named `__arg1`, `__arg2`, ..., numbered
  once per file, so no two bind the same name. *Checked.*
- **E8** The emitter's own additions cause no warning under `-Wall`. *Covered
  by compiling the test programs with `-Wall -Werror`.*
- **E9** A record update `{ ...e, fields }` is written `e { fields }` when
  `e` is a variable or a chain of field accesses on one, and `(e) { fields }`
  otherwise; it never turns into a record construction. *Checked.*
- **E10** Statements, declarations and alternatives are separated by `;`
  inside explicit braces, and no `;` stands directly before the `|` of a
  guard. *Checked.*
- **E11** A first lambda parameter named `cases` is parenthesised
  (`\ (cases) -> ...`), so that it is not read as `\cases`. *Checked.*

With `--positions=header` the column checks and the checks that locate
output tokens by position are skipped, and E4 is compared for the file as a
whole.

## Lint

The lint looks for code that parses but probably means something else. It is
syntactic and takes no part in the translation. `curly check`, `curly build`,
the `-pgmF` entry point and `curly-lsp` all run it. A finding at level
*warning* is printed and changes nothing. A finding at level *error* is
treated like a syntax error: `curly check` exits with 1, `curly build` does
not write the file, the preprocessor fails. A finding at level *info* is a
remark from a rule that guesses and can be wrong: it is printed with `info:`
where a warning has `warning:`, an editor shows it as information, and it
changes nothing either.

| Code | Rule | Default | Finds |
|---|---|---|---|
| L1 | `cons-as-annotation` | error | a pattern signature `(x : xs)` whose type is a lone type variable that is not bound explicitly: cons is `::` |
| L2 | `let-call-unit` | warning | `let x = action()` as a statement of a block: this names the action, `let x <- action()` runs it |
| L3 | `unit-call-pure` | error | `pure()`, `return()`: that is the function itself; unit is `pure(())` |
| L4 | `shadowing-let` | error | `let x = ... x ...` where an `x` was bound earlier in the same function: the new `x` refers to itself |
| L5 | `return-not-last` | warning | `return(...)` or `pure(...)` as a statement that is not the last of its block: it does not exit |
| L6 | `empty-parens` | warning | empty parentheses that do nothing: `e()()`, `Nothing()`, `3()` |
| L7 | `nullary-lambda` | warning | `() => e`, which is `e` |
| L8 | `hole-in-operator-arg` | warning | `_` as an operand inside an argument, as in `map(_ + 1, xs)`: a typed hole, not a placeholder |
| L9 | `tuple-trailing-comma` | warning | a comma before the `)` of a tuple that spans several lines, as in `(a,⏎ b,⏎)`: that is a tuple section, a function, and not a tuple with a trailing comma |
| L10 | `js-operator` | warning | the operators `!=`, `!==`, `===`, and a prefix `!` where an expression is expected |
| L11 | `tuple-param-lambda` | info | `(a, b) => e` as an argument of a call that has a list of tuples of that size among its other arguments, written out or made by `zip`, `zip3`, `toList`, `assocs`, `toAscList`, `toDescList` or `indexed` (qualified or not): the lambda takes two arguments; one that takes a pair apart is `((a, b)) => e` |
| L12 | `pure-block-statement` | info | an expression statement that is not the last statement of the body block of a function with inline annotations, when the block has no `let p <- e` and the result type is not a type application (`IO<()>`, `m<a>`) or a type variable: a block in a pure function is a `let ... in` |
| L13 | `negation-precedence` | warning | a negation directly followed by `^`, `^^`, `**` or a backtick operator: `-x ^ 2` is `(-x) ^ 2` |
| L14 | `pun-in-trailing-block` | warning | `p { age }`: a trailing block that passes `age` to `p`, not a record update |
| L15 | `trailing-lambda-scope` | warning | a trailing block that starts with a lambda and has more statements: the lambda ends at the first |
| L16 | `constraint-in-return-type` | warning | `=>` at the top of an inline result type: constraints go in the `where` clause |
| L17 | `glued-operator` | warning | an operator that starts with `=>`, `->`, `<-` or `=`, as in `x=>-x`, and is neither defined in the file nor a well-known one: a space is probably missing |
| L18 | `export-doc-heading` | warning | a `///` comment in the export list that starts with `*` or `$`: Haddock's section headings and named chunks have no curly notation, and the comment is written as an ordinary documentation comment |
| L19 | `export-qualified-module` | warning | `module F` in the export list where every import that goes by the name `F` is qualified, as `import M as F` is: the entry exports nothing |
| N1 | `newline-open-paren` | warning | a statement that starts with `(` on a new line after an expression: not a call of the previous line |
| N2 | `newline-prefix-operator` | warning | a statement that starts with a prefix `-`, `!` or `~` on a new line: not a binary operator |
| N6 | `newline-pragma` | warning | a line break directly after `UNPACK`, `NOUNPACK`, `SCC`, `OVERLAPPING`, `OVERLAPPABLE`, `OVERLAPS`, `INCOHERENT`, `SOURCE` and similar pragmas, which ends the statement |
| N8 | `newline-backtick` | warning | an escaped name at the start of a line that looks like the start of a statement: it is read as an infix operator |

L11 and L12 are heuristics. L11 does not know what the function does with
its arguments (`foldl((acc, p) => ..., z, [(1, 2)])` is reported although it
is right), and L12 takes a result type that is a bare name for the type of a
value, which is wrong for a synonym of a monadic type (`type App = ...`).
That is why they are remarks; `// curly-ignore:` silences one.

The N rules belong to the automatic semicolon rules of
[language.md](language.md#automatic-semicolons). N1 and N2 stay silent when
the previous statement is a declaration and the line is not indented deeper
than it, which is how the value of a pure block is normally written.

A rule can be named by its name (`shadowing-let`), its code (`L4`, in any
case) or its full identifier (`lint/shadowing-let`).

Command line switches, the same for `curly check`, `curly build` and
`curly-lsp`, and passed with `-optF` to the preprocessor:

| Switch | |
|---|---|
| `--lint=off` | run no rule that has no level of its own |
| `--lint=warn` | report all such rules as warnings, also those that are remarks or errors by default |
| `--lint=default` | report them at their default level |
| `--lint=error` | report all such rules as errors |
| `--no-lint=RULE[,RULE...]` | turn the named rules off |
| `--lint-info=RULE[,RULE...]` | report the named rules as remarks |
| `--lint-warn=RULE[,RULE...]` | report the named rules as warnings |
| `--lint-error=RULE[,RULE...]` | report the named rules as errors |

The per-rule switches take precedence over `--lint=`. An unknown rule name is
a usage error (exit code 2).

In a source file, a line comment turns rules off for one line:

```curly
fn square(x) {
  let neg = -x ^ 2 // curly-ignore: negation-precedence
  // curly-ignore: L13, L2
  let pos = -x ^ 2
  neg * pos
}
```

At the end of a line the comment covers that line; on a line of its own it
covers the next line that has a token. Several rules are separated by commas
or spaces. Only line comments are recognised, and there is no form that
covers a whole file.

## Diagnostics

curly's diagnostics have the shape of GHC's, so that editors and build tools
that parse `file:line:col:` output need no configuration:

```text
bad.curly:7:11: error: [syntax/juxtaposition]
    juxtaposition is not function application: a call is written `f(x)`, with several arguments `f(a, b)`
  |
7 | let v = f x
  |           ^
```

The word after the position is `error`, `warning` or `info` (a remark of
the lint); the identifier in
brackets names the rule. The message texts are in English. The
rule identifiers are stable, and are what tests, `curly-ignore` comments and
editor integrations should rely on. They fall into families:

| Family | Reported by | Examples |
|---|---|---|
| `lex/...` | the lexer | `lex/dash-comment`, `lex/slash-operator`, `lex/unclosed-bracket`, `lex/unterminated-string`, `lex/unicode-syntax`, `lex/tab` (warning) |
| `syntax/...` | the parser | `syntax/juxtaposition`, `syntax/if-without-else`, `syntax/angle-in-expression`, `syntax/brace-on-new-line`, `syntax/partial-annotation`, `syntax/infix-definition`, `syntax/haskell-syntax` |
| `cpp/...` | the lexer, for preprocessor directives | `cpp/directive-position` |
| `lint/...` | the lint; the rule name of the table above | `lint/shadowing-let` |
| `emit/...` | the emitter | `emit/escaped-keyword`, `emit/line-path` (a path with `"` or a line break cannot be written in a `LINE` pragma) |
| `raw/...` | the emitter, for raw declaration blocks | `raw/dedent`, `raw/code-after-block` |
| `gen/...` | `curly check --gen-dir` | `gen/stale`, `gen/missing`, `gen/no-manifest` |
| `pgmf/...`, `io/...` | the command line tool | `pgmf/cpp`, `io/invalid-utf8` |
| `internal/...` | a bug in curly | `internal/invariant`, `internal/token-coverage` |

The parser reports at most one syntax error per statement (declaration, block
statement or alternative) and continues with the next one. An unclosed
bracket can swallow the statements up to the end of the enclosing braces.
The lint also runs on files with syntax errors.

## Hints for GHC's diagnostics: `curly diag`

GHC reports a type error at the right place in the `.curly` file, but in
Haskell's terms, and some mistakes that are natural in curly come out as
messages that do not point at the cause. For a number of them curly has a
hint. `curly diag` runs a build command and prints its output with two
changes to GHC's diagnostics about curly sources: the types in a message are
written in curly notation (see [below](#types-in-curly-notation)), and a line
that starts with `curly:` is added after the message of a diagnostic that has
a hint:

    curly diag -- cabal build

```text
src/Main.curly:5:12: error: [GHC-83865]
    • Couldn't match type: IO<String>
                     with: [Char]
      Expected: String
        Actual: IO<String>
    • In the first argument of ‘putStrLn’, namely ‘line’
    curly: `line` is bound with `let line = getLine()`, which names the action without running it. To run it and bind its result write `let line <- getLine()`.
  |
5 |   putStrLn(line)
  |            ^^^^
```

- Everything after `--` is the command. Its standard output and standard error
  are printed together on standard output, as they arrive; the exit code is the
  one of the command.
- Without a command the output of a build is read from standard input:
  `cabal build 2>&1 | curly diag`.
- A hint needs the source: the path of a diagnostic is looked up from the
  current directory, which should be the directory the build runs in, and in
  the packages below it (cabal prints paths relative to the package it is
  building). A diagnostic whose file is not found is printed as it is.
- `-X EXT` names an extension that is on without being named in the files, as
  for `curly check`.
- `--raw-messages` prints GHC's messages as GHC wrote them; the hints are
  still added.
- Every other line of the output is passed through as it is. So are the
  diagnostics that GHC writes as JSON (`-fdiagnostics-as-json`), without a
  hint, and the messages about files that are not curly sources.

The hints, by their identifiers:

| Hint | When |
|---|---|
| `hint/let-bind` | a mismatch between `m a` and `a` at a variable bound with `let x = action()`: the action was named, not run (`let x <- action()`) |
| `hint/empty-call` | a function where a value is expected, at a call with empty parentheses such as `f()` |
| `hint/field-access` | no `HasField` instance at `e.x`: a method call in the manner of `xs.map(f)`, or a field the type does not have |
| `hint/operator-name` | an operator that is not in scope and has another name in Haskell: `!=`, `===`, `&&&`, ... |
| `hint/string-plus` | `+` on strings or lists |
| `hint/constraint-arrow` | a type where a constraint is expected, on the left of `=>` |
| `hint/kind-annotation` | a kind error at `a: K` in a list of type parameters |
| `hint/binder-list` | a type variable that the type parameter list of a `fn` does not name |
| `hint/trailing-block` | a value applied to a block: `p { ... }` meant as a record update |
| `hint/hole-in-argument` | a typed hole that comes from a `_` inside an argument |
| `hint/extension` | a message that asks for a language extension: where to switch it on |
| `hint/placeholder` | a message that shows the parameter generated for a `_` placeholder: the lambda the call stands for |
| `hint/generated-signature` | a message that quotes a signature assembled from the inline annotations of a `fn` or `let`, when no other hint applies |

The hints are decided from GHC's error code, the wording of the message and
the syntax tree at the position. They are checked against the output of GHC
9.4.8, 9.6.6 and 9.12.4; a compiler that words a message differently gets no
hint for it, and nothing else changes.

### Types in curly notation

GHC quotes types the way Haskell writes them. `curly diag` and `curly-lsp`
show them the way the source writes them:

```text
src/Types.curly:7:77: error: [GHC-83865]
    • Couldn't match expected type: [b]
                  with actual type: Maybe<a -> b>
    • In the expression: f
      In the expression: if (M.null m) then f else []
    • Relevant bindings include
        m : Map<String, [a]> (bound at src/Types.curly:7:34)
        f : Maybe<a -> b> (bound at src/Types.curly:7:16)
```

GHC wrote `Maybe (a -> b)`, `m :: Map String [a]` and `f :: Maybe (a -> b)`
there. The notation is that of [language.md](language.md#types): `T<a, b>`
for an application, `:` for `::` in a kind annotation and in `name : type`,
`'::` for the promoted cons; the kind `*` is written `Type`. Lists, tuples,
arrows, `forall` and contexts look the same in both.

Only types are rewritten, and a fragment is taken for a type because of
where it stands, never because of what it looks like (`f x y` could be
either):

- in quotation marks after the words `type` or `kind` (`expected type ‘T’`,
  `actual type ‘T’`, `of type ‘T’`, `has kind ‘K’`), after `No instance for`,
  `Could not deduce`, `instance for`, `instances for`, `constraint` and
  `standing for`, and after a quoted type and the word `with` (`Couldn't
  match type ‘A’ with ‘B’`);
- in parentheses after `No instance for` and `Could not deduce`, as GHC 9.4
  writes a constraint, and in `add (C a) to the context of`;
- the rest of a line that starts with `Expected:`, `Actual:`, `with:`,
  `Couldn't match type:`, `Couldn't match expected type:`, `with actual
  type:` (and the same with `kind`), `from the context:` or `or from:`;
- the type of a line `name :: type`, in the lists that follow `Relevant
  bindings include`, `Valid hole fits include` and `the type signature for:`,
  and after `Found hole:`, `Variable not in scope:`, `Data constructor not in
  scope:`, `Top-level binding with no type signature:` and `In the type
  signature:`.

Everything else stays as GHC printed it:

- **Expressions are not rewritten.** `In the expression: map (f x) xs` and
  `namely ‘length h’` are Haskell. Writing them as curly would need the
  fixities of the operators in them, which a message does not carry.
- A type that GHC broke over several lines is left alone.
- A fragment is rewritten only if curly's own parser and translator turn the
  rewritten text back into the fragment, token for token. Whatever fails
  that test stays in Haskell notation: an unboxed tuple, a type with
  `forall {k}`, anything this reader of types does not understand. A message
  can therefore show one type in curly notation and another, next to it, in
  Haskell's.
- Messages about Haskell modules of the package, curly's own diagnostics, and
  diagnostics written as JSON or with colour escapes are not looked into.

`curly diag --raw-messages`, `curly-lsp --raw-messages` and the editor setting
`curly.build.rawMessages` switch the rewriting off. A plain `cabal build`
never has it: there the message is GHC's.

## `curly-lsp` and editors

`curly-lsp` is a language server (LSP over standard input and output). It
publishes curly's own diagnostics as you type: syntax errors, lint findings,
and the errors of the emitter. It does this for `.curly` files, for buffers
whose language id is `curly`, and for `.hs` files whose header selects curly
as the preprocessor (`{-# OPTIONS_GHC -F -pgmF curly #-}`); it is silent on
every other document.

For these documents it also answers four requests that need nothing but the
syntax tree; the first three work on files with syntax errors:

- `textDocument/documentSymbol`: the outline. Functions (a signature and the
  clauses that follow it are one symbol, local definitions are its children),
  `let` bindings, data types with their constructors and fields, type
  synonyms and families, classes and instances with their methods, pattern
  synonyms, foreign imports.
- `textDocument/foldingRange`: brackets that span lines, declarations that
  span lines, block comments, runs of line comments, and the imports.
- `textDocument/selectionRange`: from the token at the cursor outwards
  through the syntax tree.
- `textDocument/formatting`: the document as `curly fmt` writes it, as one
  edit from the first to the last line that changes. The answer is an empty
  list for a document that is formatted already and `null` for one with
  syntax errors, which is left alone. The formatting options of the request
  (tab size and the like) are ignored: the style is fixed. There is no range
  formatting.

It knows nothing about types itself. For a project with the
generated-directory layout it can run haskell-language-server and pass on
its type errors, hover, completion, definitions and references: see
[Types from haskell-language-server](#types-from-haskell-language-server).
With the `-pgmF` layout HLS can run next to it.

- It accepts the lint switches of `curly check` on its command line. For a
  `.hs` document it also applies the lint switches given with `-optF` in the
  file header.
- Diagnostics carry the rule identifier as their `code` and `curly` as their
  `source`.
- Text synchronisation is full-document. Positions are sent in UTF-16 code
  units, or in code points if the client offers the `utf-32` position
  encoding.

### GHC's diagnostics from the build

The server can run the build of the project and show what GHC reports on the
curly sources, with the hints of `curly diag`. This is off by default: the
server runs nothing unless the editor's settings or its own command line
switch it on.

| Setting | Default | |
|---|---|---|
| `curly.build.enable` | `false` | run the build command |
| `curly.build.command` | `curly build && cabal build` | a shell command line |
| `curly.build.directory` | | where to run it, relative to the workspace folder; default: the workspace folder |
| `curly.build.rawMessages` | `false` | show GHC's messages as GHC wrote them |

The settings are read from the `initializationOptions` of the `initialize`
request and from `workspace/didChangeConfiguration`, as the object
`{"curly": {"build": {"enable": true, "command": "..."}}}` or without the
outer `curly`. On the command line, `--build` switches the build on,
`--build-command=CMD` sets the command as well, and `--raw-messages` is the
last setting of the table; the client's settings win where they say
something.

- The command runs when a document is saved, when the first curly source of a
  session is opened, and when the setting is switched on. It runs in the
  first workspace folder of the client (or its `rootUri`); without one,
  nothing is run.
- Saves that follow each other closely start one build. A save while a build
  is running interrupts that build and starts another; so does the end of the
  session, and switching the setting off.
- The command gets nothing on standard input; its standard output and
  standard error are read together. Any output with diagnostics in GHC's
  format will do: `cabal build`, a `make` target, plain `ghc`. The
  `package> ` that `stack build` puts in front of every line is removed, but
  that has only been tried on made-up output.
  The JSON lines of `-fdiagnostics-as-json` are understood too.
- The diagnostics go to the `.curly` file GHC names, whether it is open or
  not, with `ghc` as their `source`, the error code (`GHC-83865`) or else the
  warning flag as their `code`, and a link to the Haskell error index. The
  types in the message are in curly notation, as in `curly diag` (see
  [Types in curly notation](#types-in-curly-notation)), unless
  `curly.build.rawMessages` is set. A hint is appended to the message after
  an empty line. Diagnostics for files that are not curly sources are left
  to other tools.
- GHC's columns count code points and advance to the next multiple of eight
  at a tab; they are converted to the units of the client. Where GHC gives
  only the start of a span, the end is taken from the caret line of the
  excerpt, or else is the end of the curly token at the start. With
  `-ferror-spans` among the GHC options the spans are exact, also over
  several lines.
- A path is taken relative to the package the build tool said it was
  building, then to the build directory, then to the other packages below
  it. With a parallel build of several packages the output is interleaved and
  the first of these guesses can be wrong for files of the same relative path.
- curly's own diagnostics are refreshed on every change. GHC's stay until the
  next build: while you edit, those on lines that did not change move with
  their lines, and those on lines that changed are taken back.
- If the command fails and its output has no diagnostic with a position (a
  dependency that cannot be resolved, a command that does not exist), the end
  of the output is shown as a message. The start and the end of every build
  are written to the log of the client.

### Types from haskell-language-server

In a project with the [generated-directory layout](#generated-directory) the
server can start a haskell-language-server (HLS) and stand between it and
the editor. The editor has `.curly` documents only. For each of them the
server keeps the generated Haskell as a document of HLS, translates the text
again whenever it changes, and passes requests and answers through with the
file names and columns converted. This is off by default: no program is
started unless the editor's settings or the command line switch it on.

| Setting | Default | |
|---|---|---|
| `curly.hls.enable` | `false` | start haskell-language-server |
| `curly.hls.path` | `haskell-language-server-wrapper` | the program: a name on the `PATH` or a path |
| `curly.hls.arguments` | `[]` | arguments after `--lsp`, for example `["+RTS", "-M4g", "-RTS"]` |
| `curly.hls.outDir` | `gen` | the output directory of `curly build` (its `-o`), relative to the package |
| `curly.hls.sourceDirs` | `["src"]` | the source directories of `curly build`, relative to the package |

They are read like the build settings: from `initializationOptions` and
`workspace/didChangeConfiguration`, as `{"curly": {"hls": {"enable": true}}}`
or without the outer `curly`. On the command line `--hls` switches the proxy
on, `--hls=PROGRAM` names the program as well, and `--hls-arg=ARG`,
`--hls-out-dir=DIR` and `--hls-source-dir=DIR` are the other three (the
first and the last may be repeated). The server announces hover, completion,
definitions and references in its answer to `initialize`, so switch the
proxy on there or on the command line; when it is switched on later the
process is started, but an editor that goes by the announcement will not
ask.

What it takes:

- The cabal file compiles the generated directory, as in
  [examples/gen-dir](../examples/gen-dir), and **the generated files
  exist**: run `curly build` once, and again when a module is added. HLS asks
  cabal how to compile `gen/Foo.hs` and gives up on a file that is not
  there. The server writes nothing to the generated directory, ever; what is
  in the files does not matter to it, because HLS gets the translation of
  the text in the editor. A source without a generated file gets one
  message that says so.
- The modules are found the way `curly build` finds them. In every package
  below the workspace folder (every directory with a `.cabal` file, and the
  folder itself) the manifest `gen/.curly-manifest` names the generated
  files with their sources, and a `.curly` file below a source directory
  that is not in the manifest goes with the `.hs` file of the same relative
  path. A project that builds with `-o` or with other source directories
  says so in the settings.
- HLS is one that supports the compiler of the project, and `ghc` and
  `cabal` are found on the `PATH` the server was started with, as HLS needs
  them anyway.

What you get, in the `.curly` files:

- **Diagnostics** of GHC while you type, together with curly's own, in one
  list. Their types are in curly notation and they carry the hints of
  `curly diag`, unless `curly.build.rawMessages` is set; their `source` is
  the one HLS gives them (`typecheck`, `compiler`, `cradle`). A module that
  is not open in the editor gets its diagnostics too. If the build is
  switched on as well, GHC's diagnostics from the build are left out for the
  files HLS has reported on, so nothing is shown twice.
- **Hover**: the type, in curly notation where it is a line `name :: type`,
  and the documentation; the places it names are the `.curly` files.
- **Go to definition** and **find references**, within a module and across
  the curly modules of the project. HLS brings its index of references up
  to date when a file is saved.
- **Completion**, with the type and the documentation of an item when the
  editor asks for them. An item inserts its name and nothing else.

The outline (`textDocument/documentSymbol`) stays curly's own. It needs no
compiler, works in a file with syntax errors and before HLS has loaded the
project, knows a `fn` with its local definitions as one symbol, and its
ranges are those of the curly text; the outline of HLS is made from the
Haskell, has none of that, and adds nothing.

How it works, as far as it explains the limits:

- The Haskell given to HLS is what `curly build --line-target=self
  --line-path=absolute` writes: its `LINE` pragmas name the generated file
  itself. Every position HLS reports is then a line and column of the curly
  text, and every file it names is a generated file, which the server maps
  back. Only the column is converted (HLS sends GHC's columns, which count
  code points and tabs as GHC does).
- A completion is the exception. HLS reads the word in front of the cursor
  out of the generated text, so the server works out where that text has the
  position of the cursor.
- All curly modules of the project are opened in HLS, not just those open in
  the editor, with the text of the files; those of the editor follow every
  change. The project is looked at again when a document is opened, saved or
  closed and when a build of the server ends.
- A text with syntax errors is not translated. HLS keeps the last
  translation, its diagnostics stay on the lines that did not change, and
  curly's own diagnostics say what is wrong.

What is not there:

- **No rename, no code actions, no formatting through HLS**, and no other
  request that returns an edit: an edit of HLS is an edit of the generated
  file, in line numbers that are not even the lines of that file. Such
  requests are answered with "method not found", HLS is told that its
  client applies no edits, and the import that HLS would add with a
  completion item is dropped. Formatting is `curly fmt`, as before.
- hlint and stan are switched off in HLS (they would judge the style of
  generated code). Settings for HLS itself can be given as the member
  `haskell` of the settings object, next to `curly`; they are passed on.
- Completion needs a text that translates. While a bracket is open or a
  statement is incomplete, the answer is an empty list marked incomplete,
  and the editor asks again at the next keystroke. Completions know the
  names in scope of the module, not the local variables around the cursor.
- A position between two tokens, on punctuation that the translation
  removes, is only roughly the same place for HLS. Hover and definitions on
  names, operators and literals are exact wherever the
  [position mapping](#position-mapping) is.
- Go to definition for a name from another package does what HLS does
  without the proxy: usually nothing. Locations in ordinary Haskell modules
  of the project are passed on as they are.
- HLS is not told about files that change on disk. After a change of the
  cabal file (a new dependency, a new module) restart the language server.
- Tried with HLS 2.14.0.0, GHC 9.12.4 and cabal-install 3.14.2 on a project
  with one package. Projects with several packages, an explicit `hie.yaml`
  and stack have not been tried.

The process:

- It is started when the first `.curly` document with a generated file is
  opened, in the workspace folder, as `PROGRAM --lsp ARGUMENTS`, and is
  ended with the session: it is asked to shut down, then its process group
  is interrupted, then it is terminated.
- If it ends by itself it is started again, after one second the first time
  and four times as long each further time; after the fourth failure in a
  row it is not started any more. The editor gets one message when it fails
  for the first time and one when the server gives up, and the log has the
  rest. A program that cannot be started at all is reported once and not
  tried again. In every one of these cases the server goes on as it does
  without the proxy.
- Progress reports of HLS ("Setting up", "Processing", "Indexing") are
  shown by an editor that supports them. Its questions to its client are
  answered by the server: the configuration from the `haskell` settings, and
  a refusal for every edit.
- HLS is a compiler that stays in memory. On the example project it takes
  about 0.7 GB; a real project takes what HLS takes for it.

On [examples/gen-dir](../examples/gen-dir), two modules, on a small ARM
board with a cold cache: the first hover was answered 4 seconds after the
file was opened; after that a hover, a definition and the references took
between 5 and 20 milliseconds, a completion 20 to 250 (the first one close
to a second), and a type error was there 15 to 100 milliseconds after the
change that caused it.

[editors/README.md](../editors/README.md) has the setup for Neovim, a VS Code
extension with a syntax highlighting grammar, and notes for other editors.

## `curly-tools from-hs`

```sh
curly-tools from-hs [OPTIONS] FILE.hs...
```

Translates Haskell modules to curly, writing `FILE.curly` next to each
`FILE.hs`. It parses with GHC's own parser, so it accepts what GHC 9.6
accepts.

| Option | |
|---|---|
| `--stdout` | write the curly text to standard output (one input file) |
| `-o FILE` | write to `FILE` (one input file) |
| `-X EXT` | an extension in force in addition to the file's own pragmas; repeatable |
| `--language LANG` | `Haskell98`, `Haskell2010` or `GHC2021` (default: from the cabal file, else `GHC2021`) |
| `--no-cabal` | do not read `default-language` and `default-extensions` from the nearest `.cabal` file |
| `--fixities FILE` | a file of fixity declarations, one per line (`infixl 6 +.`), that take precedence over the built-in table |
| `--verify` | translate the result back to Haskell and compare the two syntax trees (for a module with CPP: after the preprocessor has run on both) |

Besides the token-level rewriting (calls, lambdas, `match`, blocks for
`let ... in` and pure `do`, spread updates, the swapped colons, backtick
escapes), it does the following:

- A signature directly in front of a single-clause definition is merged into
  inline annotations when that is possible, and kept as a standalone
  signature otherwise.
- Comments are kept: `-- |` becomes `///`, `-- ^` becomes `//^`, `{-| -}`
  becomes `/** */`, other comments become `//` and `/* */`. A comment inside
  an expression moves to the end of its declaration or statement.
- Negation is rewritten for `LexicalNegation`. In Haskell 2010 a prefix minus
  has the precedence of binary minus (`- a * b` is `-(a * b)`), while curly's
  binds tightest. `from-hs` works out the scope of each negation from the
  fixities of the operators after it and adds parentheses (see
  [Fixities](#fixities) below).

A top-level declaration that `from-hs` cannot translate is kept, as Haskell,
in a raw block `[hs| ... |]`, and a line on standard error says how many,
on which lines, and why. An unsupported construct inside an expression takes
its whole top-level declaration with it. Everything curly has a notation for
is translated:

- declarations: functions and values, `data` and `newtype` in both styles,
  type synonyms, classes and instances with associated types and defaults,
  families and their instances (closed families too, also without
  equations; an operator family written in prefix form), standalone
  deriving, pattern synonyms (the infix head comes out in prefix form,
  `pattern (:>)(x, y)`), `foreign` and `default` declarations, role
  annotations, kind signatures, fixity declarations;
- pragmas: `INLINE` and its relatives, `SPECIALIZE`, `WARNING`,
  `DEPRECATED`, `MINIMAL`, `COMPLETE` (with a result type too), `ANN`,
  `RULES` (phases, type and term binders), `SCC` in expressions, overlap
  pragmas, `UNPACK`;
- expressions and patterns: `mdo` and `rec` blocks, qualified `do`, parallel
  list comprehensions, typed holes, type arguments of constructor patterns,
  view patterns, tuple sections (unboxed ones too);
- types: visible kind applications (`T @k a` becomes `T@k<a>`), promoted
  constructors and operators, linear arrows, implicit parameters;
- the constructs of the extensions that change the lexing: `MagicHash` names
  and literals, unboxed tuples and sums, overloaded labels, quasi-quotes
  (copied as they stand), and Template Haskell splices, quotations and name
  quotes. A declaration splice written without `$` gets one.

What stays raw is what curly has no notation for:

| Construct | Example |
|---|---|
| an operator constructor declared in prefix form, an operator as a field name | `data T = (:+) Int Int` |
| `type data`, datatype contexts | `data Eq a => T a = ...` |
| the kind `*` | `type T = Type -> *` |
| inferred type variables in a `forall`, an explicit `forall` in a data instance | `forall {k} (a :: k). ...` |
| a family whose result is named without an injectivity annotation | `type family F a = r` |
| n+k patterns | `f (n + 1) = ...` |
| arrow notation, `static`, `TransformListComp` qualifiers | `proc x -> ...` |
| a `let` that binds several implicit parameters at once | `let { ?x = 1; ?y = 2 } in ...` |
| a name quote of built-in syntax | `'[]` |
| a rule that is never active | `{-# RULES "r" [~] ... #-}` |
| `CTYPE` pragmas | `data {-# CTYPE "unsigned" #-} T = ...` |
| a qualified `mdo`, `OverloadedRecordUpdate` | `M.mdo { ... }` |

When a lexical extension comes from the cabal file and not from the module,
the converted file needs it too: pass it to curly with `-X`.

Documentation comments keep their place: `-- |` becomes `///`, and a `-- ^`
after a constructor, a field or an argument of a signature becomes `//^`
after the same item. A signature whose arguments are documented is kept as a
signature, one argument a line, and is not folded into the annotations of
the `fn`. The section headings (`-- * ...`) and named chunks of an export
list become ordinary comments, since curly has no notation for them.

#### Fixities

The scope of a Haskell 2010 negation depends on the fixity of the operators
after it. `from-hs` takes the fixity of an operator from, in this order:

1. `--fixities`;
2. a fixity declaration of the module (a local one inside its `where` or
   `let`); a binding of the module without a declaration is `infixl 9`;
3. a built-in table of the operators of well-known modules (the Prelude,
   `base`, `containers`, `filepath`, `lens`, `aeson`, QuickCheck and
   others), each entry with the modules that export the operator.

The table is read through the imports of the module. An entry applies when
an import can bring the operator into scope from one of its modules: the
import is not `hiding` it, has no import list or names it there, and is
unqualified for an unqualified use or carries the qualifier of a qualified
one. So `\\` is `infix 5` next to `import Data.List` and `infixl 9` next to
`import Data.Map`, and `import Prelude hiding ((^))` takes the `^` of the
Prelude out of the picture. An import of a module the table does not know
may re-export anything; next to one, an operator that the table knows under
one fixity only keeps that fixity.

`from-hs` does not guess. The module is not converted, and the message names
the operator and the position, when the scope of a negation depends on an
operator

- that is in no table and comes from an import (give the fixity with
  `--fixities`);
- that two imported modules of the table declare on different sides of the
  negation (`.=` of `lens` and of `aeson`); modules that agree on the side
  are no conflict;
- that the module hides from its well-known home and takes from elsewhere;
- that no import can bring into scope.

There is no way to write the negation so that it is right under every
fixity: under `LexicalNegation`, which every curly file has on, a prefix
minus always binds tighter than any operator, so parentheses have to go
either around the operand alone or around the whole operator expression,
and which of the two is the question.

`--verify` cannot catch a wrong fixity. GHC's parser does not resolve
fixities, so the two syntax trees are compared after `from-hs` has applied
its own reading to both. What does catch one is compiling and running both
sides, which the test suite does for its own programs.

#### Modules with CPP

A module that uses the preprocessor is converted around its directives.
curly accepts a directive between declarations, between the members of a
class, instance or `where` body, between statements and between the
alternatives of a `match`, and reads the items of every branch; `from-hs`
produces exactly that. The file is cut at its directive lines, every part in
between is parsed with GHC's parser, and the directive lines are copied to
where they stood:

```haskell
{-# LANGUAGE CPP #-}
f :: Int
#if MIN_VERSION_base(4,8,0)
f = 1
#else
f = 2
#endif

g x = case x of
#ifdef WINDOWS
  '\\' -> True
#endif
  '/' -> True
  _ -> False
```

```curly
{-# LANGUAGE CPP #-}
f : Int
#if MIN_VERSION_base(4,8,0)
let f = 1
#else
let f = 2
#endif

fn g(x) = match (x) {
#ifdef WINDOWS
  '\\' -> True
#endif
  '/' -> True
  _ -> False
}
```

Every branch is converted, not only the one the preprocessor would select.
The rest follows from what is Haskell before the preprocessor has run:

- A directive anywhere else in a declaration (inside an expression, between
  the constructors of a `data` declaration, between guards) keeps that
  declaration as raw Haskell, directives included.
- A top-level item that GHC's parser refuses because its branches do not
  read as one declaration is kept as raw Haskell in the same way.
- A declaration that uses a macro which is not a single token (one with
  parameters, or one whose body is more than a name or a literal) is kept as
  raw Haskell. The macros are those the file defines with `#define` and
  those of the files it includes with `#include "file.h"`, looked up next to
  the module and in the `include-dirs` of the cabal file. A macro from a
  header that is not found is not known and is read as the name it looks
  like.
- An import that follows declarations of another branch is kept as raw
  Haskell: curly takes an import after a declaration only in that form.
- An unqualified import with an alias (`import M as N`, with or without a
  list) is kept as raw Haskell: in curly an alias makes the import
  qualified. `import qualified M as N` without a list is written
  `import M as N`.
- In a `let` block, bindings on the two sides of a directive do not see each
  other in curly; a group whose bindings do is kept raw with its
  declaration.

The module is not converted, with the reason and the line on standard
error, when

- a directive stands inside the module header (an export list with
  conditional entries) or inside an import;
- a conditional begins between two declarations and ends inside one, or the
  other way round;
- the module header is written in more than one branch;
- the file includes Haskell source (`#include "Common.hs"`);
- a directive stands inside a comment, or a part is not lexically Haskell
  before the preprocessor has run.

`--verify` runs `ghc -E` on the original and on the Haskell generated from
the curly file, and compares the two syntax trees. `ghc` has to be on the
`PATH`; the `MIN_VERSION_` and `VERSION_` macros of packages that `ghc` does
not define itself are taken as satisfied. This checks the branches that the
default settings select and no others; a branch that is not selected has
been converted with the same code, but is compared with nothing. When the
preprocessor fails on the original (a system header that is missing), the
result is reported as converted and not compared.

#### Modules that are not converted

Besides the cases of the two sections above, a module is left alone, with a
reason on standard error and exit code 2, when it is literate Haskell; when
GHC's parser rejects it or does not know one of its extensions; when it has
`LINE` or `COLUMN` pragmas (a generated file); or when a declaration that
has to go into a raw block contains a negation that reads differently under
`LexicalNegation`.

Limits:

- An operator that reaches the module through an import the table does not
  know, and that shares its name with a well-known operator of another
  fixity, gives a wrong negation scope without any message.
- A negative literal changes from `negate (fromInteger 5)` to
  `fromInteger (-5)`. The standard numeric types cannot tell; a `Num`
  instance that builds syntax trees can.
- `--verify` compares syntax trees after normalising the intended
  differences. It does not compare documentation comments and compiles
  nothing.
- The output goes through curly's formatter (`curly fmt`), which breaks the
  lines that are too wide. The comments of the Haskell file are carried
  over, but a comment in the middle of an expression can end up in front of
  its declaration.

### `to-hs`

`curly-tools to-hs FILE.curly` is the other direction: it prints the Haskell
that `curly build` would generate for one file, position pragmas included, on
standard output. That text is for GHC.

`curly-tools to-hs --pretty FILE.curly` prints the translation for a reader
instead: without position pragmas, and with layout in place of the braces
and semicolons.

```haskell
{-# LANGUAGE LexicalNegation, NamedFieldPuns #-}
module Main (main) where

import Data.List (sort)

data Shape = Circle {radius :: Double} | Square {side :: Double}

-- | The area.
area :: Shape -> Double
area s = case (s) of
  Circle {radius} -> pi * radius * radius
  Square {side} -> side * side

main :: IO ()
main = do
    let xs = sort (map area [Circle {radius = 1}, Square {side = 2}])
    unless (null xs) (do
        print xs)
    putStrLn (if (length xs > 1) then "several" else "one")
  where
    unless :: Bool -> IO () -> IO ()
    unless c act = if (c) then pure () else act
```

It is the emitter's output rewritten token by token, not a pretty-printed
syntax tree: the tokens and the line breaks inside a declaration are those
of the plain translation, so the parentheses the emitter writes to be safe
are still there, and lines are not wrapped. Every block gets its
indentation, a blank is set or removed between tokens where that cannot
matter, and the blanks next to an operator stay as they are.

- Before the text is printed, GHC's parser reads it and the plain
  translation, and the two syntax trees are compared (with the comparer of
  `from-hs --verify`). Only a text that passes is printed with layout.
  Otherwise the braces and semicolons stay, only the position pragmas go,
  and a note on standard error says why; the exit code is still 0.
- A file with preprocessor directives always keeps its braces, and is not
  compared: it cannot be parsed before the preprocessor has run.
- A declaration that contains Haskell layout of its own, from a raw block,
  keeps its lines and the columns of its tokens, and with them the braces
  and blanks the emitter wrote in that declaration.
- An empty block keeps its braces (`where {}`, `case x of {}`).
- Positions are gone: an error GHC reports for this text does not point into
  the curly file. Do not build from it.
- `-X EXT` names an extension that is on without being named in the file.

`--ormolu[=PROGRAM]` does the same and then sends the text through the
Haskell formatter [ormolu](https://github.com/tweag/ormolu), or through
`PROGRAM`, which has to read standard input and write standard output. The
formatter is not part of curly and has to be installed.

`curly-tools corpus [--details] PATH...` measures `from-hs` on existing code
and writes nothing. For every `.hs` file below the paths (files or
directories, with the settings of the nearest `.cabal` file) it runs `from-hs`
and the round trip of `--verify`, and prints one summary: how many files were
converted, how many of the results curly accepts, how many are equivalent
after the round trip, how many declarations stayed raw blocks, and the
reasons for whatever failed. Modules with CPP are compared after `ghc -E`,
one run of it per side and file. `--details` adds, on standard error, each file that did
not pass with its reason.
