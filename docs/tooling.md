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
| `curly-lsp` | `curly-lsp` | language server: curly's diagnostics in an editor, the outline of a file, formatting, completion of the names in the file; if that is switched on, GHC's diagnostics from the build, or types, hover, completion and definitions from a haskell-language-server it runs |
| `curly-tools to-hs` | `curly-tools` | translate one curly file to Haskell on standard output, for GHC or, with `--pretty`, for readers |

Every program and every subcommand prints its usage with `--help` or `-h`, on
standard output and with exit code 0. A command line that `curly` or
`curly-tools` cannot make sense of (an unknown option, a missing or a
surplus argument) is a usage error: the usage goes to standard error and the
exit code is 2.

`curly` and `curly-lsp` depend only on libraries that ship with GHC.
They build with GHC 9.4 or later. `curly-tools` uses the `ghc` library and
has to be built with GHC 9.6; with another compiler it is left out of the
build.

curly translates text to text and knows nothing about types; type errors come
from your normal build. Two programs can run that build for you and read its
output: `curly diag` on the command line, and `curly-lsp` when it is told to.
`curly-lsp` can also start a haskell-language-server for the generated
Haskell and pass on what it knows. Nothing else runs a compiler, and neither
of the two does unless it is switched on.

The one setting a project has is in a file [`curly.toml`](#curlytoml). Every
command reads it.

## `curly check`

```sh
curly check [OPTIONS] FILE|DIR...
```

Parses and lints the files and prints the diagnostics on standard error. A
clean file prints nothing. The exit code is 0 when there is no error, 1 when
there is one in any of the files (warnings do not count), 2 for a usage
error. Files must be UTF-8.

A directory stands for the curly sources below it, as with `curly fmt`: the
`.curly` files, and the `.hs` files whose `OPTIONS_GHC` pragma at the top
makes curly their preprocessor (`-pgmF curly`). Other `.hs` files are not
looked at, directories whose name starts with a dot are skipped, and the
files are taken in the order of their paths. A directory without such a file
is clean. The options apply to every file; `--dump-tokens` and `--dump-cst`
are for single files, and with a directory they are a usage error.

| Option | |
|---|---|
| `--dump-tokens` | print the token stream, one token per line: index, span, kind, text, then for a whitespace-sensitive symbol its class (`prefix`, `tight`, `loose`) and the flags `ws-before`, `ws-after`, `first-on-line`. Automatic semicolons appear as `TkSemi auto`. |
| `--dump-cst` | print the syntax tree, one node or token per line, indented |
| `--gen-dir DIR` | also check that `DIR`, the output directory of `curly build`, holds output generated from the current content of each file (see below) |
| `--lint=...`, `--no-lint=...`, `--lint-info=...`, `--lint-warn=...`, `--lint-error=...` | see [Lint](#lint) |

`--dump-tokens` is the quickest way to see how a line was split into
statements or whether a `-` was read as prefix or infix.

`curly check` reports what `curly build` would report. A few errors are
found only when a file is translated (`emit/...`), so a file without a
syntax or lint error is translated too and the result is thrown away.
`curly-lsp` does the same.

## `curly.toml`

```toml
# the settings of the project
overloaded-strings = true
```

The set of language extensions is the same for every curly file and cannot be
changed, neither by a `LANGUAGE` pragma nor by an option. The type of string
literals is the one choice there is: with `overloaded-strings = true` a
literal has the type `IsString a => a`, so that it can be a `Text`; without
it, a `String`.

- The file that counts for a source is the first `curly.toml` in its own
  directory or one above it. Usually there is one, in the package root.
- `overloaded-strings` is the only key, and `true` and `false` are its
  values. Blank lines and comments with `#` are allowed; anything else is an
  error, and the command stops (a running `curly build --watch` reports it
  and waits for the correction):

  ```text
  /work/wordfreq/curly.toml:1:1: error: [config]
      `overloaded-strings` is `true` or `false`
  ```

- With the setting on, the generated files import the type `Text` of
  `Data.Text` and have a `default` declaration, which lets `print("a")`
  choose `Text`. The package has to depend on `text`.
- Where a literal gets its type from that declaration, GHC says so under
  `-Wall`, as it does for the number in `print(2 ^ 10)`:

  ```text
  src/Main.curly:2:3: warning: [GHC-18042] [-Wtype-defaults]
      • Defaulting the type variable ‘a0’ to type ‘Text’ in the following constraints
  ```

  The warning is at the function that leaves the type open (`print`,
  `show`), not at the literal. It goes away when the literal has a type,
  `print(("a" : Text))`, when the function asks for one, `putStrLn("a")`, or
  with `-Wno-type-defaults` in the `ghc-options` of the package.
- A literal that is the argument of a function over any container has no
  type at all, and that is an error: `length("abc")` is `length(("abc" :
  String))` with the setting on.
- List `curly.toml` in `extra-source-files` when the source distribution
  needs curly to build.
- What the cabal file says about extensions (`default-extensions`,
  `default-language`) does not change a curly module. Each generated file
  names its extensions, and those that would change the meaning of a program
  are named with `No` in front.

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
- The compiler options of a file go into `{-# OPTIONS_GHC ... #-}` in front
  of its module header, and are copied to the output.

| Option | |
|---|---|
| `-o DIR`, `--out-dir DIR` | output directory (default `gen`) |
| `--check` | write nothing; translate, compare with the output directory, list every file that is missing, out of date, or left over from a deleted source, and exit with 1 if there is any. For CI. |
| `--watch` | after the build, keep running and translate files as they change |
| `--check-output` | run the invariant checker on every generated file (see [Emission invariants](#emission-invariants)); a violation fails the file |
| `--line-path=relative\|absolute` | how the `LINE` pragmas spell the path: relative to the current directory (default) or absolute |
| `--line-target=source\|self` | which file the `LINE` pragmas name: the `.curly` file (default) or the generated file itself |
| `--positions=full\|header` | `full` (default): pragmas wherever they are needed to keep lines and columns. `header`: only the `LINE` pragma at the top of the file. |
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
  columns in GHC's messages are approximate, and so is the line where the
  translation has to put something in another order than the source.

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
combined with `--check`.

It watches the `.curly` files and the `curly.toml` that applies to them.
When that file changes, appears or disappears, every source it applies to is
translated again. A mistake in it is reported once, the sources it applies
to count as failed and keep their outputs, and the watch goes on; they are
translated when the file is corrected. After a change of the command line
options or of curly itself, restart it.

Both mechanisms print the same lines for the same changes, except that
several saves of a file in quick succession can be one translation with
`fsnotify` and two with polling. With `fsnotify` every directory below the
source directories has a watch of its own (Linux limits their number per
user, `fs.inotify.max_user_watches`), and the directories above them are
watched for `curly.toml`. A directory that cannot be watched is named in
a warning, once; changes there are found within five seconds, because the
directories are also looked at every five seconds without a notification.
The test-suite of the command line tool runs against either mechanism:

```sh
cabal test curly:test:cli --constraint='curly +fsnotify'
```

## `curly fmt`

```sh
curly fmt FILE                    # the formatted text on standard output
curly fmt -w FILE|DIR...          # rewrite the files in place
curly fmt --check FILE|DIR...     # write nothing; list what is not formatted
curly fmt --stdin                 # from standard input to standard output
```

A directory stands for the curly sources below it: the `.curly` files, and
the `.hs` files whose `OPTIONS_GHC` pragma at the top makes curly their
preprocessor (`-pgmF curly`). Every other `.hs` file is left alone, and
directories whose name starts with a dot are skipped. A file that is named
on the command line is formatted whatever it is called. `-w` (`--write`)
prints the files it changed
and leaves a file that is formatted already untouched, modification time
included. `--check` prints the files that `-w` would change and exits with 1
if there is one, which is what a CI job wants. `--stdin --check` prints
`<stdin>` in that case. `--width N` changes the width the formatter aims at.

| Exit code | |
|---|---|
| 0 | nothing to report |
| 1 | a file has syntax errors, is not valid UTF-8 or cannot be read; with `--check`, a file is not formatted |
| 2 | usage error |

A file with syntax errors is not formatted. Its errors are printed as `curly
check` prints them, the file is left as it is, and the other files are still
done.

The formatter changes the white space between tokens, and three things
besides: an explicit `;` at the end of a line goes when the line break alone
ends the statement, a `;` directly behind another one goes because the
statement between them is empty (`a;; b` becomes `a; b`), and a comma
in front of a closing bracket on the same line goes too. It never reorders,
adds or removes anything else, and it does not join lines: where you break a
line is yours to decide, and it only adds breaks to lines that are too wide.

```curly
module Tidy

export data Shape { Circle { radius: Double }, Square { side: Double } }

export fn area(s: Shape): Double = match (s) {
  Circle { radius } -> pi * radius * radius
  Square { side } -> side * side
}

export fn describe(shapes: [Shape]): String {
  let areas = shapes |> map(area)
  "areas: ${show(areas)}, the largest: ${show(maximum(areas))}, in all: ${show(sum(areas))}"
}
```

The style:

- Two columns for every level of nesting, measured from the line that opens
  the bracket. A closing bracket that starts a line stands under the start
  of the line that opened it. A continuation line is two columns in from the
  start of its statement or declaration.
- One blank between tokens, with the exceptions that make curly read as it
  does: none inside `( )`, `[ ]` and `< >`, one inside `{ }`, none inside
  the braces of `${ }` and `#{ }` in a string; none between a
  function, a constructor or a type and its `(` or `<`; none before `,` and
  `;`; `x: T` for the annotation of a parameter, a result, a binding and a
  field, ` : ` in `(e : T)`; none in front of the `?` that takes the result
  of an action, which is never moved to the next line.
- Operators keep the blanks that give them their meaning. `a - b`, `-x`,
  `r.field` and `f . g` are different tokens to curly depending on the
  blanks around them, so a blank next to one of these symbols is never added
  or taken away; only a run of several blanks becomes one. The same holds
  around `..` in a range.
- At most one empty line in a row, none after an opening bracket or before a
  closing one, none at the start of the file, one line break at its end. No
  blanks at the end of a line.
- Comments stay where they are: a comment behind code stays behind it, at
  the distance it had, and a comment on its own line is indented like the
  line after it. The text of a comment is never changed, and a line that is
  too wide because of a comment is not broken.
- A line wider than 100 columns is broken, at the outermost place that helps:
  behind the `=`, `->` or `=>` that starts a right-hand side; at the commas of
  a bracketed list, one item to a line, the closing bracket on a line of its
  own; in front of the operators of a chain, those that bind loosest first; in
  front of the arrows of a type; in front of `else`; in a comprehension in
  front of the `|` and behind every comma after it. Constraints of a `fn`, a
  `class` or an `instance` that reach past the width, with the `=` or the `{`
  behind them, go to a line of their own, in front of the `where`; if that line
  is too wide as well, the `where` stands alone and every constraint has its
  line below it. A line is only broken where the break cannot end a statement:
  an operator or an arrow goes to the start of the new line and an opening
  bracket never does. A line is never broken in front of the `catch` or the
  `finally` of a `try`, where the word would become the name of a function; a
  `try` that is too wide is broken inside its blocks.
- The guards of an alternative that follow the first one on lines of their
  own stand under it.
- Trailing commas are not added. One that is followed by a line break is
  kept.
- The lines end the way the first line of the input ends: a file whose
  first line ends with a carriage return and a line feed is written with
  that pair at the end of every line, every other file with a line feed
  alone. A file with both kinds comes out with one, also inside a block
  comment. A string that goes over several lines and a quasi-quote keep the
  line ends they have.
- Not touched at all: string and character literals, quasi-quotes, pragmas.
  A line is never broken inside a string, also not in the expressions of
  `${...}` and `#{...}`.
- Nothing is rewritten: `{}` and `{ }` both stay, and parentheses are neither added nor removed.

Formatting is idempotent, and it cannot change the program: before the
formatter returns a text it parses it again and compares the tokens, their
prefix, tight or loose reading, the semicolons and the comments with those
of the input. If that comparison failed the file would be reported with
`[internal/format]` and left alone, which is a bug to report. Semicolons in a
row count as one in that comparison, and the line ends of a block comment
are not part of it.

The formatter is the function `formatSource` of the module `Curly.Format` in
curly-core; `curly-lsp` uses it too.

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
    curly.toml
    src/Main.curly
    src/WordFreq/Count.curly

executable wordfreq
    hs-source-dirs:   gen
    main-is:          Main.hs
    other-modules:    WordFreq.Count
    build-depends:    base, containers, text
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
  from its current content and with the current settings of `curly.toml` (it
  compares the recorded hash and reports `gen/stale`, `gen/missing` or
  `gen/no-manifest`); unlike `curly build --check` it does not notice a
  hand-edited output, a different curly version or different options.
- In GHCi, `:reload` only rereads the files in `gen/`; keep
  `curly build --watch` running next to it.
- Coverage with hpc needs a build with `--line-target=self` (see above).
- HLS on its own sees the generated files, not the `.curly` files. Its
  diagnostics for `gen/Foo.hs` are in the lines and columns of
  `src/Foo.curly`, and most of its hovers and definitions there are missing,
  because it looks at the text of the generated file in those places. Do not
  attach it to this layout directly: let `curly-lsp` run it, which gives
  hover, completion and go-to-definition in the `.curly` files (see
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
the output; other options of the pragma stay. Options for curly are passed
with `-optF`: `--positions=header`, `--check-output` and the lint options.

```text
{-# OPTIONS_GHC -F -pgmF curly -optF --no-lint=return-last #-}
```

Limits:

- `curly` must be on the `PATH` of whatever runs GHC: cabal, GHCi, HLS. Every
  environment that compiles the package needs it, which makes this layout
  unsuitable for a library that is published as source.
- No `CPP` in `default-extensions` or `ghc-options` either. cpp would run
  before the preprocessor and damage curly source; curly refuses input that
  starts with a cpp line marker (`pgmf/cpp`).
- The `OPTIONS_GHC` pragma must come before the first curly comment. GHC
  reads the file header with Haskell's lexical rules, stops at `//`, and
  would not call the preprocessor at all.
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
with a preprocessor: type errors at their place in the curly text, also for
a text that is not saved yet, hover, definitions and completion. What it
shows is in Haskell notation (`greeting :: Text -> Text`). When curly
rejects a file, HLS shows only an unlocated "preprocessor failed" message at
the top of the file; `curly-lsp` running next to it shows where the error
is. The hlint plugin of HLS reads the file itself and reports a parse error
at the first line that is not Haskell, usually the first `import` with a
list, as a remark; the HLS setting `haskell.plugin.hlint.globalOn` switches
it off. (Tried with HLS 2.14.0.0 and GHC 9.12.4 on
[examples/pgmf](../examples/pgmf).)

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
- `--positions=header`, if `curly build` recorded it in the manifest, becomes
  an `-optF` argument of the new line, and `--to=gen` gives the `-optF`
  arguments of the files to `curly build` and prints the command to use from
  then on. `curly build` has one set of options for all files, so files that
  pass different arguments are not converted until they agree.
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
    curly.toml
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
- The translation goes through the `-pgmF` entry point. Options for curly are
  written into the setup program (`curlyOptions`).
- HLS cannot open the translated modules.

Where they differ:

| | `Custom` | `Hooks` |
|---|---|---|
| a `.curly` file changed | that file is translated again | every curly module is translated again; GHC compiles those that came out different |
| another version of curly, other `curlyOptions` | no effect until the source changes or `dist-newstyle` is removed | in effect at the next build that cabal has a reason to run |
| stack | builds the template (see [stack](#stack)) | does not build `Hooks` packages: "No Setup.hs or Setup.lhs file found" |

The two READMEs have the details.

### stack

The two layouts and the `Custom` setup program work with stack as they do
with cabal. Each of [examples/gen-dir](../examples/gen-dir),
[examples/pgmf](../examples/pgmf) and
[examples/cabal-custom](../examples/cabal-custom) has a `stack.yaml` that
names a snapshot and the package, and nothing else.

```sh
curly build      # generated directory only
stack build
stack exec wordfreq
```

- `curly` has to be on the `PATH` of stack for the preprocessor and for the
  setup program; without it the build stops with `ghc: could not execute:
  curly`, or with `The program 'curly' is required but it could not be
  found`.
- GHC's messages name the curly source, line and column, as with cabal.
  stack writes the path in absolute form.
- With `build-type: Custom`, stack builds again after a change to a `.curly`
  file, as cabal does.
- `build-type: Hooks` is not built. With a snapshot for GHC 9.6.6 the plan
  fails because the snapshot has Cabal 3.10. With `resolver: ghc-9.12.4` and
  `Cabal-hooks-3.14` under `extra-deps`, stack builds `Cabal-hooks` and then
  stops with "No Setup.hs or Setup.lhs file found" (S-3118).
- [`curly diag -- stack build`](#hints-for-ghcs-diagnostics-curly-diag)
  understands the output, also that of a project with several packages,
  where stack writes the name of the package in front of every line.

Tried with stack 3.11.1, the snapshot lts-22.43 and GHC 9.6.6 (the snapshots
lts-22.33 to lts-22.43 have that compiler), on the three examples one by one
and as three packages of one `stack.yaml`; `Hooks` also with GHC 9.12.4.

### A Prelude of your own

Curly has no Prelude of its own: a curly file imports the `Prelude` of
`base`, as a Haskell file does. A package can put another module in its
place with `mixins`, for all modules of a component:

```cabal
executable app
    build-depends:    base >=4.17 && <5, my-prelude
    mixins:           base hiding (Prelude),
                      my-prelude (My.Prelude as Prelude)
```

The translation does not change: the code that curly adds for loops and other
statements imports what it needs from other modules of `base`.

- The `.hs` files of the component get the other Prelude too.
- The setting is one of cabal. GHC called without cabal takes the `Prelude`
  of `base` and says nothing about it, so a name that both have can mean
  something else there.
- A name that the other Prelude defines anew, a `head` that gives a `Maybe`
  for instance, is ambiguous in a file that also imports all of `Data.List`.
- A name that the other Prelude has in addition makes an import of it
  redundant: with `-Wall` GHC warns about `import Control.Monad { when }`.
- The tutorial and the messages of curly mean the `Prelude` of `base`.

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

Every token of the output that comes from the source carries its source
position, and the translator writes `LINE` and `COLUMN` pragmas where GHC
would otherwise count a different one. Text that has no Haskell counterpart
(`fn`, `let`, the parentheses and commas of a call) is replaced by white
space, so most lines need few pragmas or none. The start of a generated file
looks like this (the two long pragmas are shortened):

```haskell
{-# LINE 1 "src/Data/Shape.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, ... #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns #-}{-# COLUMN 1 #-}module Data.Shape (Data.Shape.Shape(..), Data.Shape.area) where {

       data Shape = Circle Double | Rect Double  Double;

          area :: Shape ->Double;{-# COLUMN 11 #-}area s                 = case  (s) of {
  Circle r  -> pi * r * r;
  Rect w  h  -> w * length h
}
```

- The first physical line is the `LINE` pragma. The extensions and compiler
  options are on the second physical line, which is source line 1, followed
  by `COLUMN 1`.
- The compiler options are those curly sets and after them those of the
  source file. curly sets `-Wincomplete-uni-patterns` and
  `-Wno-name-shadowing` in every file: a name that is taken again in a block
  is no mistake in curly, and an assignment to a `var` becomes a new binding
  of the same name. A file that wants the warning back asks for it,
  `{-# OPTIONS_GHC -Wname-shadowing #-}`, and that wins because it comes
  later.
- The export list is made from the `export` declarations.
- All layout is explicit braces and semicolons, so the columns of the output
  are free to follow the source.
- A token that belongs further down is reached with line breaks, one that
  belongs further up with a `LINE` pragma on a physical line of its own. A
  signature made from inline annotations stands in front of the function, and
  each of its types keeps the position of the annotation it came from. A
  misspelt type is reported where you wrote it. After such a place the
  physical line numbers of the generated file no longer equal the source
  line numbers; the mapped ones still do.
- An action with a `?` becomes a statement in front of the one it is in,
  `curly'b1 <- action`, with a name that is counted through the file. The
  action keeps its place in the source, and the name stands where the action
  was; in front of the dot of a field it is in parentheses, whose closing
  one stands where the `?` was.
- Loops, assignments and some uses of `return` become calls of small
  functions that stand at the end of the file, each with its signature and an
  `INLINE` pragma: `curly'for`, `curly'while`, `curly'join`, `curly'set`,
  `curly'var` and, for a loop whose list is used, `curly'yield` and
  `curly'collect`; for a `try` with `catch` clauses, `curly'try` and
  `curly'catch`. Only those a file uses are there. Where the translation needs something from a
  library it imports it under the alias `Curly`. Names that begin with
  `curly'` and that alias are curly's own.

Conventions, which are GHC's:

- Lines and columns start at 1.
- A column is a count of Unicode code points, not of bytes or UTF-16 units.
- A tab advances to the next column of the form 8k + 1. A tab in a source
  file gets one warning per file (`lex/tab`).
- curly's own diagnostics use the same conventions and the same
  `file:line:col:` shape.

What you can rely on:

- **Lines are exact.** Every identifier and every literal of the source is on
  its source line in the generated file. `curly build --check-output` and the
  test suite check this.
- **Columns are exact nearly everywhere.** The translator puts every
  identifier, literal and operator at its column if a pragma can stand in
  front of it. The test suite compares the columns with those of GHC's lexer,
  but there is no promise for a single token.

Where a column can be off:

- A token that directly follows a whitespace-sensitive symbol, as in `r.x`,
  `-x` or `x@p`, when the operand in front had to be parenthesised. No pragma
  can be placed between the two without changing the meaning.
- The *end* of a span can be a column short, for example for an expression
  that ends with a call, whose `)` is not in the output.
- A diagnostic about a generated signature as a whole, or about a whole loop,
  has the right line and an approximate column range.
- With `--positions=header`, columns are not exact at all.

## Emission invariants

The translator's output has to satisfy the rules below. `Curly.Check`, a
checker that shares no code with the emitter, verifies a part of them on a
generated file by lexing it again and comparing it with the source;
`curly build --check-output` runs it. A violation is a bug in curly and is
reported as `internal/invariant` with the rule identifiers.

Checked in every file:

| Rule | |
|---|---|
| `E1/header` | the first line is `{-# LINE 1 "path" #-}` with the expected path |
| `E1/line-own-line` | every other `LINE` pragma stands alone on its physical line |
| `E1/line-path` | and has the path of the header |
| `E1/token-line` | every identifier and literal of the source is on its source line |
| `E2/column-number` | a `COLUMN` pragma is well formed and its number is at least 1 |
| `E2/layout-brace` | every layout keyword (`where`, `of`, `do`, `let`) is followed by `{`, with nothing between the two |
| `E3/comment` | the output contains no comment other than the documentation comments of the source |
| `E9/record-update` | a record update `{ ...e, fields }` is written `e { fields }` when `e` is a variable or a chain of field accesses on one, and `(e) { fields }` otherwise; it never turns into a record construction |
| `E11/cases` | a first lambda parameter named `cases` is parenthesised, so that it is not read as `\cases` |

Not looked for by the checker, but covered by the test programs, which are
compiled with `-Wall -Werror` and run:

- Rewriting never makes two symbols run together into another operator or
  into `--`, `{-` or `-}` (`{-1}` is written `{ -1}`).
- A whitespace-sensitive symbol keeps its meaning. Where removing a call's
  `)` would change it, the operand is parenthesised: `f(x)-y` becomes
  `(f x)-y`, `f(x).y` becomes `(f x).y`.
- A negation is parenthesised where Haskell needs it, as a negative literal
  in a pattern is: `(-1)`.
- What the emitter adds causes no warning under `-Wall`.

With `--positions=header` the checks that locate output tokens by position
are skipped.

## Lint

The lint looks for code that parses but probably means something else. It is
syntactic and takes no part in the translation. `curly check`, `curly build`,
the `-pgmF` entry point and `curly-lsp` all run it. A finding at level
*warning* is printed and changes nothing. A finding at level *error* is
treated like a syntax error: `curly check` exits with 1, `curly build` does
not write the file, the preprocessor fails. A finding at level *info* is a
remark from a rule that guesses and can be wrong: it is printed with `info:`
where a warning has `warning:`, an editor shows it as information, and it
changes nothing either. Such a rule says nothing about a line that has a
syntax error.

| Code | Rule | Default | Finds |
|---|---|---|---|
| L1 | `cons-as-annotation` | error | a pattern signature `(x : xs)` whose type is a lone type variable that is not bound explicitly: cons is `::` |
| L4 | `shadowing-let` | error | `let x = ... x ...` where an `x` was bound earlier in the same function: the new `x` refers to itself |
| L5 | `pure-not-last` | warning | `pure(...)` as a statement that is not the last of its block: it does not leave the function, `return` does |
| L10 | `js-operator` | warning | the operators `!==` and `===`, and a prefix `!` where an expression is expected |
| L11 | `tuple-param-lambda` | info | `(a, b) => e` as an argument of a call that has a list of tuples of that size among its other arguments, written out or made by `zip`, `zip3`, `toList`, `assocs`, `toAscList`, `toDescList` or `indexed` (qualified or not): the lambda takes two arguments; one that takes a pair apart is `((a, b)) => e` |
| L12 | `pure-block-statement` | info | an expression statement that is not the last statement of the body block of a function with inline annotations, when the block has no `?` and the result type is not a type application (`IO<Unit>`, `m<a>`) or a type variable: a block in a pure function is a `let ... in`. Also an expression statement in the body of a `for` or `while` of such a function: its value is thrown away |
| L14 | `pun-in-trailing-block` | warning | `p { age }`: a trailing block that passes `age` to `p`, not a record update |
| L16 | `constraint-in-return-type` | warning | `=>` at the top of an inline result type: constraints go in the `where` clause |
| L17 | `glued-operator` | warning | an operator that starts with `=>`, `->`, `<-` or `=`, as in `x=>-x`, or with a `?` that touches the operand in front of it, as in `x?+1`, and is neither defined in the file nor a well-known one: a space is probably missing |
| L18 | `no-exports` | warning | a module with a header, other than `Main`, that has declarations and exports nothing; a module with an instance is left alone |
| L19 | `curried-call` | info | `g(a)(b)`, which is `g(a, b)` |
| L20 | `piped-division` | warning | `n \|> div(2)`, which is `div(2, n)` because the piped value comes last; also with `mod`, `quot`, `rem`, `divMod`, `quotRem`, `shiftL` and `shiftR` |
| L21 | `comparison-as-type-arguments` | warning | `f(a<b, c>(d))`: `<b, c>` is read as the type arguments of `a`, not as two comparisons |
| L22 | `return-nothing` | warning | `return []` and `return mempty`: the empty list is the result of the whole function |
| L23 | `return-last` | warning | `return e` as the last statement of a function: the value alone says the same |
| L24 | `lowercase-type` | warning | a type variable with the name of a well-known type in another language, such as `int`, `string` or `bool`: the type is `Int`, `String`, `Bool` |
| L25 | `literal-guard` | warning | a guard that is a literal, `0 \| 1 -> e`: several patterns for one branch are separated by commas, `0, 1 -> e` |
| L26 | `loop-without-yield` | warning | a loop whose list is used, `let ys = for (…) { … }`, and no `yield` in its body belongs to it: the list is always empty |
| L27 | `loop-as-comprehension` | info | a `for` over lists whose list is used and whose body is one `yield`, `for (let x in xs, x > 0) { yield x * x }`: the list comprehension `[x * x \| let x in xs, x > 0]` says the same. A comprehension takes its elements from lists only and a `for` from any `Foldable`, so the rule speaks only where every source is a list literal, a range, a comprehension, a string, a value annotated with a list type, or a name the function declares once with a list type (`xs: [Int]`, `String`); a `for` over any other name or call is left alone, and so is a body with a `?` |
| L30 | `show-insert-string` | warning | `#{e}` where `e` is a string literal, a character literal, a string with insertions, a call of `show`, or a name that the function declares as a `String`, a `Text` or a `Char`: it would be shown with its quotes, a string is inserted with `${e}`, and with `${show(e)}` if the quotes are wanted. GHC reports the same from the types; this rule also sees a `Text` in a project without `overloaded-strings` |
| L31 | `clause-on-new-line` | warning | a statement that is a call of `catch` or `finally` with a trailing block, directly behind a statement `try { … }`: two calls of the functions of these names, not a `try` with a clause, which begins on the line of the `}`, `} catch (e: T) {` |
| L32 | `unreachable-catch` | warning | a `catch` clause that is never reached: one behind `catch (e: SomeException)`, a second clause for the type of a clause above it whose pattern takes every exception of that type, or a second clause for a constructor behind one whose fields are all names, `catch (Failed(n))` and then `catch (Failed(m))` |
| L33 | `catch-all` | info | `catch (e: SomeException)` whose clause neither throws again nor leaves: it also catches the exceptions that stop a thread from outside |
| L34 | `yield-before-return` | warning | a `yield` in a block whose following statements leave the function with `return` on every path: the list of the loop is dropped with the `return`, so the value is never used |
| L35 | `single-quotes` | error | `'hello'`: a string has double quotes, and this is the Template Haskell name of a value called `hello'`. The name of a value that does end in a tick is written with backticks, ``'`foldl'` `` |
| N1 | `newline-open-paren` | warning | a statement that starts with `(` on a new line after an expression, a definition or an assignment: not a call of the previous line |
| N2 | `newline-prefix-operator` | warning | a statement that starts with a prefix `-` or `!` on a new line: not a binary operator |

L11 and L12 are heuristics. L11 does not know what the function does with
its arguments (`foldl((acc, p) => ..., z, [(1, 2)])` is reported although it
is right), and L12 takes a result type that is a bare name for the type of a
value, which is wrong for a synonym of a monadic type (`type App = ...`).
That is why they are remarks; `// curly-ignore:` silences one.

A code that is missing in the table is not in use.

The N rules belong to the automatic semicolon rules of
[language.md](language.md#line-breaks). N1 and N2 stay silent when the
previous statement is a declaration and the line is not indented deeper than
it, which is how the value of a pure block is normally written.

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
fn twice(x) {
  let first = x // curly-ignore: lowercase-type
  // curly-ignore: L24, L4
  let second = x
  first + second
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

The word after the position is `error`, `warning` or `info` (a remark of the
lint); the identifier in brackets names the rule. The message texts are in
English. The rule identifiers are stable, and are what tests, `curly-ignore`
comments and editor integrations should rely on. They fall into families:

| Family | Reported by | Examples |
|---|---|---|
| `lex/...` | the lexer | `lex/dash-comment`, `lex/slash-operator`, `lex/unclosed-bracket`, `lex/unterminated-string`, `lex/string-gap` (a `\` at the end of a line of a `"""` string without the `\` that ends the gap), `lex/cpp-directive`, `lex/tab` (warning) |
| `syntax/...` | the parser | `syntax/juxtaposition`, `syntax/if-without-else`, `syntax/brace-on-new-line`, `syntax/missing-comma-or-operator`, `syntax/partial-annotation`, `syntax/export-list`, `syntax/language-pragma`, `syntax/haskell-syntax`, `syntax/ternary` (`c ? a : b`), `syntax/compound-assignment` (`x += 1`), `syntax/walrus` (`let x := e`, or `x := e` for a variable), `syntax/trailing-comma` (a comma behind the last condition of an `if`, a `while`, a `for`, a guard or a comprehension), `syntax/reserved-operator` (a definition of `?` or `+=`, with `fn` or `let`), `syntax/interpolation-format` (`${x:5.2f}`, `#{n: Int}`: an insertion takes no format), `syntax/hash-comment` (`# text`), `syntax/variable-bind` (`var x <- e`), `syntax/no-parameters` (`fn main() { … }`), `syntax/empty-arguments` (`f()`, `() => e`), `syntax/bind-arrow` (`let p <- e` as a statement), `syntax/block-value` (a `{ … }` where a value is expected, without `do`), `syntax/unit` (`()`: the unit type and its value are `Unit`), `syntax/unit-name` (a `Unit` that is defined, imported or exported), `syntax/unit-argument` (`Unit(x)`, `Unit<a>`), `syntax/do-block` (a `do` in front of the block of a function, a branch or a loop), the rules for a `?` that takes the result of an action where it cannot: `syntax/bind-mark-short-circuit` (behind `&&` or `\|\|`), `syntax/bind-mark-branch` (in a branch of an `if` or a `match` inside an expression), `syntax/bind-mark-condition` (in a later condition, or in a guard), `syntax/bind-mark-comprehension`, `syntax/bind-mark-whole` (`e?` as a whole statement, result or body), `syntax/bind-mark-outside-block` (in a `let` that is not in a block, in a quotation or a splice), `syntax/bind-mark-operand` (behind a trailing block, a record construction or a loop without parentheses), `syntax/bind-mark-pure` (in a statement of a `fn` whose declared result is `Unit`, `Int`, `Integer`, `Word`, `Double`, `Float`, `Bool`, `Char` or `Ordering` and so no action; not where the file defines or imports that name or imports `Prelude`), `syntax/yield-outside-loop` (`yield e` where no loop takes the value: in a loop that is a statement, or without a loop), `syntax/yield-in-function` (in a lambda, a trailing block, a local function or a block of its own inside the loop), `syntax/yield-unit` (`yield()`), `syntax/yield-operator` (`yield - x`, an operator behind a `yield` that starts a statement of such a loop, in a file without a name `yield`), `syntax/misplaced-jump` (`continue`, or a `break` that is not applied, where a value is expected in the body of a loop), `syntax/pure-loop-bind` (`let ys = (for …)?` with a loop that runs no action; the converse is `syntax/action-in-let`), `syntax/misplaced-loop` (an operator behind a loop), the rules of a `try`: `syntax/catch-type` (`catch (e)` without a type), `syntax/clause-on-new-line` (a `catch` or `finally` at the start of a line behind a `try`), `syntax/try-clause-order` (a `catch` behind `finally`, a second `finally`), `syntax/try-block-parameters`, `syntax/try-operand` (an operator, a call or a field behind the last block), `syntax/finally-leaves` (`return`, `break`, `continue` or `yield` in a `finally` block), `syntax/finally-variable` (a `finally` block that reads a variable a clause assigns to), `syntax/yield-in-try` (a `yield` in the block of a `try` for a loop around it); an assignment in the block of a `try` to a variable from outside is `syntax/outer-variable` |
| `lint/...` | the lint; the rule name of the table above | `lint/shadowing-let` |
| `emit/...` | the emitter | `emit/escaped-keyword`, `emit/export-of-splice`, `emit/line-path` (a path with `"` or a line break cannot be written in a `LINE` pragma) |
| `gen/...` | `curly check --gen-dir` | `gen/stale`, `gen/missing`, `gen/no-manifest` |
| `pgmf/...`, `io/...` | the command line tool | `pgmf/cpp`, `io/invalid-utf8`, `io/read` (a file that cannot be read) |
| `config` | every command, for a mistake in [`curly.toml`](#curlytoml) | |
| `internal/...` | a bug in curly | `internal/invariant`, `internal/token-coverage`, `internal/format` |

The parser reports at most one syntax error per statement (declaration, block
statement or alternative) and continues with the next one. An unclosed
bracket can swallow the statements up to the end of the enclosing braces.
The lint also runs on files with syntax errors.

## Hints for GHC's diagnostics: `curly diag`

GHC reports a type error at the right place in the `.curly` file, but in
Haskell's terms, and some mistakes that are natural in curly come out as
messages that do not point at the cause. For a number of them curly has a
hint. `curly diag` runs a build command and prints its output with two
changes to GHC's diagnostics about curly sources: the message is put into the
terms of the source (see [types](#types-in-curly-notation) and
[loops](#loops-return-and-var-in-messages) below), and a line that starts
with `curly:` is added after the message of a diagnostic that has a hint:

    curly diag -- cabal build

```text
src/Main.curly:5:12: error: [GHC-83865]
    • Couldn't match type: IO<String>
                     with: [Char]
      Expected: String
        Actual: IO<String>
    • In the first argument of ‘putStrLn’, namely ‘line’
      In the expression: putStrLn line
      In the expression: let line = getLine in putStrLn line
    curly: `line` is bound with `let line = getLine`, which names the action without running it. To run it and bind its result write `let line = getLine?`.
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
- `--raw-messages` prints GHC's messages as GHC wrote them; the hints are
  still added.
- `curly diag -- stack build` works the same way. stack writes absolute
  paths, and for a project with several packages it puts the name of the
  package in front of every line, padded to the longest name
  (`wordfreq     > `). That prefix stays where it is: the message behind it
  is rewritten and the hint gets the same prefix. (Tried with stack 3.11.1
  and GHC 9.6.6, on one package and on three in one project.)
- Every other line of the output is passed through as it is. So are the
  diagnostics that GHC writes as JSON (`-fdiagnostics-as-json`), without a
  hint, and the messages about files that are not curly sources.

The hints, by their identifiers:

| Hint | When |
|---|---|
| `hint/let-bind` | a mismatch between `m a` and `a` at a variable bound with `let x = action`: the action was named, not run (`let x = action?`) |
| `hint/bind-mark-missing` | a mismatch between `m a` and `a` at a call or a name that is an argument or an operand, `putStrLn(getLine)`, also in `${…}`: `getLine?` runs the action there and gives its result |
| `hint/bind-mark-value` | a mismatch at `e?` where `e` is no action: there is nothing to run, the `?` goes |
| `hint/bind-mark-monad` | a mismatch at `e?` where `e` is a `Maybe` or an `Either` and the block is of another kind, such as `IO`: a `?` does not look into the value and leave the function, the value is taken apart with `match`; `m?.name` is no optional chaining |
| `hint/field-access` | no `HasField` instance at `e.x`: a method call in the manner of `xs.map(f)`, or a field the type does not have |
| `hint/operator-name` | an operator that is not in scope and has another name in Haskell: `!=`, `===`, `&&&`, ... |
| `hint/string-plus` | `+` on strings or lists |
| `hint/constraint-arrow` | a type where a constraint is expected, on the left of `=>` |
| `hint/kind-annotation` | a kind error at `a: K` in a list of type parameters |
| `hint/binder-list` | a type variable that the type parameter list of a `fn` does not name |
| `hint/trailing-block` | a value applied to a block: `p { ... }` meant as a record update |
| `hint/hole` | a typed hole that comes from a `_` in an expression |
| `hint/extension` | a message that asks for a language extension curly does not have on; for `OverloadedStrings`, the line for `curly.toml` |
| `hint/not-stock-derivable` | a class that `deriving` cannot write an instance of by itself |
| `hint/failed-pattern` | a `let` whose pattern does not match every value |
| `hint/tuple-parameter` | a function of two parameters where a function of one tuple is expected, or the other way round: a mismatch with a tuple at the lambda; GHC's remark that the lambda has more arguments than its type, where the type has a tuple; and, at the place where the result of the call is used, a missing instance for a function type or a function where a value is expected, when a lambda of several parameters is passed to `map`, `filter`, `forM_`, `sortOn` or another function that calls its argument with one value |
| `hint/interpolation` | a type that is not a string at `${e}` in a string, or at an operand of the arithmetic in it (`${1 + n}`, `${sum(xs)}`): `${e}` is put in as it is, a value is shown with `#{e}` |
| `hint/show-insertion` | at the `#` of a `#{e}` in a string: no `Show` instance for the value (derive `Show`, or insert a string with `${…}`; for an action, `#{e?}` runs it first), or a type that nothing gives, as in `#{[]}` (write it, `#{(e : T)}`) |
| `hint/return-value` | a number or another plain value after `return` in an action: the result is `return pure(e)` |
| `hint/single-quotes` | a name that is not in scope at `'word'`: a string has double quotes, single quotes are for one character |
| `hint/for-collection` | a value that is no collection behind the `in` of a `for`: a number wants a range `[1 .. n]`, a `Text` wants `unpack(t)` |
| `hint/yield-name` | `yield` is not in scope: it is the statement only in the body of a loop whose list is used, and the hint says which of the three it is: a loop that is a statement, a function inside the loop, or no loop |
| `hint/loop-list` | a list where an action is expected, at a loop whose body runs no action: the loop is the list itself, and the action is `pure(for (…) { … })` |
| `hint/loop-action` | a mismatch at a loop whose list is used and whose body runs actions, where no action is expected: the loop is an action that gives its list |
| `hint/try-monad` | a mismatch between `IO` and another type at a `try`, or at a statement of its blocks that is an action of another monad: the statement works in `IO`; run the `IO` part as one action with `lift(try { … } catch (e: T) { … })`, or use the functions of the library that knows the monad |
| `hint/catch-exception` | no `Exception` instance at a `catch` clause: `instance Exception<T>` makes the type one of exceptions |
| `hint/try-value` | a mismatch between two `IO` types at the last statement of the block of a `try` or of a clause: they give the value of the `try` and end with actions of one type; a clause without a value leaves or throws |
| `hint/tuple-argument` | a call with several arguments of a function that takes one tuple, `f(1, 2)` for `f((1, 2))`, or the other way round; a constructor of one field with several arguments, `Just(1, 2)` |
| `hint/trailing-return` | a mismatch at an `if` without `else` that has a `return` in it and stands in a trailing block or a lambda, or at the statements behind such an `if`: the `return` ends that block and not the function, which `for` and `if` as statements of the function do |
| `hint/if-without-else` | a value as the block of an `if` without `else`, which is a statement and has no value |
| `hint/loop-end` | a mismatch at the `}` of a loop that is a statement, or at a `break` in it, where the loop is the last statement of a block that has to give a value: a loop gives none, the result goes behind it |
| `hint/ambiguous-field` | an update of a field whose name two record types in scope share: GHC warns (`-Wambiguous-fields`), or rejects it where no signature gives the type |
| `hint/block-value` | a plain value as the last statement of a block that is an action: `pure(e)` |
| `hint/pure-block` | an expression statement that is not the last one in a block that is not an action; a `?` in a function that is not an action, named with its statement where GHC reports the line of a statement of a block (the cases that `syntax/bind-mark-pure` cannot decide from the result type) |
| `hint/tuple-pattern` | a pattern with several parts for a constructor that has one field, `Just(a, b)` for `Just((a, b))` |
| `hint/where-constraint` | GHC's advice to add a constraint to the context of a signature: of a `fn` or a `let` it goes in a `where` clause after the result type |
| `hint/import-constructors` | a constructor that is not in scope while the import list names its type: the constructors and fields come with `T(..)` |
| `hint/unused-result` | `-Wunused-do-bind` at a statement: the result is dropped with `let _ = action?` |
| `hint/generated-signature` | a message that quotes a signature assembled from the inline annotations of a `fn` or `let`, when no other hint applies |

The hints are decided from GHC's error code, the wording of the message and
the syntax tree at the position. They are checked against the output of GHC
9.4.8, 9.6.6 and 9.12.4; a compiler that words a message differently gets no
hint for it, and nothing else changes.

Two of them look further than the position. A lambda of two parameters that
is given to `map` is no error for GHC where it stands: `map((n, name) =>
name ++ show(n), pairs)` is a list of functions, and the message comes from
the `print` that cannot show one, or from a later line that uses the list.
`hint/tuple-parameter` therefore looks for the lambda in the call at the
position, in the call around it, and in the definition (`let`, or the
generator of a `for`) of a name used there. To keep it from speaking where
the lambda is right, the function the lambda is passed to has to be one of
`map`, `fmap`, `filter`, `concatMap`, `mapMaybe`, `any`, `all`, `find`,
`partition`, `takeWhile`, `dropWhile`, `span`, `break`, `sortOn`, `foldMap`,
`mapM`, `mapM_`, `forM`, `forM_`, `traverse`, `traverse_` and `for_`, under
any qualifier; `foldr`, `zipWith`, `sortBy` or `Map.foldrWithKey`, which call
theirs with two or three values, never get it this way. And the `else
pure(Unit)` that an `if` without `else` is given stands behind the last token
of the line, so `hint/trailing-return` and `hint/if-without-else` take the
`if` that ends on that line. The nothing that a loop gives when it is over
stands at the `}` of the loop, and the one of a `break` at the `break`,
which is where `hint/loop-end` looks.

There is no lint rule for a `return` in an `if` of a trailing block, because
it has uses: it ends the turn of a `forM_` for one element when statements
follow the `if`, and gives the result of a block passed to `forM`,
`atomically` or `bracket` early. Only GHC can tell these from the `return`
that was meant to leave the function, by the types.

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
for an application, `:` for `::` in a kind annotation and in `name : type`;
the kind `*` is written `Type`, and the tick of a promoted constructor is
left out. Lists, tuples, arrows, `forall` and contexts look the same in both.

Only types are rewritten, and a fragment is taken for a type because of
where it stands, never because of what it looks like (`f x y` could be
either):

- in quotation marks after the words `type` or `kind` (`expected type ‘T’`,
  `actual type ‘T’`, `of type ‘T’`, `has kind ‘K’`), after `No instance for`,
  `Could not deduce`, `instance for`, `instances for`, `instance of`,
  `constraint` and `standing for`, and after a quoted type and the word
  `with` (`Couldn't match type ‘A’ with ‘B’`); the words may end the line
  before, as in `Can't make a derived instance of` with `‘Num Age’` on the
  next line;
- in parentheses after `No instance for` and `Could not deduce`, as GHC 9.4
  writes a constraint, and in `add (C a) to the context of`;
- the rest of a line that starts with `Expected:`, `Actual:`, `with:`,
  `Couldn't match type:`, `Couldn't match expected type:`, `with actual
  type:` (and the same with `kind`), `from the context:` or `or from:`;
- the type of a line `name :: type`, in the lists that follow `Relevant
  bindings include`, `Valid hole fits include`, `the type signature for:`
  and `When matching types`, and after `Found hole:`, `Variable not in
  scope:`, `Data constructor not in scope:`, `Top-level binding with no type
  signature:` and `In the type signature:`, on the same line or, as GHC
  writes the warning about a missing signature for all but the shortest
  ones, on the line below.

Everything else stays as GHC printed it:

- **Expressions are not rewritten.** `In the expression: map (f x) xs` and
  `namely ‘length h’` are Haskell. Writing them as curly would need the
  fixities of the operators in them, which a message does not carry.
  Patterns are rewritten in one place, the list of a warning about an
  incomplete match ([below](#patterns-that-are-not-matched)).
- A type that GHC broke over several lines is left alone, and so is the
  list under `Potentially matching instances:`, whose entries are instance
  heads (`instance Read a => Read (ZipList a)`), which curly writes with
  `where`.
- A fragment is rewritten only if curly's own parser and translator turn the
  rewritten text back into the fragment, token for token. Whatever fails
  that test stays in Haskell notation: an unboxed tuple, a type with
  `forall {k}`, anything this reader of types does not understand. A message
  can therefore show one type in curly notation and another, next to it, in
  Haskell's.
- Messages about Haskell modules of the package, curly's own diagnostics, and
  diagnostics written as JSON or with colour escapes are not looked into.

### Loops, `return` and `var` in messages

Loops, assignments and some uses of `return` are translated to calls of
functions that are not in the source (see [Position mapping](#position-mapping)). A
message does not show their names:

```text
src/Limit.curly:5:29: error: [GHC-83865]
    • Couldn't match expected type ‘Maybe<Int>’ with actual type ‘Int’
    • In the expression: x
  |
5 |     if (x > limit) { return x }
  |                             ^
```

GHC's own message goes on with two more items, `In the expression: if (x >
limit) then x else curly'next1` and one about an argument of `curly'for`.
An item of the context or a binding that mentions such a name is left out.
Elsewhere the name is replaced by what it stands for: a `for` loop, a `while`
loop, an assignment, the rest of the block.

The same holds for the other things the translation writes that the source
does not have. The first line of a message and its position are never
touched; of the rest,

- an item of the context that quotes a `case` the source has no `match` for
  is left out. A `var`, a `let ... else` and an `if (let ...)` are
  translated to one. A `match (e)` of the source is recognised by the
  parentheses around what it looks at, and `In a case alternative` stays
  when the pattern it quotes is one of the `match` at that place, or when it
  lists the patterns that are not matched;
- `In a stmt of a pattern guard` stays only where the source has a guard or
  an `if (let ...)`;
- an item about the `else pure ()` that an `if` without `else` is given is
  left out, and so is one about the `pure ()` that a loop ends with, at the
  `}` of a loop that is a statement or at a `break` in it;
- `In a stmt of a 'do' block: _ <- e`, the form of a statement in the body
  of a loop, is shown as `e`, unless the source has `let _ = e?` there;
- a name of the modules the translation imports for itself is shown without
  its qualifier (`Ap` for `Curly.Ap`), a suggestion of such a name (`Perhaps
  you meant`) is left out, and the selector of a field, `$sel:zip:City`, is
  shown as `zip`.

What stays is the notation that is curly's own in other clothes: `"a" <> x`
for the parts of a string with `${x}`, and `do` for a block. The `show` of a
`#{x}` is called a `#{…}` insertion, and the items of the context that quote
it are left out. The message for a string in `#{…}` is curly's own text,
which GHC prints as it is. Where the
source decides (the `match`, the guard, the `let _`), it is read at the
position of the diagnostic; a message whose file cannot be read is only
rewritten in the ways that need no source.

Some messages are reported at a place of the translation and not of a token:
the `else` that an `if` without one gets is put behind the last token of the
line where its block ends. The position is left as it is, and
`hint/if-without-else` or `hint/trailing-return` says what is meant.

A `var` has the type of its first value in all of the code that follows, a
loop included, so a use or an assignment with another type is reported at
its own tokens.

The list of a loop is such a variable too, with one difference: nothing in
the source is its name. A `yield` of a value that does not fit the values
yielded before it is reported at that value:

```text
src/Mixed.curly:7:11: error: [GHC-83865]
    • Couldn't match type ‘[Char]’ with ‘Int’
      Expected: Int
        Actual: String
  |
7 |     yield show(x)
  |           ^^^^^^
```

A mismatch between the whole list and the place where the loop stands (a
function that is declared to give a `[String]` and yields numbers, a loop
where a number is expected) is reported at the `for` or `while` of the loop.
In the text of a message, `curly'yield` is shown as a `yield` and
`curly'collect` as the list of a loop.

A `try` is written in the order of the source: the block, then every clause
where its `catch` stands, then the `finally` block. A message about the
`try` as a whole (an `IO` action where another monad is expected) is
reported at the word `try`, a type that is no exception at the `catch` of
its clause, and a value that does not fit the value of the `try` at the last
statement of the block or the clause that gives it:

```text
src/Size.curly:6:63: error: [GHC-83865]
    • Couldn't match type ‘Unit’ with ‘[Char]’
      Expected: IO<String>
        Actual: IO<Unit>
    curly: the block of a `try` and its `catch` clauses give the value of the `try`, so they end with actions of one type; a clause that has no value to give leaves, with `return`, `continue` or `throwIO(e)`.
  |
6 |   let text = (try { readFile(path) } catch (_: IOException) { putStrLn("none") })?
  |                                                               ^^^^^^^^^^^^^^^
```

The items of the context that quote what stands around the blocks in the
translation are left out, and `curly'try` and `curly'catch` are shown as a
`try` and a `catch` clause.

The result of an action that is taken with `?` has a name in the translation,
`curly'b1`, `curly'b2` and so on, and a statement of its own in front of the
statement of the source. A message about the action or about its result is
reported at the action, `readFile(p)` in `readFile(p)?`; the items of the
context that quote the added statement are left out, and where the name
stands in the text of a message it is shown as the result of a `?`. An entry of an `export { ... }` list that GHC does not accept
is reported at the entry.

### Patterns that are not matched

A `match` that leaves a form out compiles, and GHC warns with
`-Wincomplete-patterns`, which `-Wall` turns on. The warning names the
patterns that are missing. They are shown in curly notation, and the item
speaks of the `match`, where GHC has `In a case alternative` (and `In a \case
alternative` for a `match` without a value):

```text
src/Shapes.curly:5:35: warning: [GHC-62161] [-Wincomplete-patterns]
    Pattern match(es) are non-exhaustive
    In a `match`:
        Patterns of type ‘Maybe<Shape>’ not matched:
            Nothing
            Just(Rect(_, _))
            Just(Tri(_, _, _))
```

GHC wrote `Just (Rect _ _)` and `Just (Tri _ _ _)`. A constructor is applied
with parentheses, also one that was declared with fields; `(_:_)` and
`(_:_:_)` are `[_, ..._]` and `[_, _, ..._]`; a constructor that is an
operator stays between its operands; tuples, literals and `[]` look the same.
The other forms of the warning are treated alike: `In a pattern binding` for
a `let` and `In a lambda abstraction` keep their words, and so does `In an
equation for ‘f’` for the parameters of a function, whose patterns GHC puts
side by side, `Nothing _`, and which are separated by commas as in the
parameter list, `Nothing, _`. A remark such as `p where p is not one of {0,
1}` and the `...` that ends a long list stay as they are.

As with the types, a pattern is rewritten only if curly translates the
result back to the tokens GHC printed, parentheses aside. If one pattern of a
list fails that test, the whole list stays in Haskell notation.

### Switching the rewriting off

`curly diag --raw-messages`, `curly-lsp --raw-messages` and the editor setting
`curly.build.rawMessages` show the messages as GHC wrote them. A plain `cabal
build` always does.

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
  synonyms and families, classes and instances with their methods, derived
  instances, foreign imports.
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
- `textDocument/completion`: the names the syntax tree has. These are the
  local names in scope at the cursor (parameters, `let` and `var` bindings,
  the variables of the patterns of the enclosing `match` arms, loop and
  generator variables, the parameters of lambdas and trailing blocks, local
  `fn`s), the declarations of the module with its constructors, fields and
  methods, the names its imports list and their `as` aliases, and the
  keywords that can start a declaration or a statement there (`yield` only
  in the body of a loop whose list is used; `catch` and `finally` behind the
  `}` of the block of a `try` or of a `catch` clause, on its line). The
  exception a `catch` clause names is a local name in its block. A name bound
  further down is not offered, a name bound twice is offered once. The
  place decides the kind: types behind a `:`, in a type argument and in a
  `where` constraint, constructors in a pattern, fields behind the dot of a
  record or of the result of an action (`load(p)?.`), nothing in a comment, in the text of a string or where a new name
  is being written. It works in a file with syntax errors: the cursor
  usually is in one. It does not know what an import without a list brings
  into scope, nor the Prelude; that takes
  haskell-language-server (below).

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
- The [`curly.toml`](#curlytoml) of a file is applied. If there is a mistake
  in it, the server goes on as if there were none; `curly check` shows the
  mistake.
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
  `package> ` that `stack build` puts in front of every line is removed; the
  reading of such output is tested on lines that stack 3.11.1 printed, but
  the language server itself has not been run with `stack build` as its
  command.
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
first and the last may be repeated). The server announces hover,
definitions, references and the resolving of completion items in its answer
to `initialize`, so switch the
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
- **Completion** of everything in scope, also qualified names (`M.ins`),
  the modules that can be imported and the names for an import list, with
  the type and the documentation of an item when the editor asks for them.
  The names curly knows itself come first, the local ones in front. An item
  inserts its name and nothing else. It works while you type, when the text
  does not translate; see below for how.

The outline (`textDocument/documentSymbol`) stays curly's own. It needs no
compiler, works in a file with syntax errors and before HLS has loaded the
project, knows a `fn` with its local definitions as one symbol, and its
ranges are those of the curly text; the outline of HLS is made from the
Haskell, has none of that, and adds nothing.

How it works, as far as it explains the limits:

- The Haskell given to HLS is the output of `curly build` without its `LINE`
  and `COLUMN` pragmas, under the name of the generated file. HLS looks at
  the text of a document as well as at what GHC says about it, and with the
  pragmas the two would disagree.
- The server keeps a table of which token of that text stands for which token
  of the curly text. With it every position is converted, in both directions:
  those of requests and answers, and those inside messages
  (`Shape.hs:7:21`), where the file name is replaced as well.
- All curly modules of the project are opened in HLS, not just those open in
  the editor, with the text of the files; those of the editor follow every
  change. The project is looked at again when a document is opened, saved or
  closed and when a build of the server ends.
- A text with syntax errors is not translated. HLS keeps the last
  translation, its diagnostics stay on the lines that did not change, and
  curly's own diagnostics say what is wrong.
- Completion in such a text, which is most of the texts completion is asked
  in, goes by what HLS does: it takes the word in front of the cursor from
  the text and the names from the last module it could compile. So the
  server gives HLS the last translation with one line replaced by the word
  that is being typed (a qualifier included), asks for the completion at
  the end of that word, and gives HLS the translation back when the answer
  is there. The line is one inside a declaration of the right kind, a
  function for an expression, a type signature for a type, an import for a
  module name, because HLS chooses between values, types and modules by the
  declaration the cursor is in. The first line of that text asks for a
  language extension that does not exist; HLS then does not compile the
  text and says one thing about it, which the server recognises and does
  not show. One such question is under way at a time: a new request or a
  change of the document answers the one before with curly's names and
  takes it back. On the example below it took 25 to 35 milliseconds.

What is not there:

- **No rename, no code actions, no formatting through HLS**, and no other
  request that returns an edit: an edit of HLS is an edit of the generated
  file. Such requests are answered with "method not found", HLS is told that its
  client applies no edits, and the import that HLS would add with a
  completion item is dropped. Formatting is `curly fmt`, as before.
- hlint and stan are switched off in HLS (they would judge the style of
  generated code). Settings for HLS itself can be given as the member
  `haskell` of the settings object, next to `curly`; they are passed on.
- Completion while the text does not translate has the names HLS knew when
  the text last translated. A declaration or an import written since then
  is known to curly (the declaration, and the names an import lists) but
  not to HLS: after `import Data.Map as M`, `M.` offers nothing until the
  text has translated once. A document that never translated since it was
  opened has curly's names only.
- Local names have no types in the list: they are curly's, and HLS does not
  see the function that is being written.
- Behind the dot of a record the type of the record is not used. The fields
  of the module and the names HLS has for the word are offered; with
  nothing typed behind the dot only the fields of the module are, so a
  field of a type from another module needs its first letter.
- In an import list HLS is asked for every name with that start, and the
  list is narrowed to the module of the import where HLS says which module
  a name is from; a module that only re-exports its names gets them all.
- HLS answers with 40 items at most and marks the list incomplete, so the
  editor asks again at the next key. Behind `import Data.` that is 40 of
  many modules.
- The kinds of place are those of curly's syntax tree. Where the tree of a
  broken text is too far from the text (a cursor behind several unclosed
  constructs of different declarations) the place is taken to be an
  expression.
- A position between two tokens, on punctuation that the translation
  removes, is only roughly the same place for HLS. Hover and definitions on
  names, operators and literals are exact.
- Go to definition for a name from another package does what HLS does
  without the proxy: usually nothing. Locations in ordinary Haskell modules
  of the project are passed on as they are.
- HLS is not told about files that change on disk. After a change of the
  cabal file (a new dependency, a new module) restart the language server.
- Tried with HLS 2.14.0.0, GHC 9.12.4 and cabal-install 3.14.2: on a project
  with one package, and on a `cabal.project` with two packages where a curly
  module of the program imports a curly module of the library, with the
  workspace folder at the `cabal.project`, each package translated by its
  own `curly build`, both without a `hie.yaml` and with one that names the
  two components for a cabal cradle (`path: "lib/gen"`, `component:
  "lib:words"`). Type errors in either package, hover, completion,
  definitions and references from one package into the other work in both.
  stack, and a `hie.yaml` with another kind of cradle, have not been tried.
- A place that only the translation has is not among the answers: the
  export list of the module header, which HLS counts among the references
  of an exported name, is left out, and a name and the signature the
  translation writes for it are one place.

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
board with a cold cache: the first hover was answered 6 seconds after the
file was opened; after that a hover, a definition and the references took
about 5 milliseconds each, the first completion a quarter of a second and
the later ones 20 to 35 milliseconds, in a text that translates or not, and
a type error was there some 30 milliseconds after the change that caused it.

[editors/README.md](../editors/README.md) has the setup for Neovim, a VS Code
extension with a syntax highlighting grammar, a tree-sitter grammar for
highlighting and folds in Neovim, and notes for other editors.

## `curly-tools to-hs`

`curly-tools to-hs FILE.curly` prints the Haskell that `curly build` would
generate for one file, position pragmas included, on standard output. That
text is for GHC.

`curly-tools to-hs --pretty FILE.curly` prints the translation for a reader
instead: without position pragmas, and with layout in place of the braces
and semicolons. From

```curly
module Main

import Data.List { sort }

data Shape { Circle { radius: Double }, Square { side: Double } }

/// The area.
fn area(s: Shape): Double = match (s) {
  Circle { radius } -> pi * radius * radius
  Square { side } -> side * side
}

export let main: IO<Unit> = do {
  let xs = sort(map(area, [Circle { radius = 1 }, Square { side = 2 }]))
  if (not(null(xs))) { print(xs) }
  putStrLn(if (length(xs) > 1) "several" else "one")
}
```

it makes this (the `LANGUAGE` pragma is shortened here):

```haskell
{-# LANGUAGE GHC2021, LambdaCase, ... #-}
{-# OPTIONS_GHC -Wincomplete-uni-patterns #-}
module Main (Main.main) where

import qualified Control.Applicative as Curly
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
  if (not (null xs)) then do
      print xs
    else Curly.pure ()
  putStrLn (if (length xs > 1) then "several" else "one")
```

It is the emitter's output rewritten token by token, not a pretty-printed
syntax tree: the tokens are those of the plain translation, so the
parentheses the emitter writes to be safe are still there, and so are the
line breaks inside a declaration, with the exceptions below.

A loop, a `var`, an assignment and a statement that leaves (`return`,
`break`, `continue`) have no counterpart in Haskell, and `--pretty` shows
what they are translated to, with the same tokens as the plain translation:

```curly
fn total(xs: [Int]): Int {
  var sum = 0
  for (let x in xs) {
    if (x < 0) { continue }
    if (x > 100) { break }
    sum = sum + x
  }
  sum
}
```

```haskell
total :: [Int] -> Int
total xs = (case 0 of
    !sum -> curly'join (curly'var sum (\ !sum -> sum))
      (\curly'k1 -> curly'for xs
        (\x curly'next2 -> curly'var sum (\ !sum -> if (x < 0)
            then curly'next2 sum
            else if (x > 100)
            then curly'k1 sum
            else case curly'set sum (sum + x) of
              !sum -> curly'next2 sum))
        (\ !sum -> curly'k1 sum) sum))

-- ---------------------------------------------------------------------------
-- Helper functions

-- What `for`, `while`, `var`, assignments and statements that leave are
-- translated to.  A variable is a new binding of the same name every time
-- it is assigned to; what follows a statement that can leave is a function
-- (curly'k...), and so is the next round of a loop (curly'next...).
curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r
curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's
{-# INLINE curly'for #-}

curly'join :: k -> (k -> r) -> r
curly'join curly'k curly'f = curly'f curly'k
{-# INLINE curly'join #-}
```

- A variable is `case e of !sum -> ...`, and an assignment the same with
  `curly'set sum e`: a binding that replaces the one before it. The `!` is
  what makes the assignment strict. The `!` of `\ !sum ->` is the emitter's
  too; it is never the first to evaluate the variable, and it is printed
  because the text has to be the program that `curly build` compiles.
- The lines of such a translation are not those of the statements it was
  made from. A line goes on behind `case`, `if`, `then` and `else`, behind
  the variable of an assignment and behind `!x ->`; a function that stands for the rest of a
  block or for a round of a loop starts a line, and so do the arguments
  behind it; `then` and `else` start a line when the conditional has a block
  in it, is long, or is part of an `else if` chain.
- The functions the translation uses (`curly'for`, `curly'while`,
  `curly'join`, `curly'set`, `curly'var`, `curly'yield`, `curly'collect`;
  only those the module needs) stand at the end, each with its signature,
  its equation and its pragma on lines of their own, under a comment that
  says what they are. A line and the title `Helper functions` divide them
  from the module. Those of a `try`, `curly'try` and `curly'catch`, have
  a comment of their own.
- A `try` keeps the order of the source: `curly'try (Curly.fmap Curly.Right
  (block) `curly'catch` (\(e :: T) -> Curly.Just (clause)))`, and behind it
  `` `Curly.finally` (block) ``. Where a `return`, `break` or `continue` can
  leave it, or statements follow it, its value is the action that goes on,
  and `Curly.join` in front of it runs that action.
- A loop whose list is used starts with `case [] of !curly'acc1 -> ...`:
  the list is a variable of the rounds, with a number of its own for every
  such loop of the file. `yield e` is `case curly'yield curly'acc1 (e) of
  !curly'acc1 -> ...`, which puts the value in front, and the end of the
  loop is `curly'collect curly'acc1`, which turns the list round.
- The result of an action taken with `?` is `curly'b1 <- action` on a line
  of its own in front of the statement that uses `curly'b1`.
- Nothing is rewritten into another expression: a `for` that could be a
  `foldl'` is still the `curly'for` of the plain translation. The text is
  the same program token for token, which is what the check below relies on.

- Before the text is printed, GHC's parser reads it and the plain
  translation, and the two syntax trees are compared. Only a text that passes
  is printed with layout. Otherwise the braces and semicolons stay, only the
  position pragmas go, and a note on standard error says why; the exit code
  is still 0. The test-suite prints every program of
  `curly/test/compile/programs` and every code block of the tutorial this
  way: all of them come out with layout, compile with `-Wall -Werror`, and
  the programs print what they print from the plain translation.
- An empty block keeps its braces (`case (x) of {}`).
- Positions are gone: an error GHC reports for this text does not point into
  the curly file. Do not build from it.
- `curly-tools` runs with a heap limit of 1 GB, which a file of several
  thousand lines stays far below. Where the limit is reached the runtime
  says so and the command fails; `+RTS -M4g -RTS` at the end of the command
  line raises it.

`--ormolu[=PROGRAM]` does the same and then sends the text through the
Haskell formatter [ormolu](https://github.com/tweag/ormolu), or through
`PROGRAM`, which has to read standard input and write standard output. The
formatter is not part of curly and has to be installed.
