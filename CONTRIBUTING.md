# Working on curly

GHC 9.6.6 and cabal 3.12 are the main tested toolchain. curly-tools and the
`compile` suite use the `ghc` library and build with GHC 9.6 only; with
another compiler `cabal build all` leaves them out.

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
    docs/         tutorial, language guide, tooling guide, design decisions
                  and roadmap
