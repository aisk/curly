# curly-core

The library behind the `curly` tools: lexer, parser, emitter, invariant
checker and lint. It depends on GHC's boot libraries only.

| Module | Role |
|---|---|
| `Curly.Position` | positions and spans |
| `Curly.Diagnostic` | diagnostics and their rendering |
| `Curly.Token` | tokens, trivia, whitespace flags |
| `Curly.Lexer` | lexer with bracket stack, marks and automatic semicolons |
| `Curly.Cst` | lossless syntax tree |
| `Curly.Parser.Monad` | parser state, tree building, error recovery |
| `Curly.Parser` | recursive descent parser, targeted messages, post-parse checks |
| `Curly.Syntax` | typed view of the tree |
| `Curly.Emit`, `Curly.Emit.*` | translation to Haskell source text |
| `Curly.HsLex` | lexer for the subset of Haskell the emitter and the checker need |
| `Curly.ToHs.Pretty` | the emitter's output as Haskell with layout, for readers |
| `Curly.Check` | checker of the emission invariants (E1–E11, see [docs/tooling.md](../docs/tooling.md)) |
| `Curly.Lint` | lint: rules L1–L8, L10, L13–L16 and the line break rules |
| `Curly.Ghc.Output` | parser for the diagnostics in the output of a build with GHC (text and JSON) |
| `Curly.Ghc.Locate` | which file a path in that output means |
| `Curly.Ghc.Hint` | hints in curly's terms for diagnostics of GHC |
| `Curly.Json` | a small JSON value type with parser and printer |

Entry points: `Curly.Parser.parseModule :: Text -> ParseResult` and
`Curly.Emit.emitSource`. Both the token stream and the tree reproduce the
source exactly, also for inputs with errors. The modules are an internal API
and may change between versions.

The `fast` test-suite has to run from this directory (cabal does that). It
reads the example files under `test/data`, the golden files under
`test/golden`, and the code blocks of `../docs/language.md` and
`../docs/tooling.md`. Run it with `--test-options=--accept` to rewrite the
golden files after an intended change.
