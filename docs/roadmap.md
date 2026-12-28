# Roadmap

What could come next, without dates or promises. Reasons for what was decided
against are in [decisions.md](decisions.md).

## Before a release

- Choose a license. The packages do not name one yet.
- Publish the packages on Hackage.
- Run the VS Code extension in a real VS Code and publish it. So far only its
  parts have been checked.

## To be tested

- GHC 9.8 and 9.10. The tests run with 9.4.8, 9.6.6 and 9.12.4.
- Windows and macOS.
- `curly-lsp` with `stack build` as its build command, and the
  haskell-language-server proxy in a stack project.

## Improvements

- Build `curly-tools` with GHC versions other than 9.6.
- Show more of GHC's messages in curly notation, such as types that run over
  several lines.
- A hint in `curly diag` for string literals that are ambiguous with
  `overloaded-strings`.
- Record fields by type in completion behind a dot.

## Ideas

Nothing here is decided.

- A small library of curly's own, as an ordinary package that a project can
  depend on or not, mainly to make `Text` more convenient. Not a Prelude, and
  nothing the translation would need.
- `try` for monads other than `IO`, with the exception library chosen in
  `curly.toml`.
