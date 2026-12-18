# shapes-custom: translation by a custom `Setup.hs`

The modules under `src/` are `.curly` files, and there is no generated
directory to keep up to date: `Setup.hs` registers curly as the preprocessor
for the suffix `.curly`, so `cabal build` translates a module into the build
directory before it compiles it.

    cabal run shapes-custom

`curly.toml` turns on `overloaded-strings`, so string literals can be `Text`;
the package then depends on `text`.

To use it in a package of your own, copy `Setup.hs` and take four things from
`shapes-custom.cabal`: `build-type: Custom`, the `custom-setup` stanza, the
`.curly` files under `extra-source-files`, and every curly module listed
under `other-modules` (or `exposed-modules`) and again under
`autogen-modules`. Options for curly go into `curlyOptions` in `Setup.hs`.

## Requirements

- `curly` on the `PATH` of `cabal`.
- Any cabal-install that builds `build-type: Custom` packages. `Setup.hs` was
  built with the Cabal library 3.8.1 (GHC 9.4.8), 3.10.3 (GHC 9.6.6) and
  3.14.2 (GHC 9.12.4), with cabal-install 3.12.1 and 3.14.2.
- Or stack: with the `stack.yaml` here, `stack build` and
  `stack exec shapes-custom` work, a changed `.curly` file is translated
  again, and the errors of curly and of GHC name the `.curly` file (tried
  with stack 3.11.1, the snapshot lts-22.43 and GHC 9.6.6).

## What is rebuilt when

- After a change to a `.curly` file, `cabal build` translates that file again
  and GHC compiles what depends on it. This works because the files are
  listed in `extra-source-files`; cabal does not look at a suffix it does not
  know.
- A module whose translation is newer than its source is not translated
  again. Installing another version of curly, or changing `curlyOptions`,
  therefore changes nothing until the source changes or `dist-newstyle` is
  removed.
- In GHCi (`cabal repl`) the translation happens once, when the session
  starts. `:reload` after editing a `.curly` file compiles the old
  translation again; leave the session and start it again.

## Limits

- The file `main-is` names has to exist, so the entry point is a Haskell file
  (`app/Main.hs`, four lines here).
- `autogen-modules` is used against its purpose. Without it `cabal sdist`
  fails with "Could not find module ... with any suffix", because it looks
  for the sources of the modules with its own list of suffixes.
- The source distribution has the `.curly` files and no Haskell for them:
  whoever builds it needs curly. A package that is meant for Hackage is
  better served by the generated directory of `curly build`.
- GHC's errors point into the `.curly` files, but an editor with HLS cannot
  open the translated modules, which only exist below `dist-newstyle`.
- `build-type: Custom` is on its way out of cabal: such a package is built as
  a whole and not component by component, and newer features of cabal-install
  do not apply to it. [cabal-hooks](../cabal-hooks) is the same idea with the
  interface that replaces it.
