# shapes-hooks: translation by pre-build rules

The modules under `src/` are `.curly` files, and there is no generated
directory to keep up to date: the package has `build-type: Hooks`, and
`SetupHooks.hs` gives cabal a rule for every curly module, which translates
it into the build directory before the component is compiled.

    cabal run shapes-hooks

`curly.toml` turns on `overloaded-strings`, so string literals can be `Text`;
the package then depends on `text`.

To use it in a package of your own, copy `SetupHooks.hs` and take four things
from `shapes-hooks.cabal`: `build-type: Hooks` (with `cabal-version: 3.14`),
the `custom-setup` stanza, the `.curly` files under `extra-source-files`, and
every curly module listed under `other-modules` (or `exposed-modules`) and
again under `autogen-modules`. Options for curly go into `curlyOptions` in
`SetupHooks.hs`.

## Requirements

- `curly` on the `PATH` of `cabal`.
- cabal-install 3.14 or later; an older one stops at `cabal-version: 3.14`.
- The Cabal library 3.14 and the package `Cabal-hooks` 3.14 for the setup
  program. GHC 9.12 comes with that Cabal; `Cabal-hooks` comes with no
  compiler, and cabal fetches it from Hackage on the first build (one small
  module). With an older GHC cabal would have to build the Cabal library as
  well; that has not been tried.

This was built with cabal-install 3.14.2, GHC 9.12.4 and Cabal-hooks 3.14,
and with nothing else: the bounds in `setup-depends` say so. The interface is
young, and `SetupHooks.hs` may need changes for a later Cabal.

## What is rebuilt when

- After a change to a `.curly` file, `cabal build` runs the rules and GHC
  compiles the module and what depends on it. This works because the files
  are listed in `extra-source-files`; the dependencies of the rules alone do
  not make cabal start a build.
- Whenever cabal builds the package, for whatever reason, every curly module
  is translated again, changed or not. GHC compiles only the modules whose
  translation came out different. So another version of curly, or other
  `curlyOptions`, take effect at the next build that has a reason to run;
  installing a new curly is not such a reason by itself.
- In GHCi (`cabal repl`) the translation happens once, when the session
  starts. `:reload` after editing a `.curly` file compiles the old
  translation again; leave the session and start it again.

## Limits

- A module that is not named under `autogen-modules` gets no rule, and cabal
  stops with "can't find source for ...".
- The file `main-is` names has to exist, so the entry point is a Haskell file
  (`app/Main.hs`, four lines here).
- The source distribution has the `.curly` files and no Haskell for them:
  whoever builds it needs curly, cabal-install 3.14 and `Cabal-hooks`. A
  package that is meant for Hackage is better served by the generated
  directory of `curly build`.
- GHC's errors point into the `.curly` files, but an editor with HLS cannot
  open the translated modules, which only exist below `dist-newstyle`.
- stack does not build `build-type: Hooks` packages: stack 3.11.1 with GHC
  9.12.4 and `Cabal-hooks` as an extra dependency builds `Cabal-hooks` and
  then stops with "No Setup.hs or Setup.lhs file found" (S-3118). With a
  snapshot for GHC 9.6.6 it does not get that far, because the snapshot has
  Cabal 3.10. It does build `build-type: Custom` ones; see
  [cabal-custom](../cabal-custom).
