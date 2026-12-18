# wordfreq: the generated-directory workflow

The sources are the `.curly` files under `src/`. `curly build` translates
them to `gen/*.hs`, and cabal builds an ordinary Haskell package from `gen/`.

    curly build          # src/**/*.curly -> gen/**/*.hs, gen/.curly-manifest
    cabal run wordfreq

With stack, `stack.yaml` is all it takes: `curly build`, then `stack build`
and `stack exec wordfreq` (tried with stack 3.11.1 and GHC 9.6.6).

`curly.toml` turns on `overloaded-strings`, so string literals can be `Text`;
the package then depends on `text`.

GHC reports errors at the lines and columns of the `.curly` files. `gen/` goes
stale silently when a `.curly` file changes and `curly build` is not run
again; `curly build --check` (for CI) fails when that is the case.
