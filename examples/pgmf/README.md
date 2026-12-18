# hello-pgmf: the preprocessor workflow

`app/Main.hs` contains curly source. Its first line,

    {-# OPTIONS_GHC -F -pgmF curly #-}

makes GHC run `curly` on the file before compiling it, so there is no
generated directory and nothing that can go stale. `curly` has to be on the
`PATH`:

    cabal run hello-pgmf

With stack, `stack.yaml` is all it takes: `stack build` and
`stack exec hello-pgmf`, with `curly` on the `PATH` of stack (tried with
stack 3.11.1 and GHC 9.6.6).

`curly.toml` turns on `overloaded-strings`, so string literals can be `Text`;
the package then depends on `text`.

Limits: no curly comment before the `OPTIONS_GHC` line, and every
environment that compiles the package needs `curly`.
