# curly-web

The playground at <https://aisk.github.io/curly/>: curly on the left, the
Haskell it stands for on the right. Everything runs in the browser.

- `app/Main.hs` exports `curly-core` to JavaScript as one function. It builds
  with GHC's WebAssembly backend only, so it is not part of the
  `cabal.project` of the repository.
- `index.html` is the whole page. It has no build step; Preact, htm and
  CodeMirror come from esm.sh, with the versions pinned in the import map.

To build it, install the 9.12 flavour of
[ghc-wasm-meta](https://github.com/haskell-wasm/ghc-wasm-meta) (several
gigabytes), then

    source ~/.ghc-wasm/env
    curly-web/build.sh
    python3 -m http.server -d curly-web/dist

After a change to `index.html` alone it is enough to copy it to `dist/`.

    node curly-web/test/compare.mjs "$(cabal list-bin curly-tools:exe:curly-tools)"

checks that the module writes what `curly-tools to-hs --pretty` writes, for
every `.curly` file of the repository, and that the examples of the page
translate without a finding. The page does not compare its output with GHC's
parser as `curly-tools` does; this test takes the place of that.
