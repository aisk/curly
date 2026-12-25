#!/usr/bin/env bash
# Builds the static site into dist/. Needs GHC's WebAssembly backend 9.12 from
# https://github.com/haskell-wasm/ghc-wasm-meta on the PATH.
set -euo pipefail
cd "$(dirname "$0")"

wasm32-wasi-cabal build exe:curly-web
wasm="$(wasm32-wasi-cabal list-bin exe:curly-web)"

rm -rf dist
mkdir dist
"$(wasm32-wasi-ghc --print-libdir)/post-link.mjs" -i "$wasm" -o dist/jsffi.js
wasm-opt -Oz --strip-debug "$wasm" -o dist/curly.wasm
cp index.html dist/
