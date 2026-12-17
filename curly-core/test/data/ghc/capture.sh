#!/bin/sh
# Regenerates out/: the output of GHC 9.4.8, 9.6.6 and 9.12.4 for the files
# in src/ and in text/src/ (a project with overloaded strings), and of cabal
# for the two packages in multi/.  Needs `curly`,
# `cabal` and the three compilers (ghc-9.4.8, ...) on the PATH.  Run it in
# this directory.  The work is done in a temporary directory whose path is
# replaced by /work in what is kept.
set -eu
here=$(pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cp -r src text multi "$work"/
cd "$work"
curly build -q 2>/dev/null || true
(cd text && curly build -q 2>/dev/null) || true
rm -rf "$here/out"
mkdir "$here/out"
for v in 9.4.8 9.6.6 9.12.4; do
  for f in gen/*.hs; do
    m=$(basename "$f" .hs)
    ghc-$v -fno-code -Wall -igen "$f" > "$here/out/$m.$v.txt" 2>&1 || true
  done
  for f in text/gen/*.hs; do
    m=$(basename "$f" .hs)
    (cd text && ghc-$v -fno-code -Wall -igen "gen/$m.hs" > "$here/out/$m.$v.txt" 2>&1) || true
  done
  ghc-$v -fno-code -Wall -ferror-spans -igen gen/Tabs.hs gen/Warn.hs > "$here/out/spans.$v.txt" 2>&1 || true
  ghc-$v -fno-code -Wall -Werror -igen gen/Warn.hs > "$here/out/werror.$v.txt" 2>&1 || true
done
ghc-9.12.4 -fno-code -Wall -fdiagnostics-as-json -igen gen/Tabs.hs gen/Warn.hs gen/Ext.hs > "$here/out/json.9.12.4.txt" 2>&1 || true
cd multi
(cd pkg-a && curly build -q)
(cd pkg-b && curly build -q)
for v in 9.6.6 9.12.4; do
  rm -rf dist-newstyle
  cabal build all --offline -w ghc-$v 2>&1 | sed "s|$work|/work|g" > "$here/out/cabal.$v.txt" || true
  rm -rf dist-newstyle
  cabal build all --offline -j1 --keep-going -w ghc-$v 2>&1 | sed "s|$work|/work|g" > "$here/out/cabal-j1.$v.txt" || true
done
