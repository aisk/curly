#!/usr/bin/env node
// Parses the curly sources of this repository with the generated parser and
// fails if a tree has an ERROR or a MISSING node.
//
// The sources are the tracked `.curly` files and the ```curly blocks of
// docs/language.md and docs/tutorial/en.md.  Some of them are wrong on
// purpose, so `curly check --lint=off` decides: what it rejects is left out
// and listed.
//
//   node test/check-repo.js            needs `curly` on the PATH, or CURLY=path/to/curly
//   node test/check-repo.js --verbose  prints every file
//
// Run `npx tree-sitter generate --abi=14` first if grammar.js has changed.

'use strict';

const { execFileSync, spawnSync } = require('child_process');
const fs = require('fs');
const os = require('os');
const path = require('path');

const grammarDir = path.resolve(__dirname, '..');
const repo = path.resolve(grammarDir, '..', '..');
const curly = process.env.CURLY || 'curly';
const verbose = process.argv.includes('--verbose');

const cli = path.join(grammarDir, 'node_modules', '.bin', 'tree-sitter');
if (!fs.existsSync(cli)) {
  console.error('tree-sitter is not installed: run `npm install` in ' + grammarDir);
  process.exit(2);
}

// What the real parser says.
function accepted(file) {
  const r = spawnSync(curly, ['check', '--lint=off', file], { encoding: 'utf8' });
  if (r.error) {
    console.error(`cannot run ${curly}: ${r.error.message} (set CURLY to the program)`);
    process.exit(2);
  }
  return r.status === 0;
}

// The number of ERROR and MISSING nodes of the tree.
function problems(file) {
  const r = spawnSync(cli, ['parse', file], { cwd: grammarDir, encoding: 'utf8', maxBuffer: 1 << 28 });
  if (r.error) throw r.error;
  const found = r.stdout.match(/\((ERROR|MISSING)\b[^\n]*/g) || [];
  if (found.length === 0 && r.status !== 0 && !/^\(source_file/.test(r.stdout)) {
    return [`tree-sitter parse failed: ${r.stderr.trim()}`];
  }
  return found;
}

function check(title, files, name) {
  let clean = 0;
  const rejected = [];
  const failed = [];
  for (const file of files) {
    if (!accepted(file)) {
      rejected.push(name(file));
      continue;
    }
    const found = problems(file);
    if (found.length === 0) {
      clean++;
      if (verbose) console.log(`  ok    ${name(file)}`);
    } else {
      failed.push(name(file));
      console.log(`  FAIL  ${name(file)}: ${found.length} node(s), first ${found[0]}`);
    }
  }
  const tried = files.length - rejected.length;
  console.log(`${title}: ${clean} of ${tried} parse without ERROR or MISSING nodes` +
    ` (${files.length} in all, ${rejected.length} rejected by curly check and left out)`);
  for (const r of rejected) console.log(`  left out: ${r}`);
  return failed.length;
}

// The tracked sources.
const tracked = execFileSync('git', ['ls-files', '-z', '--', '*.curly'], { cwd: repo, encoding: 'utf8' })
  .split('\0').filter(Boolean).map(f => path.join(repo, f));

// The blocks of the language reference and of the tutorial, one file each.
// The translations of the tutorial have the same blocks, which the
// test-suite `fast` of curly-core checks.
const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'curly-blocks-'));
const documents = ['docs/language.md', 'docs/tutorial/en.md'];
function blocksOf(doc, index) {
  const blocks = [];
  const lines = fs.readFileSync(path.join(repo, doc), 'utf8').split('\n');
  for (let i = 0; i < lines.length; i++) {
    if (!/^```curly\s*$/.test(lines[i])) continue;
    let j = i + 1;
    while (j < lines.length && !/^```\s*$/.test(lines[j])) j++;
    const file = path.join(tmp, `doc-${index}-line-${i + 2}.curly`);
    fs.writeFileSync(file, lines.slice(i + 1, j).join('\n') + '\n');
    blocks.push(file);
    i = j;
  }
  return blocks;
}

let failures = 0;
try {
  failures += check('tracked .curly files', tracked, f => path.relative(repo, f));
  documents.forEach((doc, index) => {
    failures += check(`curly blocks of ${doc}`, blocksOf(doc, index),
      f => `${doc}, block at line ` + path.basename(f).replace(/^doc-\d+-line-|\D/g, ''));
  });
} finally {
  fs.rmSync(tmp, { recursive: true, force: true });
}
process.exit(failures === 0 ? 0 : 1);
