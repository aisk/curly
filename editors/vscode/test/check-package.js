// Checks what `npm run package` puts into the .vsix, without an editor:
//
//   npm install
//   node test/check-package.js
//
// The files are those `vsce ls` lists.  extension.js is then loaded with the
// real vscode-languageclient, and every module it pulls in has to be one of
// the listed files: a dependency that is missing from the package fails here
// and not in the editor.  Only the module `vscode`, which the editor
// provides, is replaced by a stand-in, so nothing here shows that the
// extension works in VS Code.

'use strict';

const { execFileSync } = require('child_process');
const path = require('path');
const Module = require('module');

const root = path.resolve(__dirname, '..');
let failures = 0;
function check(ok, what) {
  if (!ok) { failures++; console.log('FAILED: ' + what); }
}

const vsce = path.join(root, 'node_modules', '.bin', 'vsce');
const packaged = new Set(execFileSync(vsce, ['ls'], { cwd: root, encoding: 'utf8' })
  .split('\n').map(l => l.trim()).filter(Boolean).map(f => f.split('/').join(path.sep)));
console.log(packaged.size + ' files in the package');

const pkg = require(path.join(root, 'package.json'));
const wanted = [
  'package.json', 'README.md', pkg.main, 'language-configuration.json', 'syntaxes/curly.tmLanguage.json',
  'node_modules/vscode-languageclient/node.js',
  'node_modules/vscode-languageclient/package.json',
];
for (const f of wanted) check(packaged.has(path.normalize(f)), f + ' is in the package');
for (const f of packaged) {
  check(!/^test[\\/]/.test(f) && !/\.vsix$/.test(f), f + ' does not belong in the package');
  check(!/^node_modules[\\/](@vscode[\\/]vsce|\.bin)[\\/]/.test(f), 'development dependency in the package: ' + f);
}
check(typeof pkg.publisher === 'string' && pkg.publisher.length > 0, 'package.json has a publisher');

// A stand-in for the editor: whatever is asked of it exists, as a class that
// can be extended, constructed and called.
function standIn() {
  const target = class {};
  return new Proxy(target, {
    get(t, k) {
      if (k === 'prototype' || typeof k === 'symbol' || k in t) return t[k];
      if (k === 'then') return undefined;
      return (t[k] = standIn());
    },
    apply() { return { dispose() {} }; },
  });
}
const vscode = standIn();
vscode.version = pkg.engines.vscode.replace(/^[^0-9]*/, '');
vscode.EventEmitter = class { constructor() { this.event = () => ({ dispose() {} }); } fire() {} dispose() {} };
vscode.workspace.getConfiguration = () => ({ get: () => undefined });

const load = Module._load;
let loaded = 0;
Module._load = function (request, parent) {
  if (request === 'vscode') return vscode;
  const file = Module._resolveFilename(request, parent);
  if (path.isAbsolute(file)) {
    const relative = path.relative(root, file);
    loaded++;
    check(!relative.startsWith('..') && packaged.has(relative), 'module outside the package: ' + request + ' (' + relative + ')');
  }
  return load.apply(this, arguments);
};
try {
  const extension = require(path.join(root, pkg.main));
  check(typeof extension.activate === 'function' && typeof extension.deactivate === 'function',
    'extension.js exports activate and deactivate');
  const { LanguageClient } = require('vscode-languageclient/node');
  const client = new LanguageClient('curly', 'curly', { command: 'curly-lsp', args: [] },
    { documentSelector: [{ scheme: 'file', language: 'curly' }] });
  check(client instanceof LanguageClient, 'the language client can be constructed');
  const needs = require('vscode-languageclient/package.json').engines.vscode;
  check(pkg.engines.vscode === needs, 'engines.vscode is what vscode-languageclient asks for (' + needs + ')');
} catch (e) {
  check(false, 'loading extension.js: ' + e.message.split('\n')[0]);
} finally {
  Module._load = load;
}
console.log(loaded + ' modules loaded for extension.js and the client');

console.log(failures === 0 ? 'all checks passed' : failures + ' check(s) failed');
process.exit(failures === 0 ? 0 : 1);
