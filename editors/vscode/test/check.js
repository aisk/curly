// Checks of what can be checked without an editor:
//
//   node test/check.js [FILE.curly ...]
//
// * the JSON files are well-formed and refer to files that exist;
// * the regular expressions of the grammar compile, and the grammar gives
//   the tokens of test/sample.curly the scopes listed below;
// * the grammar gets through every file named on the command line, and
//   leaves no comment or string open at its end;
// * extension.js starts the client with the expected options, with the
//   `vscode` modules replaced by stand-ins.
//
// The tokenizer below implements the part of the TextMate rules the grammar
// uses (match, begin/end with a back-reference to the opening, nested
// patterns, includes of the repository), with the regular expressions of
// JavaScript and not with those of the editor.  The grammar keeps to
// syntax both engines understand.  This is not the editor's tokenizer.

'use strict';
const fs = require('fs');
const path = require('path');
const Module = require('module');

const root = path.join(__dirname, '..');
let failures = 0;
function check(ok, what) {
  if (!ok) { failures++; console.log('FAILED: ' + what); }
}
function readJson(name) {
  try { return JSON.parse(fs.readFileSync(path.join(root, name), 'utf8')); }
  catch (e) { check(false, name + ': ' + e.message); return {}; }
}

// --- the JSON files ---------------------------------------------------------

const pkg = readJson('package.json');
const languageConfiguration = readJson('language-configuration.json');
const grammar = readJson('syntaxes/curly.tmLanguage.json');

check(fs.existsSync(path.join(root, pkg.main || 'missing')), 'package.json: main exists');
for (const l of (pkg.contributes || {}).languages || [])
  check(fs.existsSync(path.join(root, l.configuration)), 'package.json: ' + l.configuration + ' exists');
for (const g of (pkg.contributes || {}).grammars || []) {
  check(fs.existsSync(path.join(root, g.path)), 'package.json: ' + g.path + ' exists');
  check(g.scopeName === grammar.scopeName, 'package.json: the scope name is the one of the grammar');
}
const properties = ((pkg.contributes || {}).configuration || {}).properties || {};
check(properties['curly.build.enable'] && properties['curly.build.enable'].default === false,
  'package.json: the build is off by default');
check(properties['curly.hls.enable'] && properties['curly.hls.enable'].default === false,
  'package.json: haskell-language-server is off by default');
for (const name of pkg.capabilities.untrustedWorkspaces.restrictedConfigurations)
  check(name in properties, 'package.json: restricted setting ' + name + ' exists');
for (const name of Object.keys(properties))
  check(pkg.capabilities.untrustedWorkspaces.restrictedConfigurations.includes(name),
    'package.json: ' + name + ' is restricted in an untrusted workspace');
for (const key of ['increaseIndentPattern', 'decreaseIndentPattern'])
  try { new RegExp(languageConfiguration.indentationRules[key]); }
  catch (e) { check(false, 'language-configuration.json: ' + key + ': ' + e.message); }
try { new RegExp(languageConfiguration.wordPattern); }
catch (e) { check(false, 'language-configuration.json: wordPattern: ' + e.message); }

// --- a small tokenizer ------------------------------------------------------

const compiled = new Map();
function regex(source) {
  if (!compiled.has(source)) compiled.set(source, new RegExp(source, 'dg'));
  return compiled.get(source);
}
function matchAt(source, line, from) {
  const re = regex(source);
  re.lastIndex = from;
  return re.exec(line);
}

// every regular expression of the grammar compiles
(function compileAll(rule, where) {
  for (const key of ['match', 'begin'])
    if (rule[key] !== undefined)
      try { regex(rule[key]); } catch (e) { check(false, where + '.' + key + ': ' + e.message); }
  if (rule.end !== undefined)
    try { regex(rule.end.replace(/\\(\d)/g, '')); } catch (e) { check(false, where + '.end: ' + e.message); }
  (rule.patterns || []).forEach((r, i) => compileAll(r, where + '.patterns[' + i + ']'));
  for (const [name, r] of Object.entries(rule.repository || {})) compileAll(r, name);
})(grammar, 'grammar');

// the rules a list of patterns stands for, with includes resolved
function expand(patterns, seen) {
  const out = [];
  for (const rule of patterns || []) {
    if (rule.include !== undefined) {
      if (rule.include === '$self') { out.push(...expand(grammar.patterns, seen)); continue; }
      if (!rule.include.startsWith('#')) continue;          // another grammar: not here
      const name = rule.include.slice(1);
      const target = grammar.repository[name];
      check(target !== undefined, 'include of ' + rule.include + ' exists');
      if (target === undefined || (seen || []).includes(name)) continue;
      if (target.match !== undefined || target.begin !== undefined) out.push(target);
      else out.push(...expand(target.patterns, (seen || []).concat([name])));
    } else if (rule.match !== undefined || rule.begin !== undefined) out.push(rule);
    else out.push(...expand(rule.patterns, seen));
  }
  return out;
}

function escapeRegex(text) { return text.replace(/[.*+?^${}()|[\]\\]/g, '\\$&'); }

// Tokenize a text: a list of lines, each a list of { start, end, scopes }.
// Also returns the stack of open rules at the end.
function tokenize(text) {
  const stack = [{ rule: grammar, end: null, scopes: [grammar.scopeName] }];
  const result = [];
  for (const line of text.split('\n')) {
    const tokens = [];
    const emit = (start, end, scopes) => { if (end > start) tokens.push({ start, end, scopes }); };
    let pos = 0;
    let steps = 0;
    for (;;) {
      if (++steps > 10 * line.length + 100) { check(false, 'the tokenizer does not get on in: ' + line); break; }
      const top = stack[stack.length - 1];
      const inner = top.scopes.concat(top.rule.contentName ? [top.rule.contentName] : []);
      let best = null;
      if (top.end !== null) {
        const m = matchAt(top.end, line, pos);
        if (m) best = { m, rule: null };
      }
      for (const rule of expand(top.rule.patterns)) {
        const m = matchAt(rule.match !== undefined ? rule.match : rule.begin, line, pos);
        if (m && (best === null || m.index < best.m.index)) best = { m, rule };
      }
      if (best === null) { emit(pos, line.length, inner); break; }
      const { m, rule } = best;
      emit(pos, m.index, inner);
      const stop = m.index + m[0].length;
      const captured = (base, captures) => {
        // the scope of the innermost capture a position is in
        const extra = [];
        for (const [n, c] of Object.entries(captures || {}))
          if (n !== '0' && m[n] !== undefined && c.name) {
            extra.push({ at: m.indices[n][0], to: m.indices[n][1], name: c.name });
          }
        const whole = (captures && captures['0'] && captures['0'].name) ? [captures['0'].name] : [];
        let p = m.index;
        for (const e of extra.sort((a, b) => a.at - b.at)) {
          emit(p, e.at, base.concat(whole));
          emit(e.at, e.to, base.concat(whole, [e.name]));
          p = e.to;
        }
        emit(p, stop, base.concat(whole));
      };
      if (rule === null) {
        captured(top.scopes, top.rule.endCaptures);
        stack.pop();
      } else if (rule.match !== undefined) {
        captured(inner.concat(rule.name ? [rule.name] : []), rule.captures);
      } else {
        const scopes = inner.concat(rule.name ? [rule.name] : []);
        captured(scopes, rule.beginCaptures);
        const end = rule.end.replace(/\\(\d)/g, (_, n) => escapeRegex(m[n] || ''));
        stack.push({ rule, end, scopes });
      }
      if (stop === pos && (rule === null || rule.match !== undefined) && stop >= line.length) break;
      if (stop === pos && rule !== null && rule.match !== undefined) { check(false, 'an empty match in: ' + line); break; }
      pos = stop;
      if (pos > line.length) break;
    }
    result.push(tokens);
  }
  return { lines: result, open: stack.slice(1).map(s => s.rule.name || s.rule.begin) };
}

// --- the sample -------------------------------------------------------------

const sample = fs.readFileSync(path.join(__dirname, 'sample.curly'), 'utf8');
const sampleLines = sample.split('\n');
const tokenized = tokenize(sample);
check(tokenized.open.length === 0, 'sample.curly: nothing is open at the end: ' + tokenized.open.join(', '));

// The scopes of the first occurrence of a text in the first line that
// contains the line text.  Every character of the occurrence has to have the
// wanted scope (a prefix of a scope name is enough); with `not`, none has.
function expectScope(lineText, text, scope, not) {
  const n = sampleLines.findIndex(l => l.includes(lineText));
  if (n < 0) { check(false, 'sample.curly has a line with ' + lineText); return; }
  const start = sampleLines[n].indexOf(text);
  if (start < 0) { check(false, 'the line with ' + lineText + ' has ' + text); return; }
  for (let i = start; i < start + text.length; i++) {
    const token = tokenized.lines[n].find(t => t.start <= i && i < t.end);
    const has = token !== undefined && token.scopes.some(s => s === scope || s.startsWith(scope + '.'));
    if (has === Boolean(not)) {
      check(false, 'line ' + (n + 1) + ': `' + text + '` ' + (not ? 'must not be ' : 'is not ') + scope +
        ' (it is ' + (token ? token.scopes.join(' ') : 'nothing') + ')');
      return;
    }
  }
}
const is = (lineText, text, scope) => expectScope(lineText, text, scope, false);
const isNot = (lineText, text, scope) => expectScope(lineText, text, scope, true);

is('{-# OPTIONS_GHC', '{-# OPTIONS_GHC -Wno-missing-signatures #-}', 'meta.preprocessor');
is('/// A module', '/// A module to try the grammar on.', 'comment.line.documentation');
is('module Sample', 'module', 'keyword.other');
is('module Sample', 'Sample.', 'entity.name.namespace');
is('module Sample', 'Grammar', 'entity.name.type');
is('import Data.Map', 'import', 'keyword.control.import');
is('import Data.Map', ' as ', 'source.curly');
is('import Data.Map', 'as M', 'source.curly');
is('import Data.Map', 'as', 'keyword.control.import');
is('import Data.Map', '// a map', 'comment.line.double-slash');
is('import Data.List', 'hiding', 'keyword.control.import');
isNot('import Data.List', 'insert', 'keyword');
is('/* a block', '/* a block /* with one inside */ still the comment */', 'comment.block');
is('export import', 'export', 'storage.modifier');
is('export import', 'import', 'keyword.control.import');
is('data Shape', 'data', 'keyword.other');
is('data Shape', 'Shape', 'entity.name.type');
is('Circle(Double)', 'Circle', 'entity.name.type');
is('data Shape', 'export', 'storage.modifier');
is('data Shape', 'deriving', 'keyword.other');
is('data Shape', 'anyclass', 'keyword.other');
isNot('Rect { width: ', 'width', 'keyword');
is('data Queue', 'opaque', 'storage.modifier');
is('newtype Age', 'via', 'keyword.other');
is('type family', 'family', 'keyword.other');
is('@inline', 'inline', 'storage.modifier.attribute');
is('@deprecated', 'deprecated', 'storage.modifier.attribute');
is('@deprecated', '"use volume"', 'string.quoted.double');
is('fn area', 'fn', 'keyword.other');
is('fn area', 'area', 'entity.name.function');
is('fn area', 'match', 'keyword.control');
is('Circle(r) ->', '3.14', 'constant.numeric.float');
is('Circle(r) ->', '->', 'keyword.operator');
for (const n of ['0x1F', '0o17', '0b1_01', '1_000'])
  is('let numbers', n, 'constant.numeric.integer');
for (const n of ['2.5e-3', '6e2', '0x1.8p3'])
  is('let numbers', n, 'constant.numeric.float');
is('let text', 'let', 'keyword.other');
is('let text', '"a \\"quoted\\" // not a comment\\n"', 'string.quoted.double');
isNot('let text', '"a \\"quoted\\" // not a comment\\n"', 'comment');
is('let text', '\\"', 'constant.character.escape');
is('let text', "'x'", 'string.quoted.single');
is('let text', "'\\n'", 'string.quoted.single');
is('let text', "'\\''", 'string.quoted.single');
is('let text', "'\\x41'", 'string.quoted.single');
isNot('let text', 'show', 'keyword');
isNot("let x' =", "x'", 'string');
is("let x' =", 'if', 'keyword.control');
is("let x' =", 'else', 'keyword.control');
isNot("let x' =", 'letter', 'keyword');
is("let x' =", 'M.', 'entity.name.namespace');
isNot("let x' =", 'empty', 'entity');
is('let ratio', '// b', 'comment.line');
is('let op', '<//>', 'keyword.operator');
isNot('let op', '<//> b != `match`', 'comment');
is('let op', '!=', 'keyword.operator');
is('let op', '`match`', 'variable.other.quoted');
isNot('let op', '`match`', 'keyword');
is('let q', '[sql|select * from t|]', 'string.quoted.other.quasiquote');
is('let n = length', '?', 'keyword.operator.bind');
isNot('let n = length', '.log', 'keyword.operator.bind');
is('let other', '??', 'keyword.operator');
isNot('let other', '??', 'keyword.operator.bind');
isNot('let other', '?.', 'keyword.operator.bind');
isNot("fn class'(all", "class'", 'keyword');
is("fn class'(all", "class'", 'entity.name.function');
isNot("fn class'(all", 'all@', 'storage');
isNot('let via', 'via', 'keyword');
isNot('let via', 'stock', 'keyword');
isNot('let via', 'exported', 'storage');
is('var total', 'var', 'keyword.other');
is('for (let x', 'for', 'keyword.control');
is('while (', 'while', 'keyword.control');
is('return total', 'return', 'keyword.control');
is('{ break }', 'break', 'keyword.control');
is('{ continue }', 'continue', 'keyword.control');
isNot('let var', 'break + 1', 'keyword.control');
is('yield x * 2', 'yield', 'keyword.control');
isNot('yield(y)', 'yield', 'keyword.control');
is('let text <- try', 'try', 'keyword.control');
is('let text <- try', 'catch', 'keyword.control');
is('let text <- try', 'finally', 'keyword.control');
isNot('let tried', 'try', 'keyword.control');
isNot('catch(print', 'catch', 'keyword.control');
is('let shown', '"sum ', 'string.quoted.double');
is('let shown', 'f', 'meta.embedded.expression');
is('let shown', '" end"', 'string.quoted.double');
is('let shown', '// not', 'string.quoted.double');
isNot('let shown', '// not', 'comment');
is('let count', '"n = ', 'string.quoted.double');
is('let count', '#{', 'punctuation.definition.template-expression.begin');
is('let count', 'length', 'meta.embedded.expression');
is('let count', '"a ', 'meta.embedded.expression');
is('let count', '\\#', 'constant.character.escape');
isNot('let count', '{no}', 'meta.embedded.expression');
isNot('let count', '#1', 'meta.embedded.expression');
is('let count', ' #1', 'string.quoted.double');
is('usage "quoted"', 'usage "quoted"', 'string.quoted.triple');
is('usage "quoted"', 'size', 'meta.embedded.expression');
is('let after', 'let', 'keyword.other');
is('let after', '1', 'constant.numeric.integer');

// --- other files ------------------------------------------------------------

for (const file of process.argv.slice(2)) {
  const text = fs.readFileSync(file, 'utf8');
  const { lines, open } = tokenize(text);
  check(open.length === 0, file + ': open at the end: ' + open.join(', '));
  // every character has a scope, and no token overlaps the next
  text.split('\n').forEach((line, n) => {
    let at = 0;
    for (const t of lines[n]) { check(t.start === at, file + ':' + (n + 1) + ': tokens are contiguous'); at = t.end; }
    check(at === line.length, file + ':' + (n + 1) + ': the tokens cover the line');
  });
}

// --- extension.js -----------------------------------------------------------

(function () {
  const settings = {
    'server.path': 'my-curly-lsp', 'server.arguments': ['--no-lint=nullary-lambda'],
    'build': { enable: true, command: 'make', directory: '' },
    'hls': { enable: true, path: 'my-hls', arguments: [], outDir: 'gen', sourceDirs: ['src'] },
  };
  const created = [];
  class LanguageClient {
    constructor(id, name, server, options) { Object.assign(this, { id, name, server, options }); created.push(this); }
    start() { this.started = true; return Promise.resolve(); }
    stop() { this.stopped = true; return Promise.resolve(); }
  }
  const standIns = {
    'vscode': { workspace: { getConfiguration: section => ({ get: key => section === 'curly' ? settings[key] : undefined }) } },
    'vscode-languageclient/node': { LanguageClient },
  };
  const load = Module._load;
  Module._load = function (request) {
    return request in standIns ? standIns[request] : load.apply(this, arguments);
  };
  try {
    const extension = require(path.join(root, pkg.main));
    extension.activate({ subscriptions: [] });
    check(created.length === 1 && created[0].started, 'extension.js: activate starts one client');
    const c = created[0] || { server: {}, options: {} };
    check(c.server.command === 'my-curly-lsp' && c.server.args.length === 1, 'extension.js: the server program and its arguments come from the settings');
    check(JSON.stringify(c.options.initializationOptions) === JSON.stringify({ curly: { build: settings.build, hls: settings.hls } }),
      'extension.js: the settings of the build and of haskell-language-server are the initialization options');
    check(c.options.synchronize.configurationSection === 'curly', 'extension.js: changes of the settings are sent');
    check(c.options.documentSelector.map(d => d.language).join() === 'curly,haskell', 'extension.js: curly and Haskell documents');
    extension.deactivate();
    check(c.stopped === true, 'extension.js: deactivate stops the client');
  } catch (e) {
    check(false, 'extension.js: ' + e.message);
  } finally {
    Module._load = load;
  }
})();

console.log(failures === 0 ? 'all checks passed' : failures + ' check(s) failed');
process.exit(failures === 0 ? 0 : 1);
