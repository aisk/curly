#!/usr/bin/env node
// Compares the trees of the generated parser with those of the translator.
//
// For every source that `curly check --lint=off` accepts (the tracked
// `.curly` files, the blocks of docs/language.md and docs/tutorial/en.md and
// the tests of test/corpus), the nodes of `curly check --dump-cst` are counted by kind and
// set against the counts of the corresponding nodes of the tree-sitter tree.
// A difference means that the two parsers read a construct differently, even
// if neither reports an error: a call taken for a new statement, a lambda
// for a tuple, a `>` for an operator.
//
//   node test/compare-cst.js [FILE...]   needs `curly` on the PATH, or CURLY=path/to/curly
//
// The arguments of an attribute are read as types here; a `@minimal` formula
// with parentheses in it is one place where the counts are known to
// differ.  The other is `yield`, which the translator reads as a statement
// in the body of a loop whose value is used and as a name elsewhere: the
// grammar goes by the form, so `yield(x)` is a call for it also in such a
// loop, and `yield (a, b)` a statement also in a loop that is a statement.
//
// The names of the kinds are those of the dump, which is a debugging aid of
// the translator: when they change, the table below changes with them.

'use strict';

const { execFileSync, spawnSync } = require('child_process');
const fs = require('fs');
const os = require('os');
const path = require('path');

const grammarDir = path.resolve(__dirname, '..');
const repo = path.resolve(grammarDir, '..', '..');
const curly = process.env.CURLY || 'curly';
const cli = path.join(grammarDir, 'node_modules', '.bin', 'tree-sitter');

// Kinds of the translator's tree, and the node types that stand for them.
const map = [
  [['KDFn'], ['function_declaration']],
  [['KDLet', 'KSLetElse'], ['let_declaration']],
  [['KSBind'], ['bind_statement']],
  [['KSVar'], ['variable_declaration']],
  [['KSAssign'], ['assignment']],
  [['KDFixity'], ['fixity_declaration']],
  [['KDData', 'KDNewtype', 'KDDataInstance'], ['data_declaration']],
  [['KDTypeAlias', 'KDTypeFamily', 'KDTypeInstance'], ['type_declaration', 'type_equation']],
  [['KDClass'], ['class_declaration']],
  [['KDInstance', 'KDDeriving'], ['instance_declaration']],
  [['KImport'], ['import_declaration']], [['KExportList'], ['export_list']], [['KEntity'], ['entity']],
  [['KAttribute'], ['attribute']], [['KConstr'], ['constructor_declaration']], [['KFieldDecl'], ['field_declaration']],
  [['KDeriving'], ['deriving_clause']], [['KQBind', 'KQLet'], ['binding']],
  [['KEOpSeq'], ['infix_expression']], [['KENeg'], ['negation']],
  [['KELambda'], ['lambda_expression']], [['KBlockParams'], ['block_parameters']],
  [['KEIf'], ['if_expression']], [['KEFor'], ['for_expression']], [['KEWhile'], ['while_expression']], [['KEReturn'], ['return_expression']],
  [['KSYield'], ['yield_statement']],
  [['KETry'], ['try_expression']], [['KCatch'], ['catch_clause']], [['KFinally'], ['finally_clause']],
  [['KECall'], ['call_expression']], [['KETrailing'], ['trailing_block_call']], [['KEField'], ['field_expression']], [['KETypeApp'], ['type_application']], [['KEBind'], ['bind_expression']],
  [['KERecordCon'], ['record_expression']], [['KERecordUpdate'], ['record_update']], [['KFieldBind'], ['field_assignment']],
  [['KEBlock'], ['block', 'trailing_block']],
  [['KEMatch', 'KEMatchLambda'], ['match_expression']], [['KAlt'], ['match_arm']], [['KGuardAlt'], ['guard']],
  [['KEParen'], ['parenthesized_expression', 'splice']], [['KETyped'], ['typed_expression']], [['KETuple'], ['tuple_expression']],
  [['KEUnit'], ['unit']], [['KETupleCon'], ['tuple_constructor']], [['KEOpRef', 'KParenOp', 'KTOpRef'], ['parenthesized_operator', 'function_type_constructor']],
  [['KEList'], ['list_expression']], [['KERange'], ['range_expression']], [['KEListComp'], ['list_comprehension']],
  [['KEQuasiQuote', 'KPQuasiQuote', 'KTQuasiQuote'], ['quasi_quote']], [['KESplice', 'KTSplice'], ['splice']],
  [['KEQuote'], ['quotation', 'type_quotation']], [['KENameQuote'], ['name_quote']],
  [['KPInfix'], ['infix_pattern']], [['KPNeg'], ['negative_literal']], [['KPConApp'], ['constructor_pattern']], [['KPRecord'], ['record_pattern']],
  [['KFieldPat'], ['field_pattern']], [['KPAs'], ['as_pattern']], [['KPBang'], ['bang_pattern']], [['KPParen'], ['parenthesized_pattern']],
  [['KPTuple'], ['tuple_pattern']], [['KPUnit'], ['unit_pattern']], [['KPSig'], ['typed_pattern']], [['KPList'], ['list_pattern']],
  [['KTForall'], ['forall_type']], [['KTQual'], ['constrained_type']], [['KTFun'], ['function_type']], [['KTInfix'], ['infix_type']],
  [['KTList'], ['list_type']], [['KTTuple'], ['tuple_type']], [['KTUnit'], ['unit_type']], [['KTParen'], ['parenthesized_type']],
  [['KTKindSig'], ['kind_annotation']], [['KTPromoted'], ['promoted_type']],
  [['KParam'], ['parameter']], [['KParamList'], ['parameters']],
  [['KWhereConstraints'], ['where_clause', 'constructor_context']],
  [['KEInterp'], ['string with interpolation']],
  [['KTypeArgs', 'KGenerics'], ['type_arguments', 'type_parameters']],
];

function countKinds(dump) {
  const counts = {};
  for (const m of dump.matchAll(/^\s*(K\w+)\s*$/gm)) counts[m[1]] = (counts[m[1]] || 0) + 1;
  return counts;
}

// The node types of an S-expression as `tree-sitter parse` prints it, one
// node on a line.
function countTypes(sexp) {
  const counts = {};
  const stack = [];
  for (const line of sexp.split('\n')) {
    const m = /^(\s*)(?:\w+: )?\((\w+) \[/.exec(line);
    if (!m) continue;
    const depth = m[1].length;
    while (stack.length && stack[stack.length - 1].depth >= depth) stack.pop();
    const parent = stack[stack.length - 1];
    const node = { type: m[2], depth, interpolated: false };
    counts[node.type] = (counts[node.type] || 0) + 1;
    if ((node.type === 'interpolation' || node.type === 'show_interpolation') && parent && parent.type === 'string' && !parent.interpolated) {
      parent.interpolated = true;
      counts['string with interpolation'] = (counts['string with interpolation'] || 0) + 1;
    }
    stack.push(node);
  }
  return counts;
}

function sources() {
  const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'curly-compare-'));
  const files = execFileSync('git', ['ls-files', '-z', '--', '*.curly'], { cwd: repo, encoding: 'utf8' })
    .split('\0').filter(Boolean).map(f => ({ file: path.join(repo, f), name: f }));
  const write = (name, text) => {
    const file = path.join(tmp, `${files.length}.curly`);
    fs.writeFileSync(file, text);
    files.push({ file, name });
  };
  for (const doc of ['docs/language.md', 'docs/tutorial/en.md']) {
    const lines = fs.readFileSync(path.join(repo, doc), 'utf8').split('\n');
    for (let i = 0; i < lines.length; i++) {
      if (!/^```curly\s*$/.test(lines[i])) continue;
      let j = i + 1;
      while (j < lines.length && !/^```\s*$/.test(lines[j])) j++;
      write(`${doc}, block at line ${i + 2}`, lines.slice(i + 1, j).join('\n') + '\n');
      i = j;
    }
  }
  const corpus = path.join(grammarDir, 'test', 'corpus');
  for (const f of fs.readdirSync(corpus).sort()) {
    const parts = fs.readFileSync(path.join(corpus, f), 'utf8').split(/^={3,}\n(.*)\n={3,}\n/m).slice(1);
    for (let i = 0; i < parts.length; i += 2) {
      write(`test/corpus/${f}: ${parts[i]}`, parts[i + 1].split(/^-{3,}\n/m)[0]);
    }
  }
  return { files, tmp };
}

const given = process.argv.slice(2);
const { files, tmp } = given.length
  ? { files: given.map(f => ({ file: path.resolve(f), name: f })), tmp: null }
  : sources();

let compared = 0;
let different = 0;
try {
  for (const { file, name } of files) {
    const dump = spawnSync(curly, ['check', '--lint=off', '--dump-cst', file], { encoding: 'utf8', maxBuffer: 1 << 28 });
    if (dump.error) {
      console.error(`cannot run ${curly}: ${dump.error.message} (set CURLY to the program)`);
      process.exit(2);
    }
    if (dump.status !== 0) continue;
    compared++;
    const parsed = spawnSync(cli, ['parse', file], { cwd: grammarDir, encoding: 'utf8', maxBuffer: 1 << 28 });
    const kinds = countKinds(dump.stdout);
    const types = countTypes(parsed.stdout);
    const diffs = [];
    for (const [ks, ts] of map) {
      const a = ks.reduce((n, k) => n + (kinds[k] || 0), 0);
      const b = ts.reduce((n, t) => n + (types[t] || 0), 0);
      if (a !== b) diffs.push(`${ks.join(' + ')}: ${a}, ${ts.join(' + ')}: ${b}`);
    }
    if (diffs.length) {
      different++;
      console.log(`${name}\n    ${diffs.join('\n    ')}`);
    }
  }
} finally {
  if (tmp) fs.rmSync(tmp, { recursive: true, force: true });
}
console.log(`${compared - different} of ${compared} sources have the same node counts in both trees`);
process.exit(different === 0 ? 0 : 1);
