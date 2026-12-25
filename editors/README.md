# Editor setup

`curly-lsp` is a language server that reports curly's own syntax errors and
lint findings while you type, gives the outline, the folding ranges and
the selection ranges of a file, formats it as `curly fmt` does, and
completes the names it can see in the file: the local names at the cursor,
the declarations of the module and what its imports list. It does that for
`.curly` files and for `.hs` files that start with
`{-# OPTIONS_GHC -F -pgmF curly #-}`; it stays silent on every other file.

It knows nothing about types itself, and has two ways to get at them, both
off by default. It can run the build of the project when a file is saved
and show GHC's diagnostics on the curly sources, with hints in curly's terms
where it has one. And for a project that compiles the directory `curly
build` writes, it can run haskell-language-server behind the `.curly` files:
type errors while you type, hover, completion, go to definition and find
references. The settings are below and in
[docs/tooling.md](../docs/tooling.md).

Build and install it so that the editor finds it on the PATH, together with
`curly` if the build command uses it:

    cabal install curly curly-lsp

It takes the lint options of `curly check` on its command line (`curly-lsp
--help`), and reads `-optF` lint options from the `OPTIONS_GHC` header of a
`.hs` file.

## The build settings

| Setting | Default | |
|---|---|---|
| `curly.build.enable` | `false` | run the build command when a file is saved |
| `curly.build.command` | `curly build && cabal build` | a shell command line |
| `curly.build.directory` | | where to run it, relative to the workspace folder |
| `curly.build.rawMessages` | `false` | show GHC's messages as GHC wrote them, with their types in Haskell notation |

A client sends them as `initializationOptions` or with
`workspace/didChangeConfiguration`, in the shape
`{"curly": {"build": {"enable": true}}}`. A client that can only start a
program can pass `--build` or `--build-command=CMD` to `curly-lsp` instead.

The command runs in the workspace folder. For the `gen/` layout the default
is right; with the `-pgmF` layout `cabal build` alone is enough. Adding
`--ghc-options=-ferror-spans` to the command makes GHC print where a
diagnostic ends, which is otherwise taken from the source excerpt.

## haskell-language-server behind the `.curly` files

| Setting | Default | |
|---|---|---|
| `curly.hls.enable` | `false` | start haskell-language-server |
| `curly.hls.path` | `haskell-language-server-wrapper` | the program |
| `curly.hls.arguments` | `[]` | arguments after `--lsp` |
| `curly.hls.outDir` | `gen` | the output directory of `curly build` |
| `curly.hls.sourceDirs` | `["src"]` | its source directories |

They travel like the build settings, as `{"curly": {"hls": {"enable":
true}}}`, and have to be in the `initializationOptions` for the server to
announce hover, definitions and references. `curly-lsp --hls` or
`--hls=PROGRAM` does the same from the command line.

This is for the layout in which the cabal file compiles `gen/`
([examples/gen-dir](../examples/gen-dir)). Before the first use:

    curly build        # the generated files have to exist
    cabal build        # not needed, but it shows that the project builds

`ghc` and `cabal` have to be on the `PATH` the editor starts `curly-lsp`
with, and the haskell-language-server has to be one for that `ghc`. Do not
attach haskell-language-server itself to the project as well: the editor
works with the `.curly` files, and `curly-lsp` is the only client of the
process it starts. Run `curly build` again after adding a module, and
restart the language server after changing the cabal file.

There is no rename and there are no code actions: haskell-language-server
would edit the generated files. With both this and the build switched on,
GHC's diagnostics are shown once. The details and the limits are in
[docs/tooling.md](../docs/tooling.md#types-from-haskell-language-server).

## Neovim

Neovim 0.10 or later, no plugin needed. Copy [neovim.lua](neovim.lua) into
`init.lua`, or save it as `~/.config/nvim/plugin/curly.lua`. It registers the
`curly` filetype and starts the server for curly and Haskell buffers. The
build settings are the `build` table at its top, and the `hls` table below
it switches haskell-language-server on. With that, `K` shows the type under
the cursor, `vim.lsp.buf.definition()` and `vim.lsp.buf.references()` work
in `.curly` buffers, and completion is on `<C-x><C-o>`.

With the `-pgmF` layout, HLS and `curly-lsp` are both attached to the `.hs`
buffers: HLS shows one diagnostic without a position when curly rejects the
file, and `curly-lsp` shows where the error is. Leave the build off there
unless you want GHC's diagnostics twice.

The outline is available through `vim.lsp.buf.document_symbol()`. For folds
from the server Neovim 0.10 has nothing built in; the tree-sitter grammar
below gives folds without the server.

`vim.lsp.buf.format()` formats the buffer; in a `.hs` buffer that HLS is
attached to as well, `vim.lsp.buf.format({ name = 'curly-lsp' })` asks only
this server. The last lines of [neovim.lua](neovim.lua) format on every
write when they are uncommented. A file with syntax errors is left as it is.

Tested with Neovim 0.10.4, without a user interface: the diagnostics of curly
and those of a build, their move after an edit, the document symbols, the
folding ranges and formatting on write were checked from a script; so were,
with haskell-language-server 2.14 behind the server, a type error typed into
a buffer, hover, definition, references and completion.

### Syntax highlighting in Neovim

Highlighting comes from the [tree-sitter grammar](#the-tree-sitter-grammar)
in [tree-sitter-curly/](tree-sitter-curly). Neovim needs the compiled parser
and the queries. The generated C source is in the repository, so a C compiler
is all it takes:

    cd editors/tree-sitter-curly
    cc -shared -fPIC -O2 -I src src/parser.c src/scanner.c -o curly.so
    mkdir -p ~/.config/nvim/parser ~/.config/nvim/queries
    cp curly.so ~/.config/nvim/parser/
    cp -r queries ~/.config/nvim/queries/curly

Neovim looks for `parser/curly.so` and `queries/curly/*.scm` in every
directory of its runtime path, so nothing has to be registered.
[neovim.lua](neovim.lua) calls `vim.treesitter.start()` for curly buffers; its
`treesitter` table has a `parser` entry for a parser that lies somewhere
else, which is loaded with `vim.treesitter.language.add('curly', { path =
... })`, and a `folds` switch that sets `foldexpr` to
`v:lua.vim.treesitter.foldexpr()`. If the parser is not there, the buffer is
simply not highlighted: there is no `syntax/curly.vim` to fall back on.

With [nvim-treesitter](https://github.com/nvim-treesitter/nvim-treesitter)
(its `master` branch) the parser can be installed by the plugin instead:

    local parsers = require('nvim-treesitter.parsers').get_parser_configs()
    parsers.curly = {
      install_info = {
        url = '/path/to/curly/editors/tree-sitter-curly',   -- a local directory
        files = { 'src/parser.c', 'src/scanner.c' },
      },
      filetype = 'curly',
    }

followed by `:TSInstall curly`. The plugin takes queries from the runtime
path only, so `queries/curly` is copied as above. `indents.scm` is written
for its indent module.

The parser is generated for ABI 14, the newest that Neovim 0.10 reads.

Checked with Neovim 0.10.4, without a user interface, by
`nvim --headless -u NONE -l test/nvim-check.lua` in the grammar's directory:
the parser loads from a runtime directory laid out as above, `neovim.lua`
starts the highlighter, the sample file of the VS Code extension parses
without an error, the four query files compile and give captures, and
fifteen tokens of the sample have the expected highlight. Colours on a
screen have not been looked at, and neither the indent module nor the
installation through nvim-treesitter has been tried: the plugin is not
installed here.

## VS Code

[vscode/](vscode) is an extension: the `curly` language for `.curly` files
with comment and bracket configuration, a TextMate grammar for syntax
highlighting, and a client that starts `curly-lsp` for curly and Haskell
files.

**It has never been run in VS Code.** What has been checked is what can be
checked without an editor. `node test/check.js` in that directory: the JSON
files are well-formed and consistent with each other, the regular expressions
of the grammar compile, the grammar gives the tokens of a sample file and of
the curly files in this repository the intended scopes when it is run by a
small tokenizer written for the purpose, and `extension.js` starts a client
with the intended options when the editor's modules are replaced by
stand-ins. The tokenizer uses JavaScript's regular expressions, not the
engine of the editor. `node test/check-package.js`: the files that go into
the package are the intended ones, and `extension.js` loads with the real
`vscode-languageclient`, every module of it from the package, when only the
module `vscode` is a stand-in. Expect to fix things.

To try it from the directory:

    cd editors/vscode
    npm install
    code --extensionDevelopmentPath="$PWD"

or open the directory in VS Code and press F5. To make a package and install
it:

    npm install
    npm run package          # writes curly-0.1.0.vsix
    code --install-extension curly-0.1.0.vsix

`npm run package` is `vsce package --skip-license
--allow-missing-repository`. The two options are there because this
repository has no licence yet and `package.json` names no repository; `vsce`
asks about both otherwise. The publisher in `package.json`, `curly-lang`, is
a placeholder: nothing has been published under it. The package contains
`node_modules` with `vscode-languageclient` and what it needs, unbundled,
which makes it about 470 kB. `vscode-languageclient` 9 asks for VS Code 1.82
or later, and so does the extension.

| Setting | Default | |
|---|---|---|
| `curly.server.path` | `curly-lsp` | the server program |
| `curly.server.arguments` | `[]` | its arguments, for example lint options |
| `curly.build.enable`, `curly.build.command`, `curly.build.directory`, `curly.build.rawMessages` | | as above |
| `curly.hls.enable`, `curly.hls.path`, `curly.hls.arguments`, `curly.hls.outDir`, `curly.hls.sourceDirs` | | as above |

A change of the server settings, or of `curly.hls.enable`, takes effect when
the window is reloaded. In a workspace that is not trusted, VS Code ignores
what the workspace says about these settings, so that opening a folder
cannot start a build or choose a program. If the Haskell extension is
installed too, it starts a haskell-language-server of its own for the `.hs`
files of the folder, the generated ones included; that one and the one
behind `curly-lsp` know nothing of each other.

The TextMate grammar knows comments (with documentation comments and nested
block comments), pragmas, attributes, string, character and number literals,
keywords, the name after `fn`, capitalised names, module qualifiers,
operators, the `?` that takes the result of an action, and quasi-quotes. It does not tell types from constructors, and identifiers are
taken to be ASCII. VS Code does not read tree-sitter grammars, so this
grammar stays the one the extension uses; the tree-sitter grammar below is
for the editors that do.

## The tree-sitter grammar

[tree-sitter-curly/](tree-sitter-curly) is a
[tree-sitter](https://tree-sitter.github.io/) grammar for curly, the kind
of grammar that Neovim, Helix and other editors highlight and fold with.
Only Neovim has been tried; the setup is [above](#syntax-highlighting-in-neovim).

| | |
|---|---|
| `grammar.js` | the grammar; it follows the parser of the translator rule by rule |
| `src/scanner.c` | what a context-free grammar cannot say, written by hand |
| `src/parser.c`, `src/grammar.json`, `src/node-types.json`, `src/tree_sitter/` | generated by `tree-sitter generate`, and committed so that a C compiler is enough to use the grammar |
| `queries/` | `highlights.scm`, `locals.scm`, `folds.scm` and `indents.scm`, with the capture names of nvim-treesitter |
| `test/corpus/` | sources with their expected trees, for `tree-sitter test` |

The scanner does what the lexer of the translator does in these places, by
the same rules:

- A line break ends a statement if the grammar allows the statement to end
  there and the next line does not start with an operator, a comma, a
  closing bracket, `else`, `where` or `deriving`. Comments in between do not
  count, and a `-` or `!` that touches its operand starts a statement.
- A `<` that touches the name before it opens type arguments, and inside of
  them each `>` closes one list: the two of `IO<Maybe<Int>>` are two tokens.
- A `(` starts the parameters of a lambda if `=>` follows its closing
  parenthesis. The scanner reads ahead to find out.
- A `?` that touches the expression in front of it takes the result of an
  action (`bind_expression`), if no other symbol follows it; in `f(x)?.name`
  it is followed by the dot of a field. Any other `?` is part of an
  operator.
- `catch` in front of a `(` and `finally` in front of a `{` are the clauses
  of a `try` (`catch_clause`, `finally_clause`) on the line of the `}` in
  front of them. Everywhere else, and at the start of a line, the two words
  are names.
- Strings with `${}` and `#{}`, `"""` strings, quasi-quotes, and `/* */`
  comments, which nest.

To work on the grammar, the tree-sitter command line tool is installed into
the directory (`node_modules` is not committed):

    cd editors/tree-sitter-curly
    npm install
    npm run generate     # tree-sitter generate --abi=14, after a change of grammar.js
    npm test             # the corpus, then the sources of this repository

`npm test` needs `curly` on the `PATH`, or its path in the environment
variable `CURLY`. Its second half, `node test/check-repo.js`, parses every
tracked `.curly` file and every `curly` block of
[docs/language.md](../docs/language.md) and of
[docs/tutorial/en.md](../docs/tutorial/en.md) that `curly check --lint=off`
accepts, and fails if a tree has an `ERROR` or a `MISSING` node. At the
time of writing that is 135 of the 136 files (the one left out is a test of
the lexer that `curly check` rejects) and all 69 blocks, and all of them
parse cleanly. `node test/compare-cst.js` goes further: it counts the nodes
of `curly check --dump-cst` by kind and compares them with the counts of the
corresponding nodes of the tree-sitter tree, which shows where the two
parsers read a construct differently without either reporting an error. The
counts agree for these sources and for the tests of the corpus.

What the tree does not get right, or only roughly:

- Operators are a flat sequence in an `infix_expression`, as in the
  translator: their precedence is defined in other modules.
- `(a, b) -> c` is a `function_type` whose parameters are a `tuple_type`,
  and the arguments of an attribute are parsed as types, so the formula of
  `@minimal(a | (b, c))` contains a tuple type.
- The parameters of a constructor (`Con<a>(a)`) are `type_arguments`.
- A capitalised name is a `constructor` in an expression or a pattern and a
  `type_identifier` in a type, which is wrong for a promoted constructor.
- `break` and `continue` are identifiers, highlighted by name. `var` and
  `for` are keywords where a statement or an expression can start: a
  function called `for` can be called, but a lambda `for => ...` or a
  statement `var => ...` is an error.
- `try` is a keyword where an expression can start: `try { … }` followed by
  a clause is a `try_expression`, and without one the call of a function
  named `try`, but a lambda `try => ...` is an error.
- `yield e` is a `yield_statement` wherever a statement starts with the
  word, a blank and the start of an expression on the same line. The
  translator reads it so only in the body of a loop whose list is used: the
  grammar has no such context, so `yield (a, b)` is a statement for it also
  where it is a call of a function named `yield`, and `yield(x)` is a call
  also where the translator reads the statement.
- The grammar accepts more than the language: an empty block where a value
  is needed, a `where` clause or a missing body on any function, `export` in a block, a spread
  anywhere in a list. A string without its closing quote ends with its line
  and gives no error node. The diagnostics come from `curly-lsp`, not from
  the tree.
- Outside of ASCII, the operator characters are the arrows and mathematical
  operators of Unicode, not every symbol, and the scanner takes any other
  character for a letter.
- After a syntax error the scanner gives up on everything but strings and
  comments until the parser has recovered, so the tree around an error can
  be rough.

## Other editors

Any LSP client will do: start `curly-lsp`, talk to it over stdin and stdout,
and attach it to `.curly` files and to Haskell files. The server uses full
text synchronisation; it publishes diagnostics and answers
`textDocument/documentSymbol`, `textDocument/foldingRange`,
`textDocument/selectionRange`, `textDocument/formatting` (the whole
document; the options of the request are ignored, the style is fixed) and
`textDocument/completion` (the local names at the cursor, the names of the
module and of its import lists, keywords).
With haskell-language-server switched on it also answers
`textDocument/hover`, `textDocument/definition`, `textDocument/references`
and `completionItem/resolve`, completion has everything in scope, and it sends the
client one kind of request, `window/workDoneProgress/create`, if the client
said that it shows progress. Without it the server sends no requests.
