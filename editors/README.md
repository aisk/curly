# Editor setup

`curly-lsp` is a language server that reports curly's own syntax errors and
lint findings while you type, gives the outline, the folding ranges and
the selection ranges of a file, and formats it as `curly fmt` does. It does that for `.curly` files and for `.hs`
files that start with `{-# OPTIONS_GHC -F -pgmF curly #-}`; it stays silent on
every other file.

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
announce hover and completion. `curly-lsp --hls` or `--hls=PROGRAM` does the
same from the command line.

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
from the server Neovim 0.10 has nothing built in.

`vim.lsp.buf.format()` formats the buffer; in a `.hs` buffer that HLS is
attached to as well, `vim.lsp.buf.format({ name = 'curly-lsp' })` asks only
this server. The last lines of [neovim.lua](neovim.lua) format on every
write when they are uncommented. A file with syntax errors is left as it is.

Tested with Neovim 0.10.4, without a user interface: the diagnostics of curly
and those of a build, their move after an edit, the document symbols, the
folding ranges and formatting on write were checked from a script; so were,
with haskell-language-server 2.14 behind the server, a type error typed into
a buffer, hover, definition, references and completion. There is no syntax
highlighting for `.curly` in Neovim yet.

## VS Code

[vscode/](vscode) is an extension: the `curly` language for `.curly` files
with comment and bracket configuration, a TextMate grammar for syntax
highlighting, and a client that starts `curly-lsp` for curly and Haskell
files.

**It has never been run in VS Code.** What has been checked is what can be
checked without an editor, by `node test/check.js` in that directory: the JSON
files are well-formed and consistent with each other, the regular expressions
of the grammar compile, the grammar gives the tokens of a sample file and of
the curly files in this repository the intended scopes when it is run by a
small tokenizer written for the purpose, and `extension.js` starts a client
with the intended options when the editor's modules are replaced by
stand-ins. The tokenizer uses JavaScript's regular expressions, not the
engine of the editor, and the language client library has not been
installed here; expect to fix things.

To try it:

    cd editors/vscode
    npm install
    code --extensionDevelopmentPath="$PWD"

or open the directory in VS Code and press F5. `package.json` has no
`publisher`, which packaging with `vsce` asks for.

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

The grammar knows comments (with documentation comments and nested block
comments), pragmas, string, character and number literals, keywords, the
name after `fn`, capitalised names, module qualifiers, operators, quasi-quotes
and raw blocks, whose content is handed to a Haskell grammar if one is
installed. It does not tell types from constructors, and identifiers are
taken to be ASCII.

## Other editors

Any LSP client will do: start `curly-lsp`, talk to it over stdin and stdout,
and attach it to `.curly` files and to Haskell files. The server uses full
text synchronisation; it publishes diagnostics and answers
`textDocument/documentSymbol`, `textDocument/foldingRange`,
`textDocument/selectionRange` and `textDocument/formatting` (the whole
document; the options of the request are ignored, the style is fixed).
With haskell-language-server switched on it also answers
`textDocument/hover`, `textDocument/definition`, `textDocument/references`,
`textDocument/completion` and `completionItem/resolve`, and it sends the
client one kind of request, `window/workDoneProgress/create`, if the client
said that it shows progress. Without it the server sends no requests.
