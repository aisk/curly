# Editor setup

`curly-lsp` is a language server that reports curly's own syntax errors and
lint findings while you type, gives the outline, the folding ranges and
the selection ranges of a file, and formats it as `curly fmt` does. It does that for `.curly` files and for `.hs`
files that start with `{-# OPTIONS_GHC -F -pgmF curly #-}`; it stays silent on
every other file.

It knows nothing about types. If you switch it on, it runs the build of the
project when a file is saved and shows GHC's diagnostics on the curly
sources, with hints in curly's terms where it has one. That is off by
default; the settings are below and in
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

## Neovim

Neovim 0.10 or later, no plugin needed. Copy [neovim.lua](neovim.lua) into
`init.lua`, or save it as `~/.config/nvim/plugin/curly.lua`. It registers the
`curly` filetype and starts the server for curly and Haskell buffers. The
build settings are the `build` table at its top.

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
folding ranges and formatting on write were checked from a script. There is no syntax highlighting
for `.curly` in Neovim yet.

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

A change of the server settings takes effect when the window is reloaded. In
a workspace that is not trusted, VS Code ignores what the workspace says
about these settings, so that opening a folder cannot start a build or choose
a program.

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
document; the options of the request are ignored, the style is fixed). It sends no requests to the client.
