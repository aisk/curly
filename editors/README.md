# Editor setup

`curly-lsp` is a language server that reports curly's own syntax errors and
lint findings while you type. It does that for `.curly` files and for `.hs`
files that start with `{-# OPTIONS_GHC -F -pgmF curly #-}`; it stays silent on
every other file. It knows nothing about types: errors from GHC come from your
build, or from HLS if the project uses the `-pgmF` layout
([docs/tooling.md](../docs/tooling.md)).

Build and install it so that the editor finds it on the PATH:

    cabal install curly-lsp

It takes the lint options of `curly check` on its command line (`curly-lsp
--help`), and reads `-optF` lint options from the `OPTIONS_GHC` header of a
`.hs` file.

## Neovim

Neovim 0.10 or later, no plugin needed. Copy [neovim.lua](neovim.lua) into
`init.lua`, or save it as `~/.config/nvim/plugin/curly.lua`. It registers the
`curly` filetype and starts the server for curly and Haskell buffers.

With the `-pgmF` layout, HLS and `curly-lsp` are both attached to the `.hs`
buffers: HLS shows one diagnostic without a position when curly rejects the
file, and `curly-lsp` shows where the error is.

Tested with Neovim 0.10.4. There is no syntax highlighting for `.curly` yet.

## VS Code

VS Code has no generic language client and there is no curly extension. The
server can be attached with an extension of two files. This has not been
tested.

`package.json`:

    {
      "name": "curly-lsp-client",
      "version": "0.0.1",
      "engines": { "vscode": "^1.75.0" },
      "main": "./extension.js",
      "activationEvents": ["onLanguage:curly", "onLanguage:haskell"],
      "contributes": {
        "languages": [{ "id": "curly", "extensions": [".curly"] }]
      },
      "dependencies": { "vscode-languageclient": "^9.0.0" }
    }

`extension.js`:

    const { LanguageClient } = require('vscode-languageclient/node');

    let client;

    exports.activate = function () {
      client = new LanguageClient(
        'curly-lsp',
        'curly',
        { command: 'curly-lsp' },
        { documentSelector: [{ language: 'curly' }, { language: 'haskell' }] }
      );
      client.start();
    };

    exports.deactivate = function () {
      return client && client.stop();
    };

Run `npm install` in the directory and link it into `~/.vscode/extensions/`,
or open the directory in VS Code and press F5.

## Other editors

Any LSP client will do: start `curly-lsp` with no arguments, talk to it over
stdin and stdout, and attach it to `.curly` files and to Haskell files. The
server uses full text synchronisation and only publishes diagnostics.
