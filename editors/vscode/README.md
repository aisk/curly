# curly for VS Code

The `curly` language for `.curly` files: syntax highlighting, comment and
bracket configuration, and a client that starts the language server
`curly-lsp` for curly sources and for Haskell files that select curly as
their preprocessor.

`curly-lsp` is not part of the extension. Build and install it from the
curly repository so that it is on the `PATH`, or name it in the setting
`curly.server.path`.

| Setting | Default | |
|---|---|---|
| `curly.server.path` | `curly-lsp` | the server program |
| `curly.server.arguments` | `[]` | its arguments, for example lint options |
| `curly.build.enable` | `false` | run the build command when a file is saved and show GHC's diagnostics |
| `curly.build.command` | `curly build && cabal build` | a shell command line |
| `curly.build.directory` | | where to run it, relative to the workspace folder |
| `curly.build.rawMessages` | `false` | GHC's messages as GHC wrote them |
| `curly.hls.enable` | `false` | run haskell-language-server behind the `.curly` files |
| `curly.hls.path` | `haskell-language-server-wrapper` | the program |
| `curly.hls.arguments` | `[]` | arguments after `--lsp` |
| `curly.hls.outDir` | `gen` | the output directory of `curly build` |
| `curly.hls.sourceDirs` | `["src"]` | its source directories |

Nothing is run and no program other than `curly-lsp` is started unless a
setting switches it on. In a workspace that is not trusted, the settings of
the workspace cannot choose a program or switch the build on.
