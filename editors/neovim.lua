-- curly-lsp for Neovim (0.10 or later).  Put this in init.lua, or save the
-- file as ~/.config/nvim/plugin/curly.lua.  `curly-lsp` has to be on the PATH.

vim.filetype.add({ extension = { curly = 'curly' } })

-- The diagnostics of GHC: with `enable = true` the server runs the build
-- command in the root directory when a file is saved and shows what GHC
-- reports on the curly sources.  Nothing is run while it is false.
local build = {
  enable = false,
  -- command = 'curly build && cabal build',   -- the default; a shell command line
  -- directory = 'app',                        -- where to run it, relative to the root directory
  -- rawMessages = true,                       -- GHC's messages as they are, types in Haskell notation
}

-- Types: with `enable = true` the server starts haskell-language-server for
-- the .curly files of a project whose cabal file compiles the directory that
-- `curly build` writes (gen/), and passes on its type errors, hover,
-- completion, definitions and references.  Run `curly build` once first; the
-- generated files have to exist.  No program is started while it is false.
local hls = {
  enable = false,
  -- path = 'haskell-language-server-wrapper',   -- the default; a name on the PATH or a path
  -- arguments = { '+RTS', '-M4g', '-RTS' },     -- after --lsp
  -- outDir = 'gen',                             -- the -o of curly build
  -- sourceDirs = { 'src' },                     -- its source directories
}

vim.api.nvim_create_autocmd('FileType', {
  -- haskell: for Foo.hs files that start with {-# OPTIONS_GHC -F -pgmF curly #-}.
  -- The server says nothing about a .hs file without that header.
  pattern = { 'curly', 'haskell' },
  callback = function(args)
    vim.lsp.start({
      name = 'curly-lsp',
      cmd = { 'curly-lsp' },   -- lint options go here: { 'curly-lsp', '--no-lint=nullary-lambda' }
      root_dir = vim.fs.root(args.buf, { 'cabal.project', 'stack.yaml', '.git' }),
      init_options = { curly = { build = build, hls = hls } },
      settings = { curly = { build = build, hls = hls } },
    })
  end,
})

-- Formatting: `:lua vim.lsp.buf.format()` asks the server, which answers as
-- `curly fmt` does.  To format when a file is written, uncomment this.  The
-- name keeps other servers of a Haskell buffer (HLS) out of it; curly-lsp
-- changes nothing in a .hs file without the preprocessor header.
-- vim.api.nvim_create_autocmd('BufWritePre', {
--   pattern = { '*.curly', '*.hs' },
--   callback = function() vim.lsp.buf.format({ name = 'curly-lsp' }) end,
-- })
