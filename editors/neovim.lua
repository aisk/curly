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

vim.api.nvim_create_autocmd('FileType', {
  -- haskell: for Foo.hs files that start with {-# OPTIONS_GHC -F -pgmF curly #-}.
  -- The server says nothing about a .hs file without that header.
  pattern = { 'curly', 'haskell' },
  callback = function(args)
    vim.lsp.start({
      name = 'curly-lsp',
      cmd = { 'curly-lsp' },   -- lint options go here: { 'curly-lsp', '--no-lint=nullary-lambda' }
      root_dir = vim.fs.root(args.buf, { 'cabal.project', 'stack.yaml', '.git' }),
      init_options = { curly = { build = build } },
      settings = { curly = { build = build } },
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
