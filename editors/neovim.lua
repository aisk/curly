-- curly-lsp for Neovim (0.10 or later).  Put this in init.lua, or save the
-- file as ~/.config/nvim/plugin/curly.lua.  `curly-lsp` has to be on the PATH.

vim.filetype.add({ extension = { curly = 'curly' } })

vim.api.nvim_create_autocmd('FileType', {
  -- haskell: for Foo.hs files that start with {-# OPTIONS_GHC -F -pgmF curly #-}.
  -- The server says nothing about a .hs file without that header.
  pattern = { 'curly', 'haskell' },
  callback = function(args)
    vim.lsp.start({
      name = 'curly-lsp',
      cmd = { 'curly-lsp' },   -- lint options go here: { 'curly-lsp', '--no-lint=nullary-lambda' }
      root_dir = vim.fs.root(args.buf, { 'cabal.project', 'stack.yaml', '.git' }),
    })
  end,
})
