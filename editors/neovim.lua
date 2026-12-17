-- curly-lsp for Neovim (0.10 or later).  Put this in init.lua, or save the
-- file as ~/.config/nvim/plugin/curly.lua.  `curly-lsp` has to be on the PATH.

vim.filetype.add({ extension = { curly = 'curly' } })

-- Syntax highlighting and folds, from the tree-sitter grammar in
-- editors/tree-sitter-curly.  Compile the parser in that directory,
--
--   cc -shared -fPIC -O2 -I src src/parser.c src/scanner.c -o curly.so
--
-- and copy it and the queries to where Neovim looks for them:
--
--   ~/.config/nvim/parser/curly.so
--   ~/.config/nvim/queries/curly/highlights.scm   (and the other .scm files)
--
-- A parser somewhere else is named with `parser` below.  Without a parser a
-- curly buffer is not highlighted, and everything else in this file works
-- as before.
local treesitter = {
  enable = true,
  -- parser = '/path/to/curly.so',   -- a parser outside the runtime path
  folds = false,                     -- fold blocks and bodies with the grammar
}

vim.api.nvim_create_autocmd('FileType', {
  pattern = 'curly',
  callback = function(args)
    vim.bo[args.buf].commentstring = '// %s'
    if not treesitter.enable then return end
    if treesitter.parser then
      pcall(vim.treesitter.language.add, 'curly', { path = treesitter.parser })
    end
    if pcall(vim.treesitter.start, args.buf, 'curly') and treesitter.folds then
      vim.wo[0][0].foldmethod = 'expr'
      vim.wo[0][0].foldexpr = 'v:lua.vim.treesitter.foldexpr()'
      vim.wo[0][0].foldlevel = 99
    end
  end,
})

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
