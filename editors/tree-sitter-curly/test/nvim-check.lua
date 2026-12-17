-- Checks the parser and the queries in Neovim (0.10 or later) without a user
-- interface.  In this directory:
--
--   cc -shared -fPIC -O2 -I src src/parser.c src/scanner.c -o curly.so
--   nvim --headless -u NONE -l test/nvim-check.lua
--
-- It puts the parser and the queries into a temporary runtime directory,
-- loads ../neovim.lua, opens the sample file of the VS Code extension and
-- reports what the highlighter does there.  The exit code is 1 if the parser
-- does not load, the sample has a syntax error, a query does not compile or
-- an expected highlight is missing.

local here = vim.fs.dirname(vim.fs.dirname(vim.fn.fnamemodify(debug.getinfo(1, 'S').source:sub(2), ':p')))
local editors = vim.fs.dirname(here)
local repo = vim.fs.dirname(editors)
local failures = 0

local function say(...)
  io.stdout:write(table.concat(vim.tbl_map(tostring, { ... }), ' ') .. '\n')
end

local function expect(what, ok)
  if not ok then
    failures = failures + 1
    say('FAILED: ' .. what)
  end
end

local function run()
  local parser = here .. '/curly.so'
  if not vim.uv.fs_stat(parser) then
    error('no curly.so in ' .. here .. ': compile it first (see the top of this file)')
  end

  -- a runtime directory as the README describes it
  local site = vim.fn.tempname()
  vim.fn.mkdir(site .. '/parser', 'p')
  vim.fn.mkdir(site .. '/queries', 'p')
  vim.uv.fs_copyfile(parser, site .. '/parser/curly.so')
  vim.uv.fs_symlink(here .. '/queries', site .. '/queries/curly')
  vim.opt.runtimepath:prepend(site)

  vim.cmd('filetype on')
  dofile(editors .. '/neovim.lua')
  vim.cmd.edit(editors .. '/vscode/test/sample.curly')
  local buf = vim.api.nvim_get_current_buf()
  say('filetype:', vim.bo[buf].filetype)
  expect('the filetype is curly', vim.bo[buf].filetype == 'curly')

  expect('the parser loads', pcall(vim.treesitter.language.add, 'curly'))
  say('parser ABI:', vim.treesitter.language.inspect('curly')._abi_version,
    '(this Neovim reads up to ' .. vim.treesitter.language_version .. ')')
  say('highlighter started by neovim.lua:', vim.treesitter.highlighter.active[buf] ~= nil)
  expect('neovim.lua starts the highlighter', vim.treesitter.highlighter.active[buf] ~= nil)

  local root = vim.treesitter.get_parser(buf, 'curly'):parse()[1]:root()
  say('sample:', root:type(), 'with', root:named_child_count(), 'children, has_error =', root:has_error())
  expect('the sample parses without an error', not root:has_error())

  for _, name in ipairs({ 'highlights', 'locals', 'folds', 'indents' }) do
    local ok, query = pcall(vim.treesitter.query.get, 'curly', name)
    expect(name .. '.scm compiles', ok and query ~= nil)
    if ok and query then
      local count, kinds = 0, {}
      for id in query:iter_captures(root, buf, 0, -1) do
        count = count + 1
        kinds[query.captures[id]] = true
      end
      say(name .. '.scm:', count, 'captures of', #vim.tbl_keys(kinds), 'kinds')
      expect(name .. '.scm captures something', count > 0)
    end
  end

  -- the captures at the first occurrence of a word on the first line that contains a text
  local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  local function at(text, word, capture)
    for row, line in ipairs(lines) do
      if line:find(text, 1, true) then
        local col = line:find(word, 1, true) - 1
        local found = vim.tbl_map(function(c) return c.capture end,
          vim.treesitter.get_captures_at_pos(buf, row - 1, col))
        say(string.format('  %-12s line %2d: @%s', word, row, table.concat(found, ' @')))
        expect(word .. ' is @' .. capture, found[#found] == capture)
        return
      end
    end
    expect('the sample has a line with ' .. text, false)
  end
  say('highlights:')
  at('export fn area', 'export', 'keyword.modifier')
  at('export fn area', 'fn', 'keyword.function')
  at('export fn area', 'area', 'function')
  at('export fn area', 'Shape', 'type')
  at('Circle(r) ->', 'Circle', 'constructor')
  at('@deprecated', 'deprecated', 'attribute')
  at('"sum ${f', 'sum', 'string')
  at('"sum ${f', 'Pair', 'constructor')
  at('/* a block', 'block', 'spell')
  at('/// A module', 'module', 'spell')
  at('let q = [sql', 'sql', 'function.macro')
  at('import Data.Map.Strict as M', 'Data', 'module')
  at('for (let x <- xs)', 'for', 'keyword.repeat')
  at('0x1F', '0x1F', 'number')
  at("show('x')", "'x'", 'character')

  -- the tracked sources of the repository
  local files = vim.fn.systemlist({ 'git', '-C', repo, 'ls-files', '*.curly' })
  local clean = 0
  local broken = {}
  for _, file in ipairs(files) do
    local text = table.concat(vim.fn.readfile(repo .. '/' .. file), '\n') .. '\n'
    if vim.treesitter.get_string_parser(text, 'curly'):parse()[1]:root():has_error() then
      broken[#broken + 1] = file
    else
      clean = clean + 1
    end
  end
  say('tracked .curly files without an error node:', clean, 'of', #files)
  for _, file in ipairs(broken) do say('  with errors: ' .. file) end

  vim.fn.delete(site, 'rf')
end

local ok, err = pcall(run)
if not ok then
  say('ERROR: ' .. tostring(err))
  failures = failures + 1
end
say(failures == 0 and 'ok' or (failures .. ' check(s) failed'))
vim.cmd(failures == 0 and 'qall!' or 'cquit!')
