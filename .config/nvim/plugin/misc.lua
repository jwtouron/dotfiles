vim.cmd.packadd('cfilter')
vim.cmd.packadd('nohlsearch')
vim.cmd.packadd('nvim.undotree')

require('vim._core.ui2').enable {}
-- require('vim._core.ui2').enable {
--   msg = {
--     target = 'cmd',
--     targets = {
--       bufwrite = 'msg',
--       echo = 'msg',
--       echomsg = 'msg',
--       lua_print = 'msg',
--       wmsg = 'msg',
--     },
--   }
-- }

vim.g.better_escape_shortcut = { 'jk', 'kj' }
vim.pack.add({ "https://github.com/nvim-zh/better-escape.vim" }, { confirm = false, })

vim.pack.add(
  {
    "https://github.com/tpope/vim-repeat",
    "https://github.com/tpope/vim-rsi",
    "https://github.com/tpope/vim-sleuth",
  }, { confirm = false }
)

vim.pack.add(
  {
    "http://github.com/jeetsukumaran/vim-indentwise",
    "http://github.com/michaeljsmith/vim-indent-object",
  }, { confirm = false }
)

vim.keymap.set({ "n", "x", "o" }, "<c-h>", "<Plug>(IndentWisePreviousLesserIndent)")
vim.keymap.set({ "n", "x", "o" }, "<c-j>", "<Plug>(IndentWiseNextEqualIndent)")
vim.keymap.set({ "n", "x", "o" }, "<c-k>", "<Plug>(IndentWisePreviousEqualIndent)")
vim.keymap.set({ "n", "x", "o" }, "<c-l>", function()
  local ns = vim.api.nvim_create_namespace('nvim.multicursor')
  if #vim.api.nvim_buf_get_extmarks(0, ns, 0, -1) > 0 then
    vim.api.nvim_buf_clear_namespace(0, ns, 0, -1)
  else
    vim.api.nvim_feedkeys(vim.keycode("<Plug>(IndentWiseNextGreaterIndent)"), "m", false)
  end
end)

if false then
if vim.fn.executable('fzf') == 1 then
  vim.ui.select = function(items, opts, on_choice)
    local formatted_items = items
    if opts.format_item then
      formatted_items = {}
      for _, item in ipairs(items) do
        table.insert(formatted_items, opts.format_item(item))
      end
    end
    vim.cmd "tabnew"
    local buf = vim.api.nvim_get_current_buf()
    local prompt = vim.fn.shellescape(opts.prompt or "Select one of:")
    local fzf_opts = ("--ansi --style=full --reverse --prompt %s"):format(prompt)
    if opts.kind == "oldfiles" then
      fzf_opts = fzf_opts .. " --exact"
    end
    local stdin = vim.fn.join(formatted_items, "\n")
    local cmd = ("cat <<'EOF' | fzf %s\n%s\nEOF"):format(fzf_opts, stdin)
    vim.fn.jobstart(cmd, {
      term = true,
      on_exit = function()
        pcall(vim.api.nvim_buf_delete, buf, { force = true })
      end
    })
    vim.cmd "set buftype=terminal | startinsert"
  end
end
end
