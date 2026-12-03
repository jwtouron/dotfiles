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
vim.keymap.set({ "n", "x", "o" }, "<c-l>", "<Plug>(IndentWiseNextGreaterIndent)")

if not vim.g.trailing_whitespace_disabled then
  vim.api.nvim_create_autocmd("ColorScheme", {
    callback = function()
      vim.api.nvim_set_hl(0, "TrailingWhitespace", {
        sp = "#FA8072",
        undercurl = true,
        nocombine = true,
      })
    end,
  })

  vim.api.nvim_create_autocmd({ "BufWinEnter", "InsertLeave" }, {
    command = [[match TrailingWhitespace /\s\+$/]]
  })

  vim.api.nvim_create_autocmd("InsertEnter", {
    command = [[match none]],
  })
end
