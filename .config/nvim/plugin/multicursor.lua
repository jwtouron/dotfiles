local function place_cursors(pattern, line1, line2)
  local ns = vim.api.nvim_create_namespace('nvim.multicursor')
  for i, m in ipairs(vim.fn.matchbufline('%', pattern, line1, line2)) do
    if i == 1 then
      vim.fn.cursor(m.lnum, m.byteidx+1)
    else
      vim.api.nvim_buf_set_extmark(0, ns, m.lnum - 1, m.byteidx, {})
    end
  end
  vim.opt_local.follow = true
end

vim.keymap.set("x", "Q", function()
  -- Leave Visual mode so '< and '> refer to the current selection.
  vim.cmd.normal({ vim.keycode("<Esc>"), bang = true })
  local pattern = vim.fn.getreg()
  local line1 = vim.api.nvim_buf_get_mark(0, "<")[1]
  local line2 = vim.api.nvim_buf_get_mark(0, ">")[1]
  place_cursors(pattern, line1, line2)
end)

vim.api.nvim_create_user_command(
  "MC",
  function(arg)
    place_cursors(arg.args, arg.line1, arg.line2)
  end,
  {
    nargs = 1,
    range = true,
  }
)
