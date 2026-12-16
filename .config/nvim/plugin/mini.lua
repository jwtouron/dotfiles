local augroup = vim.api.nvim_create_augroup(debug.getinfo(1, "S").source, {})

local function mini(name)
  return { src = "https://github.com/nvim-mini/mini." .. name, version = "stable" }
end

vim.pack.add(
  {
    mini("bufremove"),
    mini("hipatterns"),
    mini("pick"),
  }, { confirm = false }
)

for _, cmd in ipairs({ "delete", "wipeout" }) do
  vim.api.nvim_create_user_command(
    "B" .. cmd,
    function(arg)
      if #arg.fargs == 0 then arg.fargs = { "0" } end
      for _, a in ipairs(arg.fargs) do
        local buf_id = 0
        if a ~= "" then
          buf_id = tonumber(a) or vim.fn.bufnr(a)
          if buf_id == -1 then
            error(string.format("Invalid buffer: %s", a))
          end
        end
        require("mini.bufremove")[cmd](buf_id, arg.bang)
      end
    end,
    {
      complete = "buffer",
      nargs = "*",
      bang = true,
    }
  )
  vim.cmd.cabbr("b" .. cmd:sub(1, 1), "B" .. cmd)
end

local hipatterns = require('mini.hipatterns')
hipatterns.setup {
  highlighters = {
    -- Highlight standalone 'FIXME', 'HACK', 'TODO', 'NOTE'
    fixme = { pattern = '%f[%w]()FIXME()%f[%W]', group = 'MiniHipatternsFixme' },
    hack  = { pattern = '%f[%w]()HACK()%f[%W]',  group = 'MiniHipatternsHack'  },
    todo  = { pattern = '%f[%w]()TODO()%f[%W]',  group = 'MiniHipatternsTodo'  },
    note  = { pattern = '%f[%w]()NOTE()%f[%W]',  group = 'MiniHipatternsNote'  },

    -- Highlight hex color strings (`#rrggbb`) using that color
    hex_color = hipatterns.gen_highlighter.hex_color(),
  },
}

local pick = require("mini.pick")
pick.setup()
vim.ui.select = pick.ui_select
