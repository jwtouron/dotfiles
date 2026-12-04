if has("unnamedplus") == 1
  set clipboard=unnamedplus
else
  set clipboard=unnamed
end

nnoremap q ZQ

set nomodified nolist
set statusline=%=[SCROLLBACK]\ \ 

set termguicolors
highlight StatusLine guifg=#eeeeee guibg=#7f007f gui=NONE cterm=NONE term=NONE

exe prevnonblank("$")
