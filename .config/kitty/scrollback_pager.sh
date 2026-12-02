#!/bin/sh

if command -v nvim >/dev/null; then
    cmd=nvim
elif command -v vim >/dev/null; then
    cmd=vim
elif command -v vi >/dev/null; then
    cmd=vi
fi

if [ -z "$cmd" ]; then
    echo "No editor found" 1>&2
    exit 1
fi

cat | "$cmd" --cmd \
    'if has("unnamedplus") | set clipboard=unnamed | else | set clipboard=unnamed | end' \
    +'set eventignore=FileType' \
    +'nnoremap q ZQ' \
    +'set nomodified nolist' \
    +'set nonumber norelativenumber' \
    +'set statusline=[SCROLLBACK]' \
    +'exe prevnonblank("$")' \
    -
