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

exec "$cmd" -u NONE -i NONE \
    -c "source $HOME/.config/kitty/scrollback_pager.vim" -
