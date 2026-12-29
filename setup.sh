#!/usr/bin/env bash
set -euo pipefail

REPO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
DOTFILES_DIR="${REPO_DIR}/dotfiles"

link_file() {
    local src="$1"
    local dst="$2"
    local parent
    parent="$(dirname "$dst")"

    if [ -L "$parent" ] && [ ! -e "$parent" ]; then
        rm "$parent"
        echo "Removed broken symlink: $parent"
    fi

    mkdir -p "$parent"

    if [ -L "$dst" ] && [ "$(readlink -f "$dst")" = "$(readlink -f "$src")" ]; then
        echo "Already linked: $dst -> $src"
        return
    fi

    if [ -e "$dst" ] || [ -L "$dst" ]; then
        local backup="${dst}.bak.$(date +%Y%m%d%H%M%S)"
        mv "$dst" "$backup"
        echo "Backed up existing $dst -> $backup"
    fi

    ln -s "$src" "$dst"
    echo "Linked: $dst -> $src"
}

setup_bash_aliases() {
    local src="${DOTFILES_DIR}/bash_aliases"
    local dst="${HOME}/.bash_aliases"

    if [ -L "$dst" ] && [ "$(readlink -f "$dst")" = "$(readlink -f "$src")" ]; then
        echo "Already linked: $dst -> $src"
        return
    fi

    if [ -L "$dst" ] && [ ! -e "$dst" ]; then
        rm "$dst"
        echo "Removed broken symlink: $dst"
    fi

    if [ -e "$dst" ]; then
        if ! grep -Fq "$src" "$dst" 2>/dev/null; then
            printf '\n# Load sys-setup aliases\n[ -f "%s" ] && . "%s"\n' "$src" "$src" >> "$dst"
            echo "Added source line for $src to existing $dst"
        else
            echo "$dst already sources $src"
        fi
    else
        ln -s "$src" "$dst"
        echo "Linked: $dst -> $src"
    fi
}

setup_bash_aliases
link_file "${DOTFILES_DIR}/emacs.d/init.el" "${HOME}/.emacs.d/init.el"
link_file "${DOTFILES_DIR}/gitconfig"     "${HOME}/.gitconfig"

BASHRC="${HOME}/.bashrc"
if ! grep -q '\.bash_aliases' "$BASHRC" 2>/dev/null; then
    printf '\n# Load personal aliases\n[ -f ~/.bash_aliases ] && . ~/.bash_aliases\n' >> "$BASHRC"
    echo "Added ~/.bash_aliases source line to $BASHRC"
else
    echo "$BASHRC already references ~/.bash_aliases"
fi
