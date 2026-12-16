#!/usr/bin/env bash
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
test_root="$(mktemp -d "${TMPDIR:-/tmp}/gsmlg-neovim.XXXXXX")"
trap 'rm -rf "$test_root"' EXIT
export HOME="$test_root/home"
export DOTFILES_DIR="$repo_root"
mkdir -p "$HOME"

run_install() {
  bash "$repo_root/install.sh" >"$test_root/install.log"
}

check_link() {
  if [[ ! -L "$1" || ! "$1" -ef "$repo_root/nvim" ]]; then
    echo "Expected $1 to link to $repo_root/nvim" >&2
    exit 1
  fi
}

unset XDG_CONFIG_HOME
run_install
check_link "$HOME/.config/nvim"

export XDG_CONFIG_HOME="$test_root/custom config"
link="$XDG_CONFIG_HOME/nvim"
run_install
check_link "$link"
run_install
check_link "$link"
grep -Fq "Already linked $link -> " "$test_root/install.log"

env -i PATH="$PATH" HOME="$HOME" XDG_CONFIG_HOME="$XDG_CONFIG_HOME" \
  nvim --headless -n -i NONE -c 'lua
    assert(vim.v.errmsg == "", vim.v.errmsg)
    local init = vim.fn.stdpath("config") .. "/init.lua"
    assert(vim.fn.resolve(vim.env.MYVIMRC) == vim.fn.resolve(init))
    assert(vim.g.mapleader == "," and vim.o.ignorecase and vim.o.smartcase)
    assert(vim.bo.expandtab and vim.bo.shiftwidth == 4 and vim.bo.tabstop == 4)
    assert(not vim.o.paste)
    vim.cmd("normal ,pp")
    assert(vim.o.paste)
    vim.cmd("normal ,pp")
    assert(not vim.o.paste and vim.bo.autoindent and vim.bo.expandtab)
    local file = vim.env.HOME .. "/test file.txt"
    vim.cmd("edit " .. vim.fn.fnameescape(file))
    vim.cmd("normal! i\tfirst\rsecond")
    vim.cmd("silent normal ,w")
    assert(vim.deep_equal(vim.fn.readfile(file), { "    first", "    second" }))
    vim.bo.readonly = true
    assert(not pcall(vim.cmd, "normal ,w"))
    vim.cmd("qa!")
  ' -c 'cquit 1'

unlink "$link"
mkdir "$link"
echo "user configuration" >"$link/init.lua"
run_install
[[ ! -L "$link" ]]
grep -Fxq "user configuration" "$link/init.lua"

mv "$link" "$test_root/original"
ln -s missing-config "$link"
run_install
[[ "$(readlink "$link")" == missing-config ]]

echo "Neovim installation and startup passed."
