# dotfiles

Personal dotfiles for Emacs, Vim, Neovim, Zsh, Git, SSH, mbsync, and msmtp.

## Install

**Back up your Vim, Git, and mail settings first.** The installer can
overwrite them. Review the destinations below before running it.

Run from the repository root. The explicit path also works for checkouts
outside the default `~/.dotfiles` location.

```sh
DOTFILES_DIR="$(pwd -P)" ./install.sh
```

| Configuration | Installer behavior |
| --- | --- |
| Emacs | Links `${XDG_CONFIG_HOME:-$HOME/.config}/emacs` to `emacs.d/`. Prints timestamped backup paths for conflicts, including legacy `~/.emacs`, `~/.emacs.el`, and `~/.emacs.d`. Removes obsolete links to this configuration. |
| Mail | Replaces `~/.mbsyncrc` and `~/.msmtprc` with symlinks. |
| Vim | Writes `vimrc/vimrcs/basic.vim` to `~/.vimrc`. |
| Neovim | Links `${XDG_CONFIG_HOME:-$HOME/.config}/nvim` to `nvim/` when the destination is absent. Existing files, directories, and symlinks are preserved. |
| Zsh | Links `~/.zshenv` and `~/.zshrc` only where each path is absent. |
| Git | Copies both `~/.gitconfig` and `~/.gitignore_global` from the repository if either differs. |
| SSH | Links `~/.ssh/config` only if the path is absent. |

The bundled Zsh files load environment overrides from `~/.zshenv.local` and
interactive settings from `~/.zshrc.local`. The SSH configuration includes
`~/.ssh/config.d/*`. If the installer skipped an existing file, check that
it loads the overrides you need.

## Oh My Zsh and Vim

The linked `~/.zshrc` locates Oh My Zsh relative to its source file.
Open a new shell to pick up changes. The default theme is `jonathan`,
and the plugin cache lives in `${XDG_CACHE_HOME:-$HOME/.cache}/oh-my-zsh`
by default.

Vim uses a copy of [basic.vim](vimrc/vimrcs/basic.vim). Compare it with
`diff -u ~/.vimrc vimrc/vimrcs/basic.vim` before replacing a local copy.
The default indent is four spaces. Use `,pp` in normal mode to toggle paste
mode. The `,w` shortcut runs `:w!` (force write).

## Neovim

Neovim loads [init.lua](nvim/init.lua) independently of Vim. It uses the
built-in `desert` theme, line numbers, four-space indentation, and smart-case
search. No plugin manager or network access is required.

| Normal-mode keys | Action |
| --- | --- |
| `,w` | Save with `:write`, respecting read-only files |
| `,pp` | Toggle paste mode |
| Space, Ctrl-Space, comma then Enter | Search forward, search backward, clear highlights |
| Ctrl-H/J/K/L | Move between splits |
| `,h`, `,l`, `,bd` | Previous buffer, next buffer, close buffer |
| `,tn`, `,t,`, `,tc`, `,to` | New tab, next tab, close tab, close other tabs |

Run `:echo $MYVIMRC` in Neovim to see the active configuration.
`./test-neovim.sh` checks installation and editing in a temporary home.

## Emacs 30.2+

The first Emacs startup bootstraps the pinned Elpaca package graph and needs
Git plus network access. Subsequent startups use the installed builds and
committed lock file without refreshing package sources.

Normal GUI startup leaves the Emacs server and Agent Editor MCP off.
Use `M-x gsmlg-server-start` for `emacsclient` or `M-x gsmlg-agent-start`
to start MCP manually. For automatic startup, enable
`gsmlg-server-autostart` and, if needed, `gsmlg-agent-autostart` in your
local Emacs configuration. MCP autostart requires a live server owned by
that Emacs process.

See [`emacs.d/README.md`](emacs.d/README.md) for prerequisites, local
configuration, server / `emacsclient` usage, the GSMLG AI Workbench
(DeepSeek setup and keybindings), tests, package maintenance, and recovery.

## Repository structure

- `emacs.d/` — Emacs 30.2+ configuration, tests, documentation, and the
  bundled Agent Editor MCP and Org Note packages
- `vimrc/` — basic and extended Vim configuration
- `nvim/` — standalone Neovim Lua configuration
- `oh-my-zsh/` — Oh My Zsh configuration and themes
- `zshenv` — portable environment defaults. Machine-local credentials remain
  outside the repository in `~/.zshenv.local`
- `gitconfig` and `gitignore_global` — Git defaults
- `ssh_config` — static include for host files under `~/.ssh/config.d/`
- `mbsyncrc` and `msmtprc` — mail transport configuration

## Test Emacs

```sh
./run-emacs-tests.sh
```

The full suite checks installer migration, startup, module loading, ERT,
lint, and both bundled packages. It compares the checkout before and after
testing, so avoid editing files during the run. For installer migration
checks alone, run `./emacs.d/tests/install-test.sh` in the repository root.
