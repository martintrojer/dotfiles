# Dotfiles Repository

Deploys with its own symlink planner (`_dotfiles_sync/link.py`, no GNU Stow). Top-level directories mirror `$HOME` except:

- `nix/` — shared NixOS + `nix-darwin` + standalone CLI flake (`linuxpc`, `macmini`, `macbookair`, `bubba`)
- `skills/`, `pi/` — shared agent source trees (`~/.agents/skills/`, `~/.pi/agent/extensions/`)
- `dotfiles-sync`, `_dotfiles_sync/` — repo control plane

## Search

Important paths are hidden; use hidden-aware search:
- `rg --files --hidden -g '!.git' -g '!.jj'`
- `rg --hidden -g '!.git' -g '!.jj' <pattern>`

## Rules

- **Format first, then check once:** run formatters inside `nix develop` (`make format-python`, `make format-lua`, `make format-prettier`, `make format-nix`) before running `nix develop --command make check-all` (or a focused `check-*` target). Prettier covers `*.ts`, `*.json`, `*.jsonc`, `*.css` only — keep Markdown compact and readable raw.
- **Paths & linking:** mirror `$HOME` one-to-one. Never-link patterns go in `NAME_PATTERNS` (`_dotfiles_sync/ignore.py`); opaque directory bundles go in `BUNDLE_DIRS` (`_dotfiles_sync/inventory.py`). Keep `ssh/.ssh/config` secret-free.
- **Tool docs stay local:** put tool-specific docs in `<tool>/README.md`, not root `README.md`.
- **Shell vs Python:** rewrite non-trivial shell scripts in Python (smells: `declare -g`, multi-level scope juggling, `>50` lines of logic, real data structures). Bash is for thin dispatch.
- **OS conditionals at boundaries:** branch in package selection, bootstrap scripts, or OS-specific sourced files — not inside shared user-facing config.
- **No duplicate or speculative helpers:** check existing helpers and shell history before adding aliases/scripts.
- **Tests are bug-driven:** write a test when a script can fail silently; confirm it fails on the bug before committing. See `docs/DECISIONS.md`.

## Pointers

- `docs/SETUP.md` — install, update, and local toolchain gates.
- `docs/THEME.md` — shared Catppuccin Mocha palette and glyph tokens.
- `skills/README.md` — read *Zen Of These Skills* and *Sync procedure* before adding/removing a skill (`mu3` owns multi-agent orchestration in T3 Code).
- Package docs: `tmux/README.md`, `sway/README.md`, `fuzzel/README.md`, `pi/README.md`, `nix/README.md`.
- Sway window ops use `swaymsg`. All test suites run under `make check-all`.
