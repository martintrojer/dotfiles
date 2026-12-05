# _dotfiles_sync

Repo-specific control plane behind [`../dotfiles-sync`](../dotfiles-sync).

This is a repo-specific tool, not a generic dotfiles framework. It keeps the `dotfiles-sync` bootstrap logic in plain Python modules under `_dotfiles_sync/` without claiming that the code applies to arbitrary repos. [`../docs/DECISIONS.md`](../docs/DECISIONS.md) explains why `_dotfiles_sync/` uses this module split and avoids a DSL.

## Scope

The control plane owns:

- Symlink planning, apply and check
- OS/distro scope selection
- Conflict handling and backlink checks
- Pinned third-party clones (zsh plugins, TPM, `mu-crew/dotfiles`)
- Per-package link mode (`skills/` links each skill as one bundle; everything else per-leaf)

It does not own:

- Top-level packages such as `zsh/`, `nvim/`, `tmux/`, `skills/`, and `pi/`
- The `nix/` flake (`nix/README.md`), which owns OS packages, fonts, and macOS Homebrew casks

## Module map

- `cli.py`: argument parsing, top-level flow, task dispatch, and post-apply hints
- `config.py`: shared constants and check/apply task policy
- `inventory.py`: package inventory, grouping, and selection
- `pins.py`: pinned clone refs and destinations
- `system.py`: OS detection and active scope selection
- `link.py`: link states, per-leaf and bundle walks, and apply logic
- `ignore.py`: the shared rules for paths that never link into `$HOME`
- `sync.py`: conflict, `--ignore`, backup, check, and apply policy
- `repo_checks.py`: package coverage and repo file walk
- `private_env.py`: accidental secrets and private-endpoint assignments in the repo
- `managed_links.py`: `$HOME` symlink prune and backlink audit
- `integration_checks.py`: external drift checks for zsh plugins, TPM (`@plugin` checkouts), `mu-crew/dotfiles`, `murmur`, and `mise` tools
- `npm_globals.py`: offline check and apply for `npm/globals.txt` under `$HOME/.local`
- `json_keys.py`: check/apply helper plus owned keys for `~/.pi/agent/settings.json` and `~/.cursor/cli-config.json`
- `osc7501_hooks.py`: temporary `$HOME/.local/share/mu-crew-dotfiles/cursor/osc7501` entries merged into `~/.cursor/hooks.json` (the bridge lives in `mu-crew/dotfiles`; remove once Cursor Agent ships native OSC 7501)
- `rex_settings.py`: keys and the custom theme this repo owns in Rex's macOS defaults (`com.superlogical.rex`)
- `external.py`: pinned third-party clone management for zsh plugins, TPM, and `mu-crew/dotfiles`
- `render_theme.py`: renders `docs/palette.toml` and `docs/glyphs.toml` into `THEME BEGIN..END` regions and audits unmanaged hex values
- `model.py`: typed dataclasses and shared aliases

## Design rules

- Keep abstractions boring and explicit.
- Prefer plain functions and typed data over framework-y indirection.
- Keep repo-specific facts in `inventory.py`, `pins.py`, or `config.py`; do not hide them in control flow.
- If a concern only exists because of one external integration (TPM, Pi auto-discovery), say so plainly in code and docs.
- If a split would only create a fake reusable layer, do not do it.

## Operator commands

From the repo root:

```bash
./dotfiles-sync --check                  # check everything for the active OS/distro
./dotfiles-sync --apply                  # apply everything for the active OS/distro
./dotfiles-sync --check zsh tmux         # check just these packages
./dotfiles-sync --apply nvim             # apply just this package
```

`--apply` finishes with the same pass `--check` runs. Anything its apply steps could not fix, such as a conflict, a missing TPM plugin or a stale link, is reported the same way, and both modes exit 1 when a problem is left.

Rule for new checks: add the check to `run_check_tasks` and it runs in both modes. Add an apply step only when the fix is safe to automate.

## Quality bar

From the repo root, `make check-python` runs `ruff`, `ty`, and `py_compile` on every Python file in the repo. Run it before sending a change. On Nix hosts the root `flake.nix` dev shell supplies the pinned toolchain; on non-Nix hosts `mise` supplies it (see *Pinned toolchain* in [`../docs/SETUP.md`](../docs/SETUP.md)).
