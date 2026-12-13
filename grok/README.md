# Grok

Grok Build CLI settings and hooks. Nothing in this package is symlinked;
`dotfiles-sync` manages `~/.grok/config.toml`, OSC 7577 hooks, and the agent
host's `~/.cursor/cli-config.json` keys this repo owns.

## Binary (unified CLI)

Not from Nix — nixpkgs `grok-build` is still legacy 1.x. `dotfiles-sync --apply`
idempotently installs the vendor unified 2.x CLI when
`~/.grok/bin/agent-host` + `~/.local/bin/grok` are missing:

```bash
./dotfiles-sync --apply grok
grok login --device-code   # headless / remote (bubba)
# or: grok login           # local browser
grok --version             # want 2.… [unified]
```

Day-to-day updates: `grok update` (self-updater). `--ignore grok-cli` skips the
install check/apply.

`~/.grok/config.toml` stays the CLI's file. It holds model choices and other
session preferences, so a tracked copy would churn whenever Grok writes to it.
This repo owns keys in `_dotfiles_sync/grok_config.py` (`GROK_CONFIG`):

- `models.default = "default"` — Auto router on the Cursor/unified route
  (`"auto"` is not a valid id and falls back to a concrete model)
- `cli.channel = "unified"` / `cli.installer = "internal"` and
  `cli.channels.unified` (binary + sources) — required for `grok update`
- `ui.theme = "terminal"`
- `ui.multiline_default = false` / `ui.page_flip_on_send = false`
- `ui.permission_mode = "always-approve"`
- `ui.turn_token_count = true`
- `ui.notifications.program_status = "on"` — emit native OSC 7501 inside tmux
  (where `auto` skips the terminal support probe)
- `keys.vim = "all"`
- `paths.extra_rule_dirs = ["~/.pi/agent"]` — load shared global `AGENTS.md` (e.g. `ntfy-ping`) from `pi/.pi/agent/` without duplicating it

`--check` reports drift; `--apply` merges those keys in and leaves the rest
alone (such as `[models]`). A machine with no `config.toml` yet gets a file
containing only the owned keys; the CLI fills its defaults on the next launch.

## Agent host (`~/.cursor/cli-config.json`)

Grok Build still reads Cursor's cli-config path for tool approval and git
attribution. Owned keys in `_dotfiles_sync/grok_cli_config.py`:

- `approvalMode: "unrestricted"` — Run Everything (same as `--force` / `--yolo`)
- `attribution.attributeCommitsToAgent` / `attributePRsToAgent`: `false` — no
  Co-authored-by / agent PR attribution injection

`--ignore grok-cli-config` skips the check/apply.

`_dotfiles_sync/osc7577_hooks.py` merges
`$HOME/.local/share/mu-crew-dotfiles/grok/osc7577` into `~/.grok/hooks/hooks.json`
without touching hooks registered by `muzzle` or `museum`. The bridge
itself (and its tests) lives in `mu-crew/dotfiles` (`grok/osc7577`), cloned by
`dotfiles-sync` at the pin in `_dotfiles_sync/pins.py`. When `$OSC7577_TOKEN` is
set, it emits signed OSC 7577 resume records on `SessionStart` /
`UserPromptSubmit` and clears them on `SessionEnd`. Remove
`_dotfiles_sync/osc7577_hooks.py` once Grok ships native OSC 7577 support.
