# Yazi

Terminal file manager config lives under `yazi/.config/yazi/`.

## What it covers

- Basic navigation and help
- Visual mode and bulk operations
- Tabs and the task manager / background workers
- `fd` / `ripgrep` search
- `fzf` / `zoxide` jumps
- Repo-local custom keymaps (`c i`, `g s`, `g t`, `g l`)

## Shell overlap

- `y` launches Yazi and adopts the directory you exit from.
- `z` means zoxide in both zsh and Yazi; `Z` is the fzf jump inside Yazi.
- `g l` opens the current file in `ramble`, the same reader as the zsh `m` alias.
- `c i` and `g t` reuse the shared `clipf` and `trash` commands from `local-bin/.local/bin/`.
