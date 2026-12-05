# Tmux learning guide

This guide covers the conventions, bindings, pickers, and status helpers from
[`tmux/README.md`](../tmux/README.md). `tmux/.tmux.conf` defines the interface,
with supporting scripts in `tmux/.config/tmux/scripts/`.

## Core model

The setup stays close to stock tmux: one prefix, one server,
sessions/windows/panes, native UI, top status bar, and sensible defaults for
clipboard, mouse, focus events, and history.

- `Ctrl`+`b` stays the prefix
- Windows and panes are 1-indexed
- Status bar lives at the top
- Mouse, OSC52 clipboard passthrough, focus events, and true color all on
- `detach-on-destroy off` keeps you inside the tmux server when windows
  disappear
- **Session** = top-level workspace; **window** = tab; **pane** = split
- The repo prefers rebuilding sessions quickly instead of restoring snapshots
- The status bar, popups, menus, prompts, and choose-tree surfaces are all
  styled directly in `.tmux.conf` with Catppuccin Mocha colors, no theme plugin

```quiz
[[questions]]
q = "What is the tmux prefix in this config?"
options = ["`Ctrl`+`a`", "`Ctrl`+`b`", "`Ctrl`+`Space`"]
answer = 1
why = "The config keeps stock tmux prefix behavior on `Ctrl`+`b`."

[[questions]]
q = "Where does the status bar live?"
options = ["Bottom", "Hidden by default", "Top"]
answer = 2
why = "The status bar is explicitly set to the top."

[[questions]]
q = "What index do windows and panes start at?"
options = ["0", "1", "2"]
answer = 1
why = "Both `base-index` and `pane-base-index` are set to 1."
```

## Session and navigation bindings

These bindings open and switch sessions:

- `prefix`+`s` — `muster` picker popup (pinned + live + zoxide + scan)
- `prefix`+`S` — tmux's built-in session tree, sorted by name
- `prefix`+`g` — jump to the last session via `muster`
- `prefix`+`T` — create or switch to a session rooted at the current pane path
- `prefix`+`u` — toggle between a workspace and its `mu-*` workstream sessions (likely counterpart first, then recent activity)
- `prefix`+`R` — reload `~/.tmux.conf`
- `prefix`+`w` — tmux's built-in session-window tree picker
- click the left status session block to open the session picker

`muster` ([muster](https://github.com/mu-crew/muster), an npm package whose keys `mu-crew.conf` binds) is the opinionated picker; `choose-tree` is tmux's native
universal picker. Both earn their place.

```quiz
[[questions]]
q = "Which binding opens the `muster` picker popup?"
options = ["`prefix`+`s`", "`prefix`+`S`", "`prefix`+`F`"]
answer = 0
why = "Lowercase `s` is the `muster` picker popup."

[[questions]]
q = "Which binding switches to the last session via `muster`?"
options = ["`prefix`+`g`", "`prefix`+`G`", "`prefix`+`w`"]
answer = 0
why = "The easy last-session key is `prefix`+`g`."

[[questions]]
q = "Which binding reloads `~/.tmux.conf`?"
options = ["`prefix`+`r`", "`prefix`+`R`", "`prefix`+`Ctrl`+`r`"]
answer = 1
why = "Uppercase `R` is reserved for reloading the tmux config (lowercase `r` cycles pane width)."
```

## Pane and window management

Splits inherit the current pane path, arrows mirror sway-style movement, and
two dedicated binds cover the difference between *pulling* a pane out and
*moving* it somewhere else.

- `prefix`+`"` — split vertically (inherits `#{pane_current_path}`)
- `prefix`+`%` — split horizontally (inherits `#{pane_current_path}`)
- `prefix`+`c` — new window (inherits `#{pane_current_path}`)
- `prefix`+`arrow` — focus pane in that direction
- `prefix`+`Shift`+`arrow` — swap pane with the directional neighbor
- `prefix`+`r` — cycle pane width through 1/3 → 1/2 → 2/3
- `prefix`+`!` — pull the current pane out into a new one-pane window
- `prefix`+`M` — choose a target window/pane and insert this pane there as a split
- `Ctrl`+`h` / `Ctrl`+`j` / `Ctrl`+`k` / `Ctrl`+`l` — focus the pane left / down / up / right (no prefix) via `christoomey/vim-tmux-navigator`. The same chord steps between Neovim splits *and* tmux panes: hopping out of an `nvim` window into the next tmux pane (or back in) uses one motion, with no prefix and no mental mode-switch.

```quiz
[[questions]]
q = "Which binding moves the current pane into a chosen target window or pane as a split?"
options = ["`prefix`+`!`", "`prefix`+`M`", "`prefix`+`m`"]
answer = 1
why = "Uppercase `M` runs the move-pane picker and inserts the pane into the chosen destination."

[[questions]]
q = "Which binding breaks the current pane out into a new window?"
options = ["`prefix`+`!`", "`prefix`+`w`", "`prefix`+`c`"]
answer = 0
why = "Think of `!` as *pull this pane out*."

[[questions]]
q = "Which binding cycles pane width between 1/3, 1/2, and 2/3?"
options = ["`prefix`+`R`", "`prefix`+`r`", "`prefix`+`|`"]
answer = 1
why = "Lowercase `r` is the resize-cycle binding."

[[questions]]
q = "How do you move focus between a Neovim split and the next tmux pane?"
options = [
  "`prefix`+arrow, then repeat from inside Neovim with `Ctrl`+`w` motions",
  "`Ctrl`+`h/j/k/l` (no prefix) — `vim-tmux-navigator` makes one chord work across nvim splits and tmux panes",
  "You have to leave Neovim first; tmux can't see nvim splits",
]
answer = 1
why = "`christoomey/vim-tmux-navigator` bridges nvim and tmux so `Ctrl`+`h/j/k/l` flows seamlessly into and out of nvim panes without the prefix."
```

## Pickers and overlays

Different pickers solve different problems: text visible in panes, tmux
objects, clipboard buffers, annotated keybindings, and the standard
session/window tree.

- `prefix`+`Tab` — `tmux-fingers-rs` hint picking on visible text
- typing the shown hint copies the match to clipboard and tmux buffer; `Shift`
  on the final hint character copies *and* pastes immediately into the active
  pane (the primary action this config is tuned for)
- `prefix`+`F` — open `tmux-fzf`
- `prefix`+`w` — native session-window tree picker
- `prefix`+`v` — clipboard history
- `prefix`+`Ctrl`+`g` — repo cheatsheet popup. Derived from
  `tmux list-keys -T prefix -N`, so any new named binding shows up automatically.

```quiz
[[questions]]
q = "Which binding starts `tmux-fingers-rs` on visible pane content?"
options = ["`prefix`+`Tab`", "`prefix`+`F`", "`prefix`+`f`"]
answer = 0
why = "`Tab` launches `tmux-fingers-rs`; type the hint to copy, or `Shift`+hint to copy and paste back into the active pane."

[[questions]]
q = "Which binding opens `tmux-fzf`?"
options = ["`prefix`+`f`", "`prefix`+`F`", "`prefix`+`w`"]
answer = 1
why = "Uppercase `F` is reserved for `tmux-fzf`."

[[questions]]
q = "Which binding opens the repo cheatsheet popup?"
options = ["`prefix`+`Ctrl`+`g`", "`prefix`+`g`", "`prefix`+`?`"]
answer = 0
why = "The cheatsheet lives on `prefix`+`Ctrl`+`g` to avoid colliding with more common keys."
```

## Copy mode

The in-tmux text workspace: scroll, search, select, copy. `mode-keys vi`
is set, so vim muscle memory carries over.

- mouse scroll up enters copy mode (because `mouse on`); `prefix`+`[` is the keyboard equivalent; `q` or `Escape` to exit
- `h` `j` `k` `l` step; `w` `b` `e` word; `{` `}` paragraph
- `Ctrl`+`u` / `Ctrl`+`d` half page; `Ctrl`+`b` / `Ctrl`+`f` full page
- `g` / `G` top / bottom of scrollback; `H` `M` `L` top/middle/bottom of viewport
- `/foo` forward search, `?foo` backward, `n` / `N` to repeat
- `v` begin selection; `Ctrl`+`v` toggle rectangle; `y` copy and exit
- `Alt`+`Up` / `Alt`+`Down` jump to previous / next shell prompt (needs OSC 133 markers; emitted by `zsh/.zsh/tools.zsh`)
- copies land in the system clipboard via `tmux-yank` + `set-clipboard on`
- inspect every binding with `tmux list-keys -T copy-mode-vi`

```quiz
[[questions]]
q = "How do you enter copy mode?"
options = [
  "Only with `prefix`+`[`",
  "Either `prefix`+`[` or scrolling up with the mouse",
  "Only by binding it manually first",
]
answer = 1
why = "`mouse on` makes scroll-up enter copy mode automatically; `prefix`+`[` is the keyboard equivalent."

[[questions]]
q = "What do `Ctrl`+`u` and `Ctrl`+`d` do in copy mode?"
options = [
  "Undo and redo the last selection",
  "Half page up and half page down",
  "Switch to the previous and next session",
]
answer = 1
why = "They're the standard vi half-page motions, available because `mode-keys vi` is set."

[[questions]]
q = "What do `Alt`+`Up` and `Alt`+`Down` do in copy mode?"
options = [
  "Move the cursor one line up or down",
  "Jump to the previous or next shell prompt (when OSC 133 markers are emitted)",
  "Resize the current pane vertically",
]
answer = 1
why = "They navigate scrollback by command boundary instead of by lines, complementing `Ctrl`+`u`/`Ctrl`+`d` scrolling."
```

## Status bar and agent attention

The bar tries to surface only the high-signal state: current session,
active-pane-derived window labels, prefix state, AI attention, CPU, RAM, host,
and uptime.

- **Left:** filled session block
- **Center:** merged window labels derived from the active pane, with inline
  agent glyphs when a window wants attention
- **Right:** boxed `PREFIX` and agent segment (robot + urgency-ordered glyphs),
  then CPU, RAM, host, uptime
- murmur owns agent state across every peered machine;
  [mu-crew/dotfiles](https://github.com/mu-crew/dotfiles) paints and binds it,
  and this config places and themes it
- `prefix`+`a` opens the `muster` agents jump view
- `murmur dash` is the live cards + glance view; `prefix`+`G` goes back to it
- `prefix`+`C-m` toggles murmur's side panel
- `done` / `error` attention clears automatically when you focus the pane
  (handled in-process by vtmux via OSC 7501)

```quiz
[[questions]]
q = "Which binding opens the agent jump list?"
options = ["`prefix`+`a`", "`prefix`+`A`", "`prefix`+`!`"]
answer = 0
why = "Lowercase `a` opens the `muster` agents view."

[[questions]]
q = "What does a window glyph of `!` mean?"
options = [
  "The pane is zoomed",
  "TPM needs an update",
  "An agent in that window is blocked / needs attention",
]
answer = 2
why = "Window glyphs come from vtmux's native OSC 7501 `#{window_program_state}` format."

[[questions]]
q = "Which tool owns agent state?"
options = [
  "a script in the tmux package",
  "murmur, installed separately",
  "tmux itself, via a built-in option",
]
answer = 1
why = "murmur owns behaviour and aggregates across machines; mu-crew/dotfiles holds the tmux wiring."
```

## Persistence, muster config, and TPM

The repo avoids full session restore. Instead, it optimizes recreation:
pinned sessions in muster's config, quick attach/create flows, and TPM for plugin
lifecycle.

- No save/restore plugin for tmux layout state
- `muster` recreates sessions quickly; Neovim shada, zsh history, and agent-native
  session stores cover the state that actually matters
- pinned sessions live in `~/.config/muster/config.toml` (the `muster` package)
- inside the `muster` picker: `Ctrl`+`c` filters to configured sessions only;
  `Ctrl`+`t` shows live tmux sessions; `Ctrl`+`x` shows zoxide entries;
  `Ctrl`+`f` runs the fallback `fd` scan
- fzf defaults to `--exact` (literal substring match); prefix a query
  token with `'` to opt back into fuzzy matching for that token. Set
  `fzf_exact = false` in the muster config to turn the toggle off globally.
- `live_session_threshold = N` in the muster config opens the picker on the live
  view instead of the merged view when there are >= N live tmux sessions;
  default `0` keeps the previous always-merged behavior
- `./dotfiles-sync --apply` clones TPM and mu-crew/dotfiles at pinned refs
- `prefix`+`I` — install plugin entries (TPM)
- `prefix`+`U` — update plugins
- `prefix`+`Alt`+`u` — uninstall removed plugins

```quiz
[[questions]]
q = "Where do pinned `muster` sessions live?"
options = [
  "`~/.tmux/muster.conf`",
  "`~/.config/muster/config.toml`",
  "`~/.config/tmux/tms.toml`",
]
answer = 1
why = "muster reads `~/.config/muster/config.toml`, linked from the `muster` package."

[[questions]]
q = "Which key installs all TPM plugin entries after a fresh setup?"
options = ["`prefix`+`I`", "`prefix`+`P`", "`prefix`+`U`"]
answer = 0
why = "TPM uses `prefix`+`I` for install."

[[questions]]
q = "Which statement matches the repo's tmux philosophy?"
options = [
  "Restore every pane layout after reboot",
  "Keep sessions disposable and recreate them cheaply",
  "Disable shell history and rely on tmux scrollback",
]
answer = 1
why = "The setup prefers disposable sessions and fast recreation over magic restoration."
```
