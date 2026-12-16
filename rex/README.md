# Rex

Rex (`/Applications/Rex.app`) settings, mirrored from `ghostty/`. The `rex-app` Homebrew cask installs it. Only `.config/rex/init.lua` is linked. macOS splits terminal/muxer work between Ghostty + vtmux (`Hyper+Return`) and Rex (`Hyper+T`).

Rex keeps its settings in macOS user defaults (`com.superlogical.rex`), next to window frames, session state and update timestamps, so a tracked plist would churn. `_dotfiles_sync/rex_settings.py` owns a few keys. `--check` reports drift and `--apply` writes those keys. Everything else is left alone.

| Setting | Value | Notes / Ghostty equivalent |
|---|---|---|
| `Workspace.terminalFontName` | `GeistMono Nerd Font Mono` | `font-family` |
| `Workspace.terminalFontPointSize` | `16` | `font-size` |
| `Workspace.terminalAllowsLigatures` | `false` | `font-feature = -liga` |
| `Workspace.terminalFontSmoothing` | `true` | `font-thicken = true` (macOS) |
| `Workspace.terminalSmoothScrolling` | `true` | smooth terminal scrolling |
| `Workspace.inactivePaneFadeMode` | `text` | dims inactive pane text (`content` in Settings/actions; closest to vtmux `vtmux-pane-inactive-blend 'fg=bg/20'`; no fade strength or active-pane lift) |
| `Workspace.terminalCursorBlinkIntervalMilliseconds` | `0` | steady cursor (Ghostty default; Rex's `Off` preset) |
| `Workspace.terminalCursorBlinkUsesCustomInterval` | `false` | paired with interval `0` for Rex's `Off` preset |
| `Workspace.appearance` | `dark` | force dark appearance so `Workspace.darkThemeID` stays active |
| `Workspace.interfaceStyle` | `blendTheme` | blend window chrome with the terminal theme |
| `Workspace.paneDensity` | `comfortable` | pane padding/density |
| `Workspace.paneHeaderVisibility` | `never` | hide pane headers |
| `Workspace.showsPaneHeaders` | `false` | paired boolean for hiding pane headers |
| `Workspace.toolbarBehavior` | `onHover` | auto-hide toolbar until hover |
| `Workspace.darkThemeID` | the theme below | `theme` |
| `rex.client.remoteControl` | `true` | enable `rex` CLI remote control (`nvim` edge handoff / `mu-crew`) |
| `rex.agents.names-sessions` | `false` | disable Rex's agent auto-renamer so `mu-crew` / `muster` owns session names |

`catppuccin-mocha.rex-theme.json` is the entry Rex wrote to `Workspace.customThemes` after importing Ghostty's `Catppuccin Mocha` (Settings → Appearance, or `client.theme.import`). `--apply` adds it or replaces it by `id`, and any other custom themes stay. To re-export it after re-importing in the app:

```sh
defaults export com.superlogical.rex /tmp/rex.plist
python3 -c 'import json,plistlib; t=json.loads(plistlib.load(open("/tmp/rex.plist","rb"))["Workspace.customThemes"]); print(json.dumps(next(x for x in t if x["name"]=="Catppuccin Mocha"),indent=2))' > rex/catppuccin-mocha.rex-theme.json
```

Rex caches settings while it runs, so quit it before `dotfiles-sync --apply` and start it again afterwards.

Known issue: pi's coloured sections (tool blocks) can bleed into the blank rows between them in Rex but not in Ghostty. `rex capture --format=vt` shows those rows have no background, so Rex stores the screen correctly. Static blocks and a scripted imitation of pi's redraw both render correctly, and turning smooth scrolling off made no difference. Unresolved.

Ghostty's opacity and blur have no Rex key. The fade modes seen in the app are `off`, `surface`, `content` (stored as `text` in defaults) and `both`.

`.config/rex/init.lua` is linked to `~/.config/rex/init.lua` and holds key bindings only. Keep it small and lean on Rex's own defaults. Rex acts as a multiplexer alongside vtmux, using `cmd+b` as its one-shot leader (`mu_crew_leader`) to mirror tmux's `ctrl+b` (`prefix`) while leaving `ctrl+b` free for nested tmux panes. Run `cmd+b R` (or `rex config reload`) after a change and `rex keymap` to see what loaded.

| Key | Does | Tmux equivalent |
| --- | --- | --- |
| `ctrl+h/j/k/l` | Focus the pane left/down/up/right. If the pane runs nvim, vim or tmux, the key goes to that program instead. nvim moves between its own splits and at its edge runs `rex focus DIR` (`nvim/.config/nvim/lua/keymaps/core.lua`), the same handoff vim-tmux-navigator does for tmux | `C-h/j/k/l` |
| `cmd+g` | Flip back and forth between the last two focused locations across any tab, session, or host (`client.navigate.back`/`forward` toggle; overrides macOS Find Next) | `Hyper+G` / `prefix` + `g` |
| `cmd+b` `s` | Open `muster` session picker (`mu-crew`) | `prefix` + `s` |
| `cmd+b` `a` | Open `muster` agent picker (`mu-crew`) | `prefix` + `a` |
| `cmd+b` `g` | Same cross-host back-and-forth flip as `cmd+g` (`last_visited`) | `prefix` + `g` |
| `cmd+b` `l` | Previous window in same session (`focus_history.reverse`) | `prefix` + `l` |
| `cmd+b` `G` | Open `murmur` dash (`mu-crew`) | `prefix` + `G` |
| `cmd+b` `T` | Rename session from focused pane's cwd (`mu-crew`) | `prefix` + `T` |
| `cmd+b` `r` | Cycle horizontal split width `1/3 → 1/2 → 2/3` | `prefix` + `r` |
| `cmd+b` `R` | Reload `~/.config/rex/init.lua` (`server.config_reload`) | `prefix` + `R` |
| `cmd+b` `z` | Toggle zoom on focused pane (`session.zoom_block`) | `prefix` + `z` |

The check reads the pane's foreground process, so debrief and ramble lose their internal pane movement here: their edge handoff calls `tmux select-pane`.
