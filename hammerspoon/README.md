# Hammerspoon

macOS window/app automation lives in `hammerspoon/.hammerspoon/init.lua`.

## Interactive guide

For a walkthrough with quizzes, see
[`../guides/HAMMERSPOON.md`](../guides/HAMMERSPOON.md). Run `make serve-guides`
from the repo root to open it in a browser.

## What it covers

- Hyper-key window size cycles centered on `Q/R/W` (with `E/X` for top/bottom)
- `H/J/K/L` directional focus and `G` window back-and-forth on the current Space
- A trimmed app launcher/focus set aligned with sway where it makes sense (`B/C/T/Y/M`)
- Finder and Ghostty focus/creation on the current Space (`Y` and `Return`/`PadEnter`)
- The `F1` help overlay, which mirrors sway's `mod+F1`. The `/` key is not used
  because macOS routes `Hyper+/` (`Cmd+Shift+/`) to the Help menu

## macOS terminal policy

- `Hyper+T`: focus/launch Rex (T-Rex).
- `Hyper+Return` / `Hyper+PadEnter`: raise (or cycle) a Ghostty window on the current Space; if none exists here, open a new Ghostty window on the current Space via `File > New Window` (no Space swoosh, single Dock icon).

## Model

- The current-space-aware window cycling model
