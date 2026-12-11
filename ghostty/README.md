# Ghostty

Ghostty is the terminal on both OSes. One shared config plus a per-OS half:

| File | Package | Linked on |
|---|---|---|
| `ghostty/.config/ghostty/config` | `ghostty` | both |
| `ghostty-linux/.config/ghostty/os.ghostty` | `ghostty-linux` | Linux |
| `ghostty-macos/.config/ghostty/os.ghostty` | `ghostty-macos` | macOS |

The shared file loads `os.ghostty` last (`config-file = ?os.ghostty`), so the OS half wins on conflicts. Shared terminal behaviour lives in `tmux/`, `zsh/`, `nvim/`; keep these files to rendering, input translation, clipboard and window creation.

## macOS

The Homebrew cask installs it. Hammerspoon binds `Hyper+Return` and `Hyper+PadEnter` to `raiseOrNewGhosttyHere`, which raises/cycles Ghostty on the current Space or triggers `File > New Window` via Accessibility (avoiding `open -na "Ghostty"`). `Hyper+T` focuses Rex.

## Linux

Installed from `nixpkgs` via `nix/modules/linux/desktop.nix`.

Sway launches plain `ghostty`, one process per window with no daemon. The floating popups (wiremix, bluetui, nmtui, btop, yazi) pass `--class=ghostty.<name>-float`; GTK rejects a class without a dot. Ghostty sets `TERMINFO` itself, so `xterm-ghostty` resolves without a system terminfo entry.

Images use the Kitty graphics protocol through tmux passthrough; Ghostty has no Sixel. yazi detects it on its own. See `docs/DECISIONS.md`, "Ghostty on Linux too", for the measurements behind the font settings and the plain-launch choice.
