# Linux-only shell tweaks. Sourced early from .zshrc (like os-darwin.zsh)
# before the modular ~/.zsh/*.zsh load.

# Electron on Wayland/X11: prefer the compositor's Ozone backend.
export ELECTRON_OZONE_PLATFORM_HINT=auto
