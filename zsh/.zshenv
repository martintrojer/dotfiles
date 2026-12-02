# Read by EVERY zsh, including non-interactive ones (e.g. `ssh host murmur export`).
# Keep this file minimal: it runs on every zsh invocation, including scripts.

# Homebrew on macOS (for casks/CLI tools not in Nix); ~/.local/bin added below
# takes precedence so npm -g installs (murmur, mu, museum, pi-acp) resolve first.
if [ -d "/opt/homebrew/bin" ]; then
  case ":$PATH:" in
    *":/opt/homebrew/bin:"*) ;;
    *) export PATH="/opt/homebrew/bin:/opt/homebrew/sbin:$PATH" ;;
  esac
fi

# Match the managed-system check in _dotfiles_sync/system.py.
_dotfiles_use_mise=1
case "$OSTYPE" in
  linux*)
    [[ -f /etc/NIXOS ]] && _dotfiles_use_mise=0
    ;;
  darwin*)
    for _dotfiles_system in /run/current-system /nix/var/nix/profiles/system; do
      _dotfiles_rebuild="$_dotfiles_system/sw/bin/darwin-rebuild"
      if [[ -f $_dotfiles_rebuild && -x $_dotfiles_rebuild ]]; then
        _dotfiles_use_mise=0
        break
      fi
    done
    unset _dotfiles_system _dotfiles_rebuild
    ;;
esac

# SSH commands need shims even when .zshrc is not loaded.
_dotfiles_shims="$HOME/.local/share/mise/shims"
if (( ! _dotfiles_use_mise )); then
  # A new shell can inherit shims from a shell started before Nix activation.
  path=("${(@)path:#$_dotfiles_shims}")
elif [[ -d $_dotfiles_shims ]]; then
  case ":$PATH:" in
    *":$_dotfiles_shims:"*) ;;
    *) export PATH="$_dotfiles_shims:$PATH" ;;
  esac
fi
unset _dotfiles_shims

# Locally installed binaries (npm -g prefix, cargo, uv tools, dotfiles scripts).
export NPM_CONFIG_PREFIX="$HOME/.local"
if [ -d "$HOME/.local/bin" ]; then
  case ":$PATH:" in
    *":$HOME/.local/bin:"*) ;;
    *) export PATH="$HOME/.local/bin:$PATH" ;;
  esac
fi
