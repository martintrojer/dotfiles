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

# Match the managed-system check in _dotfiles_sync/system.py. The Darwin
# system profile can exist even if the /run/current-system link is missing.
_dotfiles_use_mise=1
if [[ ( $OSTYPE == linux* && -e /etc/NIXOS ) ||
      ( $OSTYPE == darwin* && ( -e /run/current-system || -e /nix/var/nix/profiles/system ) ) ]]; then
  _dotfiles_use_mise=0
fi

# SSH commands need shims even when .zshrc is not loaded.
if (( _dotfiles_use_mise )) && [[ -d "$HOME/.local/share/mise/shims" ]]; then
  case ":$PATH:" in
    *":$HOME/.local/share/mise/shims:"*) ;;
    *) export PATH="$HOME/.local/share/mise/shims:$PATH" ;;
  esac
fi

# Locally installed binaries (npm -g prefix, cargo, uv tools, dotfiles scripts).
export NPM_CONFIG_PREFIX="$HOME/.local"
if [ -d "$HOME/.local/bin" ]; then
  case ":$PATH:" in
    *":$HOME/.local/bin:"*) ;;
    *) export PATH="$HOME/.local/bin:$PATH" ;;
  esac
fi
