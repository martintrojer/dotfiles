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

# Locally installed binaries (npm -g prefix, cargo, uv tools, dotfiles scripts).
export NPM_CONFIG_PREFIX="$HOME/.local"
if [ -d "$HOME/.local/bin" ]; then
  case ":$PATH:" in
    *":$HOME/.local/bin:"*) ;;
    *) export PATH="$HOME/.local/bin:$PATH" ;;
  esac
fi
