# Read by EVERY zsh, including non-interactive ones (e.g. `ssh host murmur export`).
# Keep this file minimal: it runs on every zsh invocation, including scripts.

# Homebrew on macOS (for casks/CLI tools not in Nix); Nix and ~/.local/bin added
# below take precedence.
if [ -d "/opt/homebrew/bin" ]; then
  case ":$PATH:" in
    *":/opt/homebrew/bin:"*) ;;
    *) export PATH="/opt/homebrew/bin:/opt/homebrew/sbin:$PATH" ;;
  esac
fi

# Standalone Nix (e.g. Debian on bubba): non-interactive SSH skips /etc/profile
# and environment.d, so wire NIX_REMOTE and profile bin dirs here.
if [ -S "/nix/var/nix/daemon-socket/socket" ]; then
  export NIX_REMOTE=daemon
fi
for _dotfiles_nix_bin in /nix/var/nix/profiles/default/bin "$HOME/.nix-profile/bin"; do
  if [ -d "$_dotfiles_nix_bin" ]; then
    case ":$PATH:" in
      *":$_dotfiles_nix_bin:"*) ;;
      *) export PATH="$_dotfiles_nix_bin:$PATH" ;;
    esac
  fi
done
unset _dotfiles_nix_bin

# NixOS: /etc/zshenv skips set-environment when __NIXOS_SET_ENVIRONMENT_DONE
# is already set. Agent hosts (Grok, Rex) often inherit that flag with a
# replaced PATH that dropped /run/current-system/sw/bin — eza and the rest of
# systemPackages then vanish. Re-add system bins when missing.
if [ -d /run/current-system/sw/bin ]; then
  case ":$PATH:" in
    *":/run/current-system/sw/bin:"*) ;;
    *) export PATH="/run/current-system/sw/bin:$PATH" ;;
  esac
fi
if [ -d /run/wrappers/bin ]; then
  case ":$PATH:" in
    *":/run/wrappers/bin:"*) ;;
    *) export PATH="/run/wrappers/bin:$PATH" ;;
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

# mu sync folder. zshenv so SSH and other non-interactive zsh see it;
# an unset MU_SYNC_DIR turns mu sync off.
export MU_SYNC_DIR="$HOME/.local/share/mu-sync"
