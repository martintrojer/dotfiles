# Append Homebrew locations after Nix and ~/.local/bin so Nix tools take precedence.
# Use a cheap direct path append instead of `brew shellenv` during startup.

if [[ "$OSTYPE" == darwin* ]]; then
  if [ -d "/opt/homebrew/bin" ]; then
    path+=(/opt/homebrew/bin /opt/homebrew/sbin)
  elif [ -d "/usr/local/bin" ]; then
    path+=(/usr/local/bin /usr/local/sbin)
  fi
fi
