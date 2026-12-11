# PATH configuration
# Also set in ~/.zshenv, but macOS /etc/zprofile (path_helper) moves that
# entry to the end, behind /usr/bin. Re-prepend via path array so typeset -U
# deduplicates cleanly.
path=("$HOME/.cargo/bin" "$HOME/go/bin" "$HOME/.local/bin" $path)

# Terminal and display
# Let the terminal emulator set TERM so tmux can detect real capabilities.
# Fall back to xterm-256color when the host terminfo is missing (e.g. SSH).
if [[ -z "$TMUX" ]] && ! infocmp "$TERM" &>/dev/null; then
  export TERM=xterm-256color
fi

# ssh carries the client's TERM across, so a local tmux session leaves us with
# TERM=tmux-256color on a host running no tmux. ssh also doesn't forward
# COLORTERM (see SendEnv in ~/.ssh/config), and the usual detection ladder
# checks COLORTERM=truecolor first, then falls back to matching TERM against
# /-256(color)?$/ -- which tmux-256color hits. So TUIs settle for 256 colors
# and quantize their palettes, even though the terminal at the far end renders
# truecolor fine. COLORTERM is what actually restores it; retitling TERM keeps
# it honest, since tmux-256color describes capabilities tmux is not here to
# provide.
if [[ -n "$SSH_CONNECTION" && -z "$TMUX" && "$TERM" == (tmux|screen)* ]]; then
  export TERM=xterm-256color
  export COLORTERM=truecolor
fi

export CLICOLOR=1

# Cursor Agent CLI: keep the subscription login in ~/.cursor/auth.json (0600)
# instead of the macOS login keychain. Not a secret, so it stays tracked.
export AGENT_CLI_CREDENTIAL_STORE=file

# Editor configuration
export EDITOR=nvim
export VISUAL=nvim

# History configuration
export HISTCONTROL=ignoredups:erasedups
export HISTFILESIZE=1048576
export HISTSIZE=1048576

# GPG configuration
[[ -n "${TTY:-}" ]] && export GPG_TTY="$TTY"

# MU_SYNC_DIR is set in ~/.zshenv so non-interactive zsh (SSH) sees it too.

# Silence direnv's normal load/export chatter (RPROMPT shows the direnv glyph;
# errors still print).
export DIRENV_LOG_FORMAT=""

# debrief runs git often; bypass any slower git wrapper on PATH when
# /usr/bin/git exists (NixOS has no /usr/bin/git and uses git from PATH).
[[ -x /usr/bin/git ]] && export DEBRIEF_GIT=/usr/bin/git

# PAGER and LESS configuration (requires PATH to be fully configured)
bat_cmd=""
if command -v bat >/dev/null 2>&1; then
  bat_cmd="bat"
elif command -v batcat >/dev/null 2>&1; then
  bat_cmd="batcat"
fi

if [ -n "$bat_cmd" ]; then
  export PAGER="$bat_cmd"
  export MANPAGER="sh -c 'col -bx | $bat_cmd -l man -p'"
  export MANROFFOPT="-c"
fi
