# Slim zshrc, no framework. Pillar #2 (builtins first), #3 (every line
# understood), #4 (each piece earns its place). The only third-party
# code is zsh-autosuggestions and zsh-syntax-highlighting, cloned into
# ~/.local/share/zsh-plugins/<name>/ at pinned versions by
# dotfiles-sync --apply.
#
# Replaces oh-my-zsh + 15 plugins; see docs/DECISIONS.md § oh-my-zsh for the
# audit.

# ----------------------------------------------------------------------
# Path / fpath hygiene
# ----------------------------------------------------------------------
typeset -U path fpath

# Re-prepend standalone Nix profile bins before compinit and ~/.zsh/*.zsh
# (Debian /etc/zsh/zprofile sources /etc/profile and resets PATH on login shells).
# Skip inside nix develop / nix shell so the profile never shadows devShell tools.
if [[ -z "${IN_NIX_SHELL:-}" ]]; then
  for _dotfiles_nix_bin in /nix/var/nix/profiles/default/bin "$HOME/.nix-profile/bin"; do
    [[ -d "$_dotfiles_nix_bin" ]] && path=("$_dotfiles_nix_bin" $path)
  done
  unset _dotfiles_nix_bin
fi

# Plugin completion dirs need to be on fpath BEFORE compinit runs.
# ZSH_PLUGINS_DIR mirrors _dotfiles_sync/pins.py's ZSH_PLUGINS_DEST.
ZSH_PLUGINS_DIR="$HOME/.local/share/zsh-plugins"
fpath=(
  $ZSH_PLUGINS_DIR/zsh-autosuggestions
  $ZSH_PLUGINS_DIR/zsh-syntax-highlighting
  $fpath
)

# ----------------------------------------------------------------------
# OS-specific bootstrap (must precede compinit so PATH is final)
# ----------------------------------------------------------------------
[[ "$OSTYPE" == darwin* ]] && [[ -f "$HOME/.zsh/homebrew.zsh" ]] && source "$HOME/.zsh/homebrew.zsh"
[[ "$OSTYPE" == darwin* ]] && [[ -f "$HOME/.zsh/os-darwin.zsh" ]] && source "$HOME/.zsh/os-darwin.zsh"
[[ "$OSTYPE" == linux* ]] && [[ -f "$HOME/.zsh/os-linux.zsh" ]] && source "$HOME/.zsh/os-linux.zsh"

# ----------------------------------------------------------------------
# History
# ----------------------------------------------------------------------
HISTFILE="$HOME/.zsh_history"
HISTSIZE=1048576
SAVEHIST=1048576
setopt extended_history hist_expire_dups_first hist_ignore_dups \
       hist_ignore_space hist_verify share_history

# Daily snapshot of HISTFILE — defends against the share_history
# truncate-and-rewrite race that can wipe the live file on a hard reset
# (April 2026 incident: lost years of history to one panic). Idempotent:
# first shell of the day writes the snapshot, the rest no-op. Keeps the
# 14 most recent snapshots — covers two weeks of daily use, or longer if
# you go days between shell sessions on a given machine.
() {
  local dir=$HOME/.zsh_history.snapshots
  local day=$dir/$(date +%F).gz
  [[ -f $day || ! -f $HISTFILE ]] && return
  mkdir -p $dir
  local tmp=$day.tmp.$$
  if gzip -c $HISTFILE > $tmp 2>/dev/null; then
    mv -f $tmp $day
    local snaps=( $dir/*.gz(N.om) )
    (( ${#snaps} > 14 )) && rm -f -- "${snaps[15,-1]}"
  else
    rm -f $tmp
  fi
} 2>/dev/null

# ----------------------------------------------------------------------
# Directory navigation
# ----------------------------------------------------------------------
setopt auto_cd auto_pushd pushd_ignore_dups pushdminus

# Dir aliases worth keeping from omz lib/directories.zsh.
alias -g ...='../..'
alias -g ....='../../..'
alias -- -='cd -'
alias md='mkdir -p'

# ----------------------------------------------------------------------
# Misc shell behaviour
# ----------------------------------------------------------------------
setopt multios long_list_jobs interactivecomments

# ----------------------------------------------------------------------
# Completion (compinit)
# ----------------------------------------------------------------------
mkdir -p "$HOME/.cache/zsh"
autoload -Uz compinit
compinit -i -d "$HOME/.cache/zsh/zcompdump"

zstyle ':completion:*' menu select
zstyle ':completion:*' matcher-list 'm:{[:lower:][:upper:]}={[:upper:][:lower:]}'
zstyle ':completion:*' use-cache yes
zstyle ':completion:*' cache-path "$HOME/.cache/zsh"
zstyle ':completion:*:cd:*' tag-order local-directories directory-stack path-directories
zstyle ':completion:*' list-colors ''

# ----------------------------------------------------------------------
# Keybindings (emacs mode + history prefix search + edit-command-line)
# ----------------------------------------------------------------------
# Keep Right Arrow on zsh's default forward-char widget; zsh-autosuggestions
# wraps that widget so Right accepts a ghost suggestion when present and
# otherwise just moves the cursor normally.
bindkey -e
bindkey '^E' end-of-line

autoload -Uz edit-command-line
zle -N edit-command-line
bindkey '\C-x\C-e' edit-command-line

# Type a prefix + ↑ to history-search by that prefix.
autoload -Uz up-line-or-beginning-search down-line-or-beginning-search
zle -N up-line-or-beginning-search
zle -N down-line-or-beginning-search
bindkey '^[[A' up-line-or-beginning-search
bindkey '^[[B' down-line-or-beginning-search
[[ -n "${terminfo[kcuu1]:-}" ]] && bindkey "${terminfo[kcuu1]}" up-line-or-beginning-search
[[ -n "${terminfo[kcud1]:-}" ]] && bindkey "${terminfo[kcud1]}" down-line-or-beginning-search

# ----------------------------------------------------------------------
# Modular config files (~/.zsh/*.zsh)
#
# Loaded in lexical order. OS-specific files were already sourced above.
# ----------------------------------------------------------------------
for file in "$HOME"/.zsh/*.zsh; do
  case "${file:t}" in
    homebrew.zsh|os-darwin.zsh|os-linux.zsh) continue ;;
  esac
  source "$file"
done


# ----------------------------------------------------------------------
# Third-party plugins (cloned by dotfiles-sync --apply at pinned refs to
# ~/.local/share/zsh-plugins/<name>/; see _dotfiles_sync/pins.py)
# ----------------------------------------------------------------------
[[ -f "$ZSH_PLUGINS_DIR/zsh-autosuggestions/zsh-autosuggestions.zsh" ]] \
  && source "$ZSH_PLUGINS_DIR/zsh-autosuggestions/zsh-autosuggestions.zsh"

# fzf shell integration: Ctrl-T file picker, Ctrl-R history, Esc-c cd
# picker, ** completion trigger (kill **<TAB>, ssh **<TAB>, etc.).
command -v fzf >/dev/null && eval "$(fzf --zsh)"

# zoxide: z <pat> jumps to scored dir, zi opens an interactive picker.
command -v zoxide >/dev/null && eval "$(zoxide init zsh)"

# Syntax highlighting must be sourced LAST per upstream docs (it wraps zle widgets).
[[ -f "$ZSH_PLUGINS_DIR/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh" ]] \
  && source "$ZSH_PLUGINS_DIR/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh"
