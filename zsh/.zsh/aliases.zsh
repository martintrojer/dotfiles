# eza-backed replacements for the standard ls family.
alias ls='eza --icons=auto'
alias ll='eza -l --icons=auto --group-directories-first'
alias lla='eza -la --icons=auto --group-directories-first'
alias la='eza -a --icons=auto --group-directories-first'
# Noise dirs to hide in `lt*` tree views.
# VCS:    .git .hg .jj .svn
# OS:     .DS_Store
# Python: .venv venv __pycache__ *.egg-info .eggs .ruff_cache .mypy_cache .pytest_cache .tox htmlcov
# Node:   node_modules .next .nuxt .svelte-kit .turbo .parcel-cache coverage
# Rust:   target
# Misc:   dist build .cache .direnv .idea
_EZA_TREE_IGNORE='.git|.hg|.jj|.svn|.DS_Store|node_modules|__pycache__|.venv|venv|*.egg-info|.eggs|.ruff_cache|.mypy_cache|.pytest_cache|.tox|htmlcov|coverage|target|dist|build|.cache|.next|.nuxt|.svelte-kit|.turbo|.parcel-cache|.direnv|.idea'
alias lt='eza -a --icons=auto --tree -L 3 -I $_EZA_TREE_IGNORE'
alias llt='eza -la --icons=auto --tree -L 3 -I $_EZA_TREE_IGNORE'
# Tree-list depth presets.
alias lt5='eza -a --icons=auto --tree -L 5 -I $_EZA_TREE_IGNORE'
alias llt5='eza -la --icons=auto --tree -L 5 -I $_EZA_TREE_IGNORE'
alias l='eza -lahG --icons=auto --no-permissions --no-user'
# Syntax-coloured file viewing (less has no lesspipe/colorizer here).
alias b='bat'

# Buffer jq output before starting less so upstream CLIs (e.g. Node wrappers)
# finish any /dev/tty termios teardown before less enters raw/no-echo mode.
_jq_less() {
  local tmp
  tmp=$(mktemp) || return
  {
    jq -C . > "$tmp" || return
    if [[ -s "$tmp" ]]; then
      less -RF "$tmp"
    fi
  } always {
    rm -f "$tmp"
  }
}

# Global pipe/redirect aliases (comma-prefixed so bare letters like L/F/G
# never expand mid-command as arguments).
alias -g ,f='| fzf'
alias -g ,h='| head'
alias -g ,t='| tail'
alias -g ,g='| grep --color=auto'
alias -g ,j='| _jq_less'
alias -g ,l='| less -RF'
alias -g ,ll='2>&1 | less -RF'
alias -g ,ne='2> /dev/null'
alias -g ,nul='> /dev/null 2>&1'
alias td='cd "$(trash path)"'

# fd-backed recursive find helper from the old OMZ setup.
if command -v fd >/dev/null 2>&1; then
  alias ff='fd --hidden --exclude .git --exclude .jj --type f'
fi

# Markdown reader and diff review.
alias m='ramble'
alias d='debrief'
