autoload -Uz colors && colors
setopt prompt_subst

# THEME BEGIN: zsh-prompt-colors
prompt_dir_color="%F{#b4befe}"
prompt_accent_color="%F{#f9e2af}"
prompt_error_color="%F{#f38ba8}"
prompt_git_dirty_color="%F{#eba0ac}"
prompt_muted_color="%F{#6c7086}"
prompt_direnv_color="%F{#89dceb}"
prompt_direnv_unloaded_color="%F{#f38ba8}"
# THEME END: zsh-prompt-colors
prompt_reset="%f"
# THEME BEGIN: zsh-prompt-glyphs
prompt_error_glyph=""
prompt_git_dirty_glyph=""
prompt_direnv_glyph=""
# THEME END: zsh-prompt-glyphs
prompt_context="${prompt_muted_color}%m${prompt_reset}"

# OSC 133 A marker for tmux previous-prompt/next-prompt. Embedded in PROMPT
# (zero-width via %{..%}) rather than emitted from precmd: zsh's prompt-redraw
# sequences stomp a precmd-emitted mark before tmux records it.
prompt_osc133_a=$'%{\e]133;A\a%}'
PROMPT="${prompt_osc133_a}${prompt_dir_color}%3~${prompt_reset} ${prompt_accent_color}❯${prompt_reset} "

# True when staged or unstaged tracked files differ from HEAD.
# Pure's fast path: exit-code only, no porcelain, skips untracked (expensive).
# GIT_OPTIONAL_LOCKS=0 avoids index lock churn in the prompt hot path.
_prompt_git_dirty() {
  command git rev-parse --is-inside-work-tree &>/dev/null || return 1
  ! GIT_OPTIONAL_LOCKS=0 command git diff --no-ext-diff --quiet --ignore-submodules HEAD 2>/dev/null
}

# True when a Nix shell is active, or direnv loaded the current .envrc.
# DIRENV_DIR alone is not enough: direnv sets it for denied and blocked files too.
_prompt_direnv_enabled() {
  [[ -n "${IN_NIX_SHELL:-}" ]] && return 0
  [[ -n "${NIX_DIRENV_DID_FALLBACK:-}" ]] && return 1
  [[ -n "${DIRENV_DIR:-}" ]] || return 1
  command -v direnv >/dev/null 2>&1 || return 1
  local direnv_status
  direnv_status=$(direnv status --json 2>/dev/null) || return 1
  [[ "$direnv_status" == *'"allowed": 0'* ]]
}

# Evaluated at prompt-render time (after direnv's precmd hook) via prompt_subst.
# Right cluster, left→right (closer to the prompt first): last-command error,
# dirty git, direnv/nix shell (sky loaded, red unloaded), then host.
_prompt_rprompt() {
  local rc=$1
  local -a parts=()
  (( rc != 0 )) && parts+=("${prompt_error_color}${prompt_error_glyph}${prompt_reset}")
  if _prompt_git_dirty; then
    parts+=("${prompt_git_dirty_color}${prompt_git_dirty_glyph}${prompt_reset}")
  fi
  if _prompt_direnv_enabled; then
    parts+=("${prompt_direnv_color}${prompt_direnv_glyph}${prompt_reset}")
  elif [[ -n "${DIRENV_DIR:-}" ]]; then
    parts+=("${prompt_direnv_unloaded_color}${prompt_direnv_glyph}${prompt_reset}")
  fi
  parts+=("${prompt_context}")
  printf '%s' "${(j: :)parts}"
}
RPROMPT='$(_prompt_rprompt $?)'

# OSC 133 C marker (start of command output) from preexec, for previous-prompt -o.
# Terminator is BEL (\a) not ST (\e\\): tmux 3.6a's OSC parser only accepts BEL
# despite the man page documenting ST.
autoload -Uz add-zsh-hook
_osc133_preexec() { printf '\e]133;C\a' }
add-zsh-hook preexec _osc133_preexec

# NixOS/nix-darwin inject direnv's hook via /etc/zshrc; on standalone Nix
# hosts (e.g. Debian), hook zsh directly if direnv is available.
if command -v direnv >/dev/null 2>&1 && ! (( $+functions[_direnv_hook] )); then
  eval "$(direnv hook zsh)"
fi
