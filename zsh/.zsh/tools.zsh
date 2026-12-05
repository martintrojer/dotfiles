# .zshenv selects mise when the host has no managed Nix system.
if (( _dotfiles_use_mise )); then
  if command -v mise >/dev/null; then
    eval "$(mise activate zsh)"
  elif [[ -x "${HOME}/.local/bin/mise" ]]; then
    eval "$("${HOME}/.local/bin/mise" activate zsh)"
  fi
fi

autoload -Uz colors && colors
setopt prompt_subst

# THEME BEGIN: zsh-prompt-colors
prompt_dir_color="%F{#b4befe}"
prompt_accent_color="%F{#f9e2af}"
prompt_error_color="%F{#f38ba8}"
prompt_muted_color="%F{#6c7086}"
prompt_toolbox_color="%F{#94e2d5}"
prompt_direnv_color="%F{#89dceb}"
# THEME END: zsh-prompt-colors
prompt_reset="%f"
# THEME BEGIN: zsh-prompt-glyphs
prompt_error_glyph="󰅚"
prompt_direnv_glyph=""
# THEME END: zsh-prompt-glyphs
prompt_context=""

# OSC 133 A marker for tmux previous-prompt/next-prompt. Embedded in PROMPT
# (zero-width via %{..%}) rather than emitted from precmd: zsh's prompt-redraw
# sequences stomp a precmd-emitted mark before tmux records it.
prompt_osc133_a=$'%{\e]133;A\a%}'
PROMPT="${prompt_osc133_a}${prompt_dir_color}%3~${prompt_reset} ${prompt_accent_color}❯${prompt_reset} "
# Right-aligned prompt: show a failure marker plus subtle environment context.
if typeset -f apply_linux_prompt_context >/dev/null; then
  apply_linux_prompt_context
fi

if [[ -n "${SSH_CONNECTION:-}" ]]; then
  prompt_context="${prompt_context:+${prompt_context} }${prompt_muted_color}%m${prompt_reset}"
fi

# Evaluated at prompt-render time (after direnv's precmd hook) via prompt_subst.
_prompt_rprompt() {
  local rc=$1
  local -a parts=()
  (( rc != 0 )) && parts+=("${prompt_error_color}${prompt_error_glyph}${prompt_reset}")
  if [[ -n "${DIRENV_DIR:-}" || -n "${IN_NIX_SHELL:-}" ]]; then
    parts+=("${prompt_direnv_color}${prompt_direnv_glyph}${prompt_reset}")
  fi
  [[ -n "${prompt_context}" ]] && parts+=("${prompt_context}")
  (( ${#parts[@]} )) && printf '%s' "${(j: :)parts}"
}
RPROMPT='$(_prompt_rprompt $?)'

# OSC 133 C marker (start of command output) from preexec, for previous-prompt -o.
# Terminator is BEL (\a) not ST (\e\\): tmux 3.6a's OSC parser only accepts BEL
# despite the man page documenting ST.
autoload -Uz add-zsh-hook
_osc133_preexec() { printf '\e]133;C\a' }
add-zsh-hook preexec _osc133_preexec
