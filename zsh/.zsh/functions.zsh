# n: on-demand nixpkgs tool. `n cowsay hello` → nix run nixpkgs#cowsay -- hello
n() {
	if (( $# < 1 )); then
		print -u2 "usage: n <pkg> [args...]"
		return 1
	fi
	nix run "nixpkgs#$1" -- "${@[2,-1]}"
}

# gh-nix: run a command with gh's github.com token injected into NIX_CONFIG
# (avoids GitHub's 60 req/hr unauthenticated Nix flake limit on demand).
# Usage: gh-nix nh os switch -u ./nix  (for sudo, pass -E so NIX_CONFIG survives)
gh-nix() {
	if (( $# < 1 )); then
		print -u2 "usage: gh-nix <command> [args...]"
		return 1
	fi
	local tok nl=$'\n'
	if ! (( $+commands[gh] )) || ! tok=$(gh auth token --hostname github.com 2>/dev/null) || [[ -z "$tok" ]]; then
		print -u2 "gh-nix: no github.com token from 'gh auth token' (run 'gh auth login')"
		return 1
	fi
	NIX_CONFIG="${NIX_CONFIG:+$NIX_CONFIG$nl}extra-access-tokens = github.com=$tok" "$@"
}

# y: Open Yazi; on quit (q), cd the shell to the last real directory.
# Matches upstream shell wrapper: cwd-file is NUL-terminated, and quitting from
# an fd/rg search or VFS writes a URL (fd://…, sftp://…) that is not a local
# directory — [ -d ] skips those so we don't cd into a search view or error.
function y() {
	local tmp cwd
	tmp="$(mktemp -t "yazi-cwd.XXXXXX")"
	command yazi "$@" --cwd-file="$tmp"
	IFS= read -r -d '' cwd < "$tmp"
	[ "$cwd" != "$PWD" ] && [ -d "$cwd" ] && builtin cd -- "$cwd" || builtin true
	command rm -f -- "$tmp"
}

# Remove all history lines matching a pattern
rmhist() {
  if (( $# != 1 )); then
    echo "Usage: rmhist <pattern>"
    return 1
  fi
  local histfile=${HISTFILE:-$HOME/.zsh_history}
  local tmpfile
  tmpfile=$(mktemp) || return
  grep -v -- "$1" "$histfile" > "$tmpfile" && mv -- "$tmpfile" "$histfile"
  fc -R "$histfile"
  echo "Removed history lines matching: $1"
}

# tm: session picker (pinned sessions + live sessions + zoxide + finder).
# muster comes from npm: npm install -g @mu-crew/muster.
tm() {
  muster pick-and-connect ${1:+--query} ${1:+"$1"}
}

