SHELL := bash
.SHELLFLAGS := -eu -o pipefail -c
.DEFAULT_GOAL := help

RG := rg --files --hidden -g '!.git' -g '!.jj'
FD := fd
RUFF_CONFIG := ruff.toml
TY_CONFIG := ty.toml
PRETTIER_CONFIG := .prettierrc.json

# Tools come from the repo dev shell (flake.nix) or PATH
# on non-Nix hosts. Override any tool on the command line (e.g. RUFF=...).
PYTHON ?= python3
RUFF ?= ruff
TY ?= ty
SHELLCHECK ?= shellcheck
STYLUA ?= stylua
PRETTIER ?= prettier
LUACHECK ?= $(if $(wildcard $(HOME)/.luarocks/bin/luacheck),$(HOME)/.luarocks/bin/luacheck,luacheck)
NIXFMT ?= nixfmt
STATIX ?= statix
DEADNIX ?= deadnix
NIX_PATHS := flake.nix nix
NIX_FILES := $(shell $(RG) -g '*.nix')
NIX_DEADNIX_EXCLUDE := nix/hosts/linuxpc/hardware-configuration.nix
PYTHON_PY_FILES_CMD := $(FD) --hidden --exclude .git --exclude .jj --exclude node_modules --type f --extension py --print0 .
PYTHON_SHEBANG_FILES_CMD := $(FD) --hidden --exclude .git --exclude .jj --exclude node_modules --type f '^[^.]+$$' . -X bash -c 'for path in "$$@"; do IFS= read -r first < "$$path" || true; if [[ $$first =~ ^\#!.*python ]]; then printf "%s\\0" "$$path"; fi; done' bash
PYTHON_FILES_CMD := { $(PYTHON_PY_FILES_CMD); $(PYTHON_SHEBANG_FILES_CMD); }
SHELL_SH_FILES_CMD := $(FD) --hidden --exclude .git --exclude .jj --exclude node_modules --type f --extension sh --print0 .
SHELL_SHEBANG_FILES_CMD := $(FD) --hidden --exclude .git --exclude .jj --exclude node_modules --type f '^[^.]+$$' . -X bash -c 'for path in "$$@"; do IFS= read -r first < "$$path" || true; if [[ $$first =~ ^\#!.*(ba|z|da|k)?sh([[:space:]]|$$) ]]; then printf "%s\\0" "$$path"; fi; done' bash
SHELL_FILES_CMD := { $(SHELL_SH_FILES_CMD); $(SHELL_SHEBANG_FILES_CMD); }
LUA_FILES := $(shell $(RG) -g '*.lua')
ZSH_FILES := $(shell $(RG) -g '*.zsh' -g '.zshrc')
# Skills and vendored upstream release manifests are excluded so re-syncs don't create formatting churn.
PRETTIER_FILES := $(shell $(RG) -g '*.ts' -g '*.json' -g '*.jsonc' -g '*.css' -g '!skills/**' -g '!nix/manifests/**')
TMUX_STATUS_TEST := tmux/.config/tmux/scripts/test-status-tools
GAMING_TEST_DIRS := gaming/tests
DESKTOP_TEST_DIRS := fuzzel/.config/fuzzel/scripts/tests local-bin/.local/bin/tests sway/.config/sway/scripts/tests waybar/.config/waybar/scripts/tests

.PHONY: \
	help \
	check-all \
	format-all \
	check-python \
	check-shell \
	check-zsh \
	format-python \
	check-lua \
	format-lua \
	check-prettier \
	format-prettier \
	check-nix \
	format-nix \
	check-tmux-tests \
	check-gaming-tests \
	check-desktop-tests \
	theme \
	check-theme \
	nix-bump-rex \
	nix-bump-t3code \
	nix-bump-flake \
	nix-bump-all \
	tool-versions \
	push

help:
	printf '%s\n' \
	  'Targets:' \
	  '  make check-all         # python + shell + zsh + lua + prettier + nix + focused behavior tests' \
	  '  make tool-versions     # print the active toolchain versions' \
	  '  make format-all        # python + lua + prettier + nix formatters' \
	  '  make check-python      # ruff check/format + ty + py_compile on all Python files/scripts' \
	  '  make format-python     # ruff format + safe autofixes' \
	  '  make check-shell       # shellcheck --severity=style on all sh/bash scripts' \
	  '  make check-zsh         # zsh -n syntax check on .zshrc and .zsh fragments' \
	  '  make check-lua         # stylua --check + luacheck' \
	  '  make format-lua        # stylua' \
	  '  make check-prettier    # prettier --check on ts/json/jsonc/css' \
	  '  make format-prettier   # prettier --write on ts/json/jsonc/css' \
	  '  make check-nix         # nixfmt --check + statix + deadnix (skipped when tools absent)' \
	  '  make format-nix        # nixfmt (skipped when absent)' \
	  '  make check-tmux-tests  # isolated tmux smoke tests' \
	  '  make check-gaming-tests # isolated gaming helper behavior tests' \
	  '  make check-desktop-tests # focused fuzzel/sway/waybar script regression tests' \
	  '  make theme             # render docs/palette.toml into every THEME BEGIN..END region' \
	  '  make check-theme       # renderer behavior tests + theme regions in sync with docs/palette.toml' \
	  '  make nix-bump-rex      # refresh vendored Rex release manifest' \
	  '  make nix-bump-t3code   # refresh vendored T3 Code release manifests' \
	  '  make nix-bump-flake    # update nix/flake.lock (system flake)' \
	  '  make nix-bump-all      # nix-bump-rex + nix-bump-t3code + nix-bump-flake' \
	  '  make push              # check-all, then jj git push (ARGS=... passed through)'

check-all: check-python check-shell check-zsh check-lua check-prettier check-nix check-tmux-tests check-gaming-tests check-desktop-tests check-theme

format-all: format-python format-lua format-prettier format-nix

check-python:
	$(PYTHON_FILES_CMD) | xargs -0 $(RUFF) check --config $(RUFF_CONFIG)
	$(PYTHON_FILES_CMD) | xargs -0 $(RUFF) format --check --config $(RUFF_CONFIG)
	$(PYTHON_FILES_CMD) | xargs -0 $(TY) check --config-file $(TY_CONFIG)
	$(PYTHON_FILES_CMD) | xargs -0 $(PYTHON) -m py_compile

format-python:
	$(PYTHON_FILES_CMD) | xargs -0 $(RUFF) format --config $(RUFF_CONFIG)
	$(PYTHON_FILES_CMD) | xargs -0 $(RUFF) check --config $(RUFF_CONFIG) --fix

check-shell:
	$(SHELL_FILES_CMD) | xargs -0 $(SHELLCHECK) --severity=style

# zsh has no shellcheck equivalent; `zsh -n` still catches the parse errors that
# would break a login shell (tools.zsh is machine-edited by render_theme.py).
# With .SHELLFLAGS -e, the loop stops at the first syntax error.
check-zsh:
	for file in $(ZSH_FILES); do zsh -n "$$file"; done

check-lua:
	$(STYLUA) --check $(LUA_FILES)
	$(LUACHECK) $(LUA_FILES)

format-lua:
	$(STYLUA) $(LUA_FILES)

check-prettier:
	$(PRETTIER) --config $(PRETTIER_CONFIG) --check $(PRETTIER_FILES)

format-prettier:
	$(PRETTIER) --config $(PRETTIER_CONFIG) --write $(PRETTIER_FILES)

check-nix:
	if command -v $(NIXFMT) >/dev/null 2>&1 && command -v $(STATIX) >/dev/null 2>&1 && command -v $(DEADNIX) >/dev/null 2>&1; then \
	  $(NIXFMT) --check $(NIX_FILES); \
	  for p in $(NIX_PATHS); do $(STATIX) check --config statix.toml "$$p"; done; \
	  $(DEADNIX) --fail --exclude $(NIX_DEADNIX_EXCLUDE) $(NIX_PATHS); \
	else \
	  echo "skip check-nix (nixfmt/statix/deadnix not on PATH)"; \
	fi

format-nix:
	if command -v $(NIXFMT) >/dev/null 2>&1; then \
	  $(NIXFMT) $(NIX_FILES); \
	else \
	  echo "skip format-nix (nixfmt not on PATH)"; \
	fi

check-tmux-tests:
	$(TMUX_STATUS_TEST)

# Relies on .SHELLFLAGS -e above: without it the loop would report only the
# last directory's status and a failure in an earlier suite would pass silently.
check-gaming-tests:
	for dir in $(GAMING_TEST_DIRS); do $(PYTHON) -m unittest discover -s "$$dir" -p 'test_*.py'; done

# Same .SHELLFLAGS -e dependency as check-gaming-tests above.
check-desktop-tests:
	for dir in $(DESKTOP_TEST_DIRS); do $(PYTHON) -m unittest discover -s "$$dir" -p 'test_*.py'; done

theme:
	$(PYTHON) -m _dotfiles_sync.render_theme --write

check-theme:
	$(PYTHON) -m _dotfiles_sync.render_theme --check
	$(PYTHON) -m unittest discover -s _dotfiles_sync/tests -p 'test_*.py'

# Refresh vendored upstream release manifests (rex, t3code) individually or alongside
# nix/flake.lock so builds never hash-check against moving "latest"/"stable" URLs.
nix-bump-rex:
	curl -fsSL https://blob.superlogical.com/api/releases/rex/stable -o nix/manifests/rex-release.json

nix-bump-t3code:
	curl -fsSL https://github.com/pingdotgg/t3code/releases/latest/download/SHA256SUMS -o nix/manifests/t3code-SHA256SUMS
	curl -fsSL https://github.com/pingdotgg/t3code/releases/latest/download/latest-linux.yml -o nix/manifests/t3code-latest-linux.yml

nix-bump-flake:
	nix flake update --flake ./nix

nix-bump-all: nix-bump-rex nix-bump-t3code nix-bump-flake

tool-versions:
	printf 'python      %s\n' "$$($(PYTHON) --version)"
	printf 'ruff        %s\n' "$$($(RUFF) --version)"
	printf 'ty          %s\n' "$$($(TY) --version)"
	printf 'shellcheck  %s\n' "$$($(SHELLCHECK) --version | awk '/^version:/ {print $$2}')"
	printf 'stylua      %s\n' "$$($(STYLUA) --version)"
	printf 'prettier    %s\n' "$$($(PRETTIER) --version)"
	printf 'luacheck    %s\n' "$$($(LUACHECK) --version | head -n 1)"

# The repo's push gate. This is a make target rather than a pre-push hook
# because jj (0.42) has no hook point at all and `jj git push` does not run
# git's client-side hooks -- verified empirically, not read from docs -- and jj
# is the primary VCS here. A .git/hooks/pre-push would look like a gate while
# the command actually used (`jjgp`) sailed past it.
#
# check-all is a prerequisite, so make refuses to run the push at all unless it
# is green. Extra push args go through ARGS, e.g. `make push ARGS='-b main'`.
#
# TO BYPASS: run `jj git push` (or `jjgp`) directly. That is the deliberate
# escape hatch -- nothing here can intercept it, which is the point: the bypass
# is the plain command, the gate is the one you opt into.
push: check-all
	jj git push $(ARGS)
