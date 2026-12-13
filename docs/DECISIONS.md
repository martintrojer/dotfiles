# Decisions

Past decisions about this setup — rejected alternatives and non-obvious "yes" choices. Read before relitigating.

Each entry: context, key points, what would justify revisiting. Pillars from [`README.md`](../README.md#zen-of-this-setup); daily editing rules in [`AGENTS.md`](../AGENTS.md).

## Index

By topic. ✓ accepted, ✗ rejected, ↻ superseded. Add new entries here too.

**Desktop (Sway, Wayland, macOS)**
- ✗ [niri, replaced by sway](#niri-replaced-by-sway-2026-04-23)
- ✗ [SwayFX](#swayfx-tried-and-reverted-2026-04-28)
- ✗ [A unified QuickShell desktop shell](#a-unified-quickshell-desktop-shell-rejected-2026-08-23)
- ✓ [Waybar is a restrained statusline](#waybar-is-a-restrained-statusline-not-a-widget-strip-accepted-2026-05-23-geometry-revised-2026-09-20)
- ✓ [Cmd+C / Cmd+V via a Rainy75 firmware layer](#cmdc--cmdv-everywhere-via-rainy75-firmware-layer-not-xremap-accepted-2026-05-28)
- ✗ [`Hyper+G` desktop back-and-forth in Hammerspoon](#hyperg--hyper15-as-desktop-back-and-forth-in-hammerspoon-rejected-2026-04-29)

**Terminal**
- ✓ [Ghostty on Linux too](#ghostty-on-linux-too-plain-launches-no-foot-accepted-2026-10-28)
- ↻ [Each OS gets its native terminal](#each-os-gets-its-native-terminal-foot-on-linux-ghostty-on-macos-accepted-2026-05-15-linux-half-superseded-2026-10-28)
- ✗ [Alacritty as the cross-OS terminal](#alacritty-as-the-cross-os-terminal-tried-2026-04-30-reverted-2026-05-15)
- ↻ [Foot text weight](#foot-text-weight-plain-hack-regular-no-renderer-setting-thickens-it-accepted-2026-10-03-replaces-the-2026-09-26-gamma-pick)

**tmux and multiplexers**
- ✓ [vtmux as the tmux binary](#vtmux-as-the-tmux-binary-accepted-2026-11-03)
- ✓ [mu-crew targets vtmux/Rex OSC 7501 + 7577, murmur 2.x for vanilla tmux](#mu-crew-targets-vtmuxrex-osc-7501--7577-murmur-2x-is-the-vanilla-tmux-out-accepted-2026-11-26)
- ✓ [tmux owns in-buffer text ops](#tmux-owns-in-buffer-text-ops-the-terminal-owns-only-what-it-structurally-can-accepted-2026-05-02-revised-2026-05-15)
- ✓ [Agent state awareness: tmux + murmur, not herdr](#agent-state-awareness-tmux--murmur-not-herdr-accepted-2026-05-29)
- ✗ [Rex as the multiplexer](#rex-as-the-multiplexer-tried-2026-11-03-rejected)
- ✓ [Pane-controlled values never reach a format shell line](#pane-controlled-values-never-reach-a-tmux-format-shell-line-accepted-2026-08-09)
- ✗ [Vendoring tmux plugins instead of TPM](#vendoring-tmux-plugins-instead-of-using-tpm-rejected-ongoing)
- ✓ [Switch to `tmux-fingers-rs`](#switch-to-martintrojertmux-fingers-rs-accepted-2026-04-27)

**Agents and orchestration**
- ✓ [Agent flows live in T3 Code; terminal is substrate](#agent-flows-live-in-t3-code-the-terminal-is-substrate-not-the-cockpit-accepted-2026-12-13)
- ✓ [Agent tooling is composable layers, not a kitchen sink](#agent-tooling-is-composable-layers-not-a-kitchen-sink-accepted-2026-11-11)
- ✓ [Skills are single-agent; orchestration is `mu3`'s](#skills-are-single-agent-discipline-orchestration-is-mus-accepted-2026-08-04)
- ↻ [T3 Code as the agent cockpit](#t3-code-as-the-agent-cockpit-tried-2026-09-25-retried-2026-10-22-rejected) (superseded 2026-12-13)
- ✓ [Drop the Claude Code plugin](#drop-the-claude-code-plugin-make-skills-and-pi-plain-stow-packages-accepted-2026-07-12)

**Editor, review and notes**
- ✓ [Consolidate around ramble, debrief and mdroots](#consolidate-the-workflow-around-ramble-debrief-and-mdroots-accepted-2026-10-09)
- ↻ [nvim format-on-save](#nvim-format-on-save-uses-a-hand-rolled-lsp--cli-fallback-not-conformnvim--none-ls-accepted-2026-05-15-superseded-2026-09-11)
- ✓ [Per-tool learning guides under `guides/`](#per-tool-learning-guides-authored-as-markdown-under-guides-accepted-2026-05-01)

**Shell, tools and OS**
- ✓ [Unified NixOS + nix-darwin flake under `nix/`](#unified-nixos--nix-darwin-flake-under-nix-no-home-manager-accepted-2026-12-02)
- ✗ [oh-my-zsh](#oh-my-zsh-removed-2026-04-25)
- ↻ [mise owns CLI tools; brew only casks](#mise-owns-cli-tools-on-both-oses-brew-keeps-only-casks-and-what-mise-cant-do-accepted-2026-10-19)
- ↻ [Quarantine the Fedora gaming layer](#quarantine-the-fedora-gaming-layer-into-fedoragaming-as-an-opt-out-scope-accepted-2026-07-12)
- ✗ [Arch and Ubuntu toolbox scripts](#arch-and-ubuntu-toolbox-bootstrap-scripts-removed-2026-05-01)

**Repo structure and control plane**
- ✓ [Replace GNU Stow with an in-repo planner](#replace-gnu-stow-with-an-in-repo-symlink-planner-accepted-2026-08-01)
- ✗ [chezmoi](#chezmoi-rejected-2026-04-25)
- ✓ [Split the control plane into `dotfiles-sync` + `_dotfiles_sync/`](#split-the-repo-control-plane-into-dotfiles-sync--_dotfiles_sync-accepted-2026-04-27)
- ✓ [Keep `_dotfiles_sync/` split across small modules](#keep-_dotfiles_sync-split-across-small-modules-accepted-2026-05-01)
- ✗ [Splitting the big scripts into their own repos](#splitting-the-big-scripts-into-their-own-repos-rejected-2026-08-01-two-extracted-since)
- ✗ [A shared `pylib/` helper module](#a-shared-pylib-helper-module-rejected-2026-08-01)
- ✗ [A unified Rust CLI for the script layer](#a-unified-rust-cli-for-the-script-layer-rejected-2026-08-01-re-argued-same-day)
- ✗ [Centralized `docs/` for package docs](#centralized-docs-folder-for-package-docs-rejected-2026-04-27)
- ✓ [Keep one-file packages that change behaviour](#keep-one-file-packages-that-change-behaviour-not-just-looks-accepted-2026-05-01-restated-2026-10-09)

**Quality gates and tests**
- ✓ [Tests are bug-driven](#tests-are-bug-driven-not-coverage-driven-accepted-2026-05-01-rewritten-2026-08-01)
- ✓ [Gate shellcheck and tsc](#gate-the-two-unchecked-languages-shellcheck-and-tsc-accepted-2026-08-01)

---

## Rejected

### A unified QuickShell desktop shell (rejected 2026-08-23)

Considered replacing Waybar, Fuzzel, Mako, Swaylock, Swayidle, Swaybg, and related scripts with a raw QuickShell shell modeled on Omarchy Quattro.

- No current interaction or reliability problem justifies replacing narrow Fedora-owned tools with one pre-1.0 process. Much of the existing ~4k-line Python surface is backend policy that a QML rewrite would retain or reimplement.
- Omarchy is an architectural reference, not a Sway-compatible base: its ~39k-line shell assumes Omarchy services and config, and key surfaces use Hyprland APIs. Its unsandboxed plugins target that host contract.
- Omarchy is also growing into a desktop platform. Quattro makes its own `omawrite`, `omacut`, and `omacalc` default applications, while `omasnap` explicitly targets Omarchy and Hyprland. This makes future plugins more likely to assume Omarchy packages and services.
- If an Omarchy plugin has a useful idea, audit it and write the smallest clean implementation against standard Fedora and Sway APIs. Do not import the plugin or reproduce the Omarchy host contract.
- DMS or Noctalia would make more sense than rebuilding a comparable shell locally. DMS is packaged in Fedora 44 and newer, so it avoids the COPR objection. Both still replace understood Sway-native pieces with an opinionated external framework, config and plugin layers, and another dependency and release stack.
- Fedora 44 and Rawhide package a February 2026 QuickShell 0.2.1 snapshot while current Omarchy needs 0.3.1-era behavior. The upstream-recommended stable COPR supplies 0.3.1, but making it critical session infrastructure breaks the COPR-free baseline without solving the host and compositor mismatch.

**Reconsider only if:** a recurring problem cannot be solved cleanly in the current tools, preferably after Fedora ships QuickShell 0.3.1 or newer. Trial one Sway-native surface, retain the Python backends, define rollback before any COPR use, and expand only if the trial provides unique interaction value or net deletion. Never target Omarchy plugin compatibility.

---

### Splitting the big scripts into their own repos (rejected 2026-08-01, two extracted since)

A 2026-08-01 complexity heatmap flagged four files as "programs wearing dotfile clothing": `tms` (993 lines), `agent-attention` (976), `wallpaper` (825), `optiscaler-sync` (938). Extracting them was rejected: three were coupled to the repo (`_tmux_common`, generated `THEME BEGIN` blocks, a six-package state machine), and the heatmap flagged them for being big and churny, not misplaced.

Two left anyway, each once its coupling went:

- **`agent-attention` → [murmur](https://github.com/mu-crew/murmur) (2026-08-29).** The forcing move was deployment: a second machine had to export state, and dotfiles don't deploy to remote hosts.
- **`tms` → [tsesh](https://github.com/mu-crew/tmux-session-picker) (2026-09-27).** murmur's session option removed the `_tmux_common` dependency, and a THEME-region override removed the `render_theme.py` one.

`wallpaper` (839, `fedora/bin/`) and `optiscaler-sync` (948, `fedora/gaming/`) stay. Both are now pure stdlib with no theme block and one consumer, so they could move, but nothing pulls them out: no second machine, no outside users. An extra repo costs its own gate and release, and turns a one-commit change into two.

**The rule:** size never justifies extraction. Extract when a script needs a different deployment or cadence than the dotfiles, and only once nothing in the repo reaches into it. Detail in *Agent state awareness* below.

**Reconsider for the remaining two if:** `optiscaler-sync` attracts outside users, OR `fedora/gaming/` needs its own release cadence (then the honest unit is that whole directory).

---

### A shared `pylib/` helper module (rejected 2026-08-01)

With the monorepo kept, the obvious follow-up was one importable helper module for the duplicated `run()` wrappers, XDG resolution, notification sending, and JSON state IO across `tmux/`, `fuzzel/`, `waybar/`, `sway/`, `local-bin/`, `fedora/bin/`.

- **Killer argument:** every script relies on `sys.path[0]` colocation (documented at `fuzzel/_common.py:5-7`). A shared module needs `PYTHONPATH` set in *both* `environment.d` and zsh exports — the same two-place-PATH problem already used to reject a `gaming/` subdir. `environment.d` is also Linux-only, while tmux scripts run on macOS.
- **The duplication is smaller than it looks:** the five `run()` wrappers are five *different* 3-line functions, not five copies. Abstracting them buys nothing.
- **What to do instead:** fix the two real duplications in place — XDG spelled two ways across 6 packages (the `,`-default form is buggy on empty env), and clipboard copy implemented three ways where the best impl is the least used.

**Reconsider only if:** a helper needed by >4 packages appears AND exceeds ~30 lines, OR the macOS surface disappears (removing the `environment.d` portability blocker).

---

### A unified Rust CLI for the script layer (rejected 2026-08-01, re-argued same day)

Revisited as "fold *every* script — pickers, renderers, `_dotfiles_sync`, the lot — into one binary". Still no — and after inspection, not even for the one component that looked like a fair candidate. The original two reasons were both wrong on measurement; keeping them would have got this relitigated.

- **Retracted: the perf pro.** Claimed 25-40ms interpreter start. Measured: `python3 -c pass` is 10ms, ~20ms with typical imports. The hot renderers cost 50-80ms and the bulk is `git`/`swaymsg` subprocesses, not Python. A rewrite removes the 20ms and leaves the 60ms.
- **Retracted: "a build step kills the loop".** Measured warm incremental: `cargo run` 0.12s, `go run` 0.13s — the same, and both invisible. `make check-ts` already costs 4.4s unremarked.
- **The reason it actually loses — fit.** 44 of 72 scripts are text-munging and process orchestration: 493 f-strings, 48 `subprocess.run`, 45 `.splitlines()`, 35 `os.environ.get`, 23 `shutil.which`. `toolboxes:43` parses `toolbox list` by splitting on `\s{2,}` in 16 lines; the honest Rust is ~28 with a `OnceLock<Regex>`, a `Kind` enum, and three `to_string()`s to dodge lifetimes. Screen-scraping another CLI's columns is *inherently* untyped, so types buy least exactly where the code is most script-like. Paying a systems language for a scripting workload.
- **Also:** one binary means one dependency tree and one release cadence for image processing, HTTP+zip, VDF editing, symlink management and 14 pickers. Coupling bought to solve a tooling problem worth ~300 lines of config.
- **Wrong axis.** The question was never Python-vs-Rust, it was untyped-vs-typed, and we are already on the good side. `Literal` under `ty` is a real closed sum type: `h: Action = "bogus"` is an `invalid-assignment`, and a missing branch surfaces as `invalid-return-type`. That is the guarantee the whole idea was reaching for. Go would actually be a *downgrade* here — it has no sum types at all, only string constants.

**The pro that survived, then left:** a third of one audit's bugs were contract drift in disguise, and the open ones were *cross-package*: `ty` could not follow `agent-attention.ts` -> `_tmux_common.py`, so agent state stayed bare strings. That contract left the repo with murmur (2026-08-29); agent state is now murmur's tmux options, read as data.

**`_dotfiles_sync/` was the one candidate — and reading it closed the case.** 2.5k lines at the time, annotated throughout, `ty`-clean, frozen dataclasses, `Literal` aliases for `Action`/`PackageScope`. It also reads well, which is what a rewrite would most likely lose: the value is in the comments recording *why*, and a port carries those verbatim and improves nothing. (The stow-specific half of that knowledge went with stow, the same day; see *Replace GNU Stow*.)

**Reconsider only if:** a contract spanning packages starts drifting *despite* `ty`; the cheaper fix is still a shared enum plus a generator, not a language change.

---


### Arch and Ubuntu toolbox bootstrap scripts (removed 2026-05-01)

`fedora/setup-toolbox-arch.sh` and `-ubuntu.sh` were added in the initial commit and never invoked again. Removed.

- Violates pillar #8 (opinionated — this repo is Fedora-only) and #4 (zero recorded use).
- The arch script was also a "shell vs Python" smell: 43 lines of `getent passwd | awk`, sudo-as-other-user, manual yay bootstrap.
- The Fedora toolbox script stays — it matches the stated stack and is used.

**Reconsider only if:** a daily-driver workflow develops that needs an Arch or Ubuntu toolbox, exercised more than once a quarter.

---

### Alacritty as the cross-OS terminal (tried 2026-04-30, reverted 2026-05-15)

After a Ghostty OOM (~160 GB resident; also nuked `~/.zsh_history` via the `share_history` truncate-and-rewrite race — daily snapshot now in `zsh/.zshrc`), swapped to Alacritty as the unified macOS+Linux terminal. Held ~2 weeks; reverted in favor of one terminal per OS.

- What the swap got right: stability, `alacritty msg create-window` IPC, per-OS config via TOML `import` + nested stow packages.
- Why it didn't last: "one terminal everywhere" is a portability goal, not a quality goal. Alacritty was never the *most* Wayland-native option (foot is) nor the *most* macOS-native option (Ghostty is). Optimizing for sameness paid an opportunity cost on both sides.
- Kept from the swap: the daily history snapshot, `option_as_alt = "OnlyLeft"` thinking (now on Ghostty), and per-OS overlay packages (now `ghostty-linux`/`ghostty-macos`, `mise-linux`/`mise-macos`).

Superseded by ["Each OS gets its native terminal"](#each-os-gets-its-native-terminal-foot-on-linux-ghostty-on-macos-accepted-2026-05-15-linux-half-superseded-2026-10-28), whose Linux half was in turn superseded by ["Ghostty on Linux too"](#ghostty-on-linux-too-plain-launches-no-foot-accepted-2026-10-28). Ghostty is now the terminal on both OSes, the "one terminal everywhere" this entry wanted, reached on quality rather than portability.

---

### `Hyper+G` / `Hyper+1..5` as desktop back-and-forth in Hammerspoon (rejected 2026-04-29)

Recurring temptation: mirror sway's `$mod+g` (`workspace back_and_forth`) and direct workspace-number binds in Hammerspoon. Tried twice.

- **Round 1**, synthetic `Cmd+Tab`: unreliable — macOS treats `Cmd+Tab` as privileged and synthetic events don't behave like real ones. Also semantically wrong: sway's `$mod+g` is a toggle, not an app switcher.
- **Round 2**, `hs.spaces.gotoSpace` / synthetic `Ctrl+1..5`: semantically closer but visibly janky (Mission Control zoom-out), and the Hyper-wrapped Ctrl variant was unreliable even when plain `Ctrl+1..5` worked.
- Violates pillar #1 (fighting Mission Control isn't boring), #3 (flaky synthetic events), #4.

**Reconsider only if:** Hammerspoon gains a reliable native wrapper around previous-desktop behavior that feels native rather than like a Mission Control hack.

*(Follow-up: `Hyper+G` now toggles **window** back-and-forth on the current Space via `hs.window.orderedWindows()` filtered by `currentSpaceWindowIds()` — no synthetic keys, no Space switching, keeping `G` as back-and-forth across macOS, Sway, and tmux.)*

---

### Vendoring tmux plugins instead of using TPM (rejected, ongoing)

Third-party tmux plugins via TPM, each audited individually. Today: `tmux-yank`, `tmux-fingers-rs`, `tmux-fzf`, `vim-tmux-navigator`. My own picker (muster, formerly tsesh) left TPM on 2026-11-29: it is an npm package and `mu-crew.conf` binds its keys with `muster bind`. Audit notes:

- `vim-tmux-navigator`: ~30 lines but handles fzf/ssh edge cases I'd rediscover the hard way.
- `tmux-fingers`: too large to rewrite. *(Now `tmux-fingers-rs`, see below.)*
- `tmux-fzf`: clipboard popup is ~5 lines of bind, just works.
- `tmux-yank`: cross-platform clipboard (`wl-copy`/`pbcopy`/`xclip`) — pillar #8 says to avoid that kind of busywork in shared config.
- `tmux-cpu`: could become a local `status-cpu` script, but TPM is already running for the other 4 so marginal cost is zero. *(Removed 2026-09-28: CPU comes from mu-crew's poller, see* Agent state awareness *§ Status segments.)*
- TPM itself: ~200 lines of bash that does three things (clone, update, source). Boring and understood.

**Tension:** #5 (local over upstream) vs #2 (TPM *is* the builtin idiom for tmux plugins) vs #4 (each plugin earns its place individually). Pillar #5 fires when adding *new* plugins, not when rewriting well-scoped existing ones.

**Reconsider individual plugins if:** upstream goes unmaintained 12+ months, OR a Wayland-native clipboard solution makes `tmux-yank` unnecessary.

---

### Centralized `docs/` folder for package docs (rejected 2026-04-27)

Considered collecting per-package READMEs into topic-shaped `docs/*.md` files.

- Co-location is the killer feature: editing `tmux/.tmux.conf` puts `tmux/README.md` in your face. Move it elsewhere and the docs go stale.
- Stow packages are the natural unit: deleting `sway/` cleanly removes its docs without remembering to also delete `docs/sway.md`.
- No external audience; future-me is already in the package directory.
- Violates pillar #10 (config next to thing) and #2 (new structure to maintain).

**What changed on reconsideration:** cross-cutting repo docs (this file, `SETUP.md`, `THEME.md`, `VSCODE.md`) moved to `docs/`. Per-package READMEs stayed put.

**Reconsider only if:** I start wanting to move package-specific READMEs to `docs/`. Today the answer is still no.

---

### oh-my-zsh (removed 2026-04-25)

Used OMZ for years. Audited what it actually did.

- Providing: 3 plugins, `..`/`...` aliases, case-insensitive completion, history options, prompt theme. All small primitives.
- Costing: ~60ms startup (160ms → 100ms), an `FPATH` leak workaround, hidden keymaps, framework dependency for ~30 lines of real config.
- Violates #2 (framework around builtins), #3 (thousands of unread lines), #5, #4 (earned its place by inertia).

**Replacement:** ~110 lines of native zsh — `compinit`, `setopt`s, `bindkey -e`, direct sourcing of `zsh-autosuggestions` + `zsh-syntax-highlighting`, `fzf --zsh`, `zoxide init zsh`. Aliases cherry-picked from OMZ's git plugin after grepping history for usage ≥5.

**Reconsider only if:** personal zsh config grows past ~400 lines AND a single framework can replace 3+ ad-hoc subsystems at once.

---

### chezmoi (rejected 2026-04-25)

Audited [chezmoi](https://www.chezmoi.io/) against `dotfiles-sync`'s actual responsibilities.

- chezmoi cleanly replaces the boring half (stow driver, conflict UX, OS scoping). `chezmoi diff` is nicer than custom `--check`.
- chezmoi does **not** solve the hard half: per-skill symlink fan-out into `~/.agents/skills/` doesn't fit the static-target model (drops into `run_onchange_*.sh`, i.e. the same Python under a different roof). Files mutated by other tools don't fit "chezmoi owns the target" either. Today that is `~/.pi/agent/settings.json` and `~/.cursor/cli-config.json`, which `dotfiles-sync` merges key by key (`pi_settings.py`, `cursor_settings.py`); in 2026-04 it was Claude's and Codex's configs.
- Violates #2 (heavier abstraction), #3 (`dot_`, `executable_`, `symlink_`, `run_onchange_` + Go templates = more concepts), #10 (source tree no longer mirrors `$HOME` shape).
- Templating, encryption, externals fetcher all unused.

**Reconsider only if:** chezmoi gains a real per-skill fan-out primitive, OR you start needing per-machine templated configs and in-repo secrets at scale.

---

### niri (replaced by sway 2026-04-23)

Ran [niri](https://github.com/YaLTeR/niri) as the daily-driver Wayland compositor for ~6 months. Switched to sway. Quoting the commit: "I'm a grown up now. Stability over visual flare."

Sway wins on merits, not just maturity:

- **Manual layout tree is the actual power move.** Sway exposes the tree directly: `splitv`/`splith`, `focus parent/child`, marks, `move container to mark`, scratchpad. You're *building* the layout. Niri's scrollable model hides the structure — beautiful on ultrawide, stops being a feature the moment you want "this window pinned next to that one." (See [Sway School](https://martintrojer.github.io/sway-school/).)
- **i3 IPC is the standard.** Every Wayland status bar, idle daemon, lock-screen wrapper, screenshot tool assumes the i3 IPC contract. Niri's own IPC is tax paid in glue scripts.
- **Frozen surface area is a positive property.** Sway is feature-complete; config and IPC are learnable in a weekend. Niri is still adding fundamental concepts.
- What niri does better: out-of-box animations and visual polish. Nice; not a reason to switch.
- Violates #1, #2, #5.

**Reconsider only if:** niri ships a stable 1.0 with frozen IPC/config, the i3-IPC ecosystem gains first-class niri support, AND scrollable-tiling gets an addressable-layout escape hatch.

---

### SwayFX (tried and reverted 2026-04-28)

Swapped upstream sway for [SwayFX](https://github.com/WillPower3309/swayfx) for an afternoon. Full effects stack: `corner_radius 8`, 2-pass blur on waybar/mako/fuzzel/swaylock, soft Catppuccin shadows, 10% inactive dim. Reverted same day.

- Nice: rounded corners changed how the desktop *feels*. Glass blur looked good in screenshots.
- Didn't earn keep: most screen-time is terminal + nvim + tmux, none benefit from layer-shell effects. Fuzzel and mako are visible ~2 seconds at a time. Tabbed-layout corners broken upstream ([swayfx#405](https://github.com/WillPower3309/swayfx/issues/405)). Headline animations (fade, window-movement) still on roadmap.
- Violates #1 (fork lags upstream), #2, #4, plus adds a COPR on Sericea.
- Upstream sway has explicitly declined effects ([swaywm/sway#3380](https://github.com/swaywm/sway/issues/3380) and friends, all closed "feel free to fork"). SwayFX is the only path, but cost/benefit still fails today.

**Reconsider only if:** SwayFX ships fade + window-movement animations AND tabbed-corner bugs are fixed.

#### If you do retry: install + config recipe

Kept here (rather than as live config) so this file is the single source of truth for SwayFX.

**Install on Sericea.** SwayFX `Provides:`/`Conflicts:` `sway`, so install fails unless override + install happen in **one** transaction:

```bash
sudo wget -O /etc/yum.repos.d/_copr_swayfx-swayfx.repo \
  "https://copr.fedorainfracloud.org/coprs/swayfx/swayfx/repo/fedora-$(rpm -E %fedora)/swayfx-swayfx-fedora-$(rpm -E %fedora).repo"
sudo rpm-ostree override remove sway --install swayfx
systemctl reboot
```

**Rollback.** `sudo rpm-ostree rollback && systemctl reboot`, or undo on current deployment: `sudo rpm-ostree uninstall swayfx && sudo rpm-ostree override reset sway && systemctl reboot`.

**Config layering that worked.** Add `include ~/.config/sway/config.d/*` at the bottom of `sway/config`, then drop into `sway/.config/sway/config.d/swayfx.conf`:

```
corner_radius 8
titlebar_separator enable

shadows enable
shadows_on_csd disable      # GTK apps double-shadow otherwise
shadow_blur_radius 20
shadow_offset 0 6
shadow_color #1e1e2eaa      # Catppuccin base, ~67% alpha (soft, not pure black)
shadow_inactive_color #18182566

blur enable
blur_passes 2               # 2/4 is readable + cheap
blur_radius 4
blur_noise 0.02             # hides banding on solid colors

default_dim_inactive 0.1
dim_inactive_colors.unfocused #000000FF
for_window [title="^Picture in picture$"] dim_inactive 0.0
for_window [app_id="^Cider$"]              dim_inactive 0.0

# Layer-shell effects. Probe namespaces on YOUR machine first:
#   notify-send probe; sleep 0.3
#   swaymsg -r -t get_outputs | jq -r '.[].layer_shell_surfaces[]?.namespace' | sort -u
# On this box: "first" (waybar), "notifications" (mako), "launcher" (fuzzel),
# "lockscreen" (swaylock).
layer_effects "first"         { blur enable; blur_ignore_transparent enable; shadows enable }
layer_effects "notifications" { blur enable; blur_ignore_transparent enable; shadows enable; corner_radius 8 }
layer_effects "launcher"      { blur enable; blur_ignore_transparent enable; shadows enable; corner_radius 8 }
layer_effects "lockscreen"    { blur enable; blur_ignore_transparent enable; shadows enable }
```

**Companion alpha tweaks** — layer blur only shows through translucent surfaces:

| File | Field | Value |
|---|---|---|
| `fuzzel/.config/fuzzel/fuzzel.ini` | `[colors] background` | `1e1e2ecc` (~80%) |
| `fuzzel/.config/fuzzel/fuzzel.ini` | `[border] radius` | `8` |
| `mako/.config/mako/config` | `background-color` (normal) | `#1e1e2e8c` (~55%) |
| `mako/.config/mako/config` | `background-color` (critical) | `#1e1e2ed9` (~85%) |
| `mako/.config/mako/config` | `outer-margin` | `6` (was `20`; doubles as blur halo) |
| `foot/.config/foot/foot.ini` (since removed) | `[colors-dark] alpha` | `0.8` |

#### SwayFX gotchas worth remembering

Even if you never re-enable SwayFX, these bit on first setup:

1. **Layer-shell namespaces are app-defined and undocumented — probe.** Trigger surfaces first (`notify-send probe; sleep 0.3`) or empty namespace list. Waybar advertises as `"first"`, not `"waybar"`. Wrong namespace = no error, no warning, no effect.
2. **Mako rejects CSS `rgba()`** — only `#RRGGBBAA` hex. Bad parse silently kills the daemon; check `journalctl --user -u mako`.
3. **80% alpha looks opaque through 2 blur passes.** Calibrate at ~0.50–0.55 for normal surfaces, ~0.85+ for must-read-instantly (mako-critical). Sanity check: drop to `40` temporarily; if it goes glassy, alpha was too high.
4. **Mako's `outer-margin` doubles as the layer-shell surface size** → big blur halo at large values. Drop to ~6 when blur is on.
5. **`blur_ignore_transparent enable` on every layer block.** Required, no exceptions.
6. **`shadows_on_csd disable`** or GTK apps double-shadow.
7. **Pure-black shadows clash with Catppuccin.** Use `#1e1e2eaa` instead of `#000000aa`.
8. **Test single layer effects without a config edit:** `swaymsg layer_effects '"notifications"' '"blur enable"'`. Faster than reload-and-eyeball.
9. **Live-reload paths:** sway `swaymsg reload`; mako `systemctl --user restart mako`; waybar `pkill -SIGUSR2 waybar` (style only); fuzzel re-reads on each invocation; ghostty reloads on `ctrl+shift+,`.

---

### T3 Code as the agent cockpit (tried 2026-09-25, retried 2026-10-22, rejected)

**Superseded 2026-12-13** by [Agent flows live in T3 Code](#agent-flows-live-in-t3-code-the-terminal-is-substrate-not-the-cockpit-accepted-2026-12-13). Kept as the record of why the 2026-09 / 2026-10 trials failed, and what had to change before the flip.

[T3 Code](https://github.com/pingdotgg/t3code) is an open-source GUI for coding agents: one server per machine wraps agent CLIs, and desktop, web, and mobile clients connect to those servers. The September trial used pi through a Grok/ACP shim. Retried T3 0.1.1 with its native pi RPC provider in October, locally and on a remote host. It is much more viable now, but the retry confirms the rejection as my daily cockpit.

- Pi's prompts and skills work, along with many extensions, though not all. Native RPC support removes the ACP shim. Its documentation describes native sessions, forks, and tool approvals; those were not exercised in this retrial. The September ACP limitations should not be carried over as claims about RPC.
- T3 can replace murmur as the HUD for the conversations I run in it. That is a simplification, not a third status tool I have to keep alongside murmur. I also verified that `mu` works when the orchestrator is not running inside tmux: it can start tmux panes for its agents. T3 can host the orchestrator, but that does not give me the same view of every agent pane.
- Rendering and input are better. Markdown tables, HTML snippets, and images render properly. Copy and paste are much better, and dragging and dropping images works.
- Remote work is usable, and reconnecting takes little fuss. On restricted hosts, running the server as a detached mule job and forwarding through its SSH control master avoids session-channel contention. Other hosts can use T3's normal remote setup.
- T3's "Edit from here" covers my `/tree` use case well enough. Full conversation-tree navigation is different, but it is no longer a blocker for me. I still miss Ctrl-G into nvim to edit a prompt, and terminal-only extensions lose their UI. T3's embedded terminal is bad enough to be unusable for me.

The biggest objection is the loss of control. With tmux, SSH, and murmur, I feel in control of everything: I can inspect every agent, including each `mu_delegate`, attach to its pane, and see what it is doing. T3 puts the conversation in one app, with its own terminal panels and window-bound keybindings. Even though `mu` still works, I lose the direct visibility and control that make the current setup comfortable. The better rendering and simpler HUD do not make up for that today.

The general rule behind this verdict is [Agent tooling is composable layers](#agent-tooling-is-composable-layers-not-a-kitchen-sink-accepted-2026-11-11). T3 owns three layers and replaces the multiplexer, which is where the loss of control comes from.

**Reconsider if:** T3 lets me inspect and control every agent as directly as the terminal setup, while preserving the nvim prompt-editing workflow. Native pi support and workable remote access are already here; the remaining question is how much control I give up to use them. Pillar #11 still applies: T3 is young, fast-moving infrastructure compared with tmux.

---

### Rex as the multiplexer (tried 2026-11-03, rejected)

[Rex](https://www.superlogical.com) is Superlogical's (Mitchell Hashimoto's) terminal app and multiplexer in one, on libghostty: persistent sessions, built-in remote with real logins, OSC 7501 program status, a Lua config and a server API. It is free and closed source; the money is meant to come from a later layer, not the client or server. Tried it for a day and wired it into the stack: the `rex/` package (keys, owned defaults keys), a Rex branch in the nvim navigation keymaps, a third mu backend, `murmur rex-feed`, muzzle's queued-run status, and pane moves and follow splits in debrief and ramble.

**Closed source disqualifies it.** The multiplexer is a critical part of the workflow: every agent, tool and session runs inside it. That layer has to be one I can read, fix and keep running whatever its vendor decides. A free closed-source app from a company whose business model is still unannounced fails that on its own. The points below would matter only if this one did not.

- **The pitch is real but solved elsewhere.** Rex's best argument is no terminal inside a terminal: no tmux re-encoding the screen for Ghostty to parse again. [vtmux](https://github.com/martintrojer/vtmux) (tmux 3.8 as a drop-in, on libghostty-vt, one diffed frame per tick inside synchronized output) already fixes every rendering annoyance I had, and is my daily driver (Linux at the time, both OSes since; see [vtmux as the tmux binary](#vtmux-as-the-tmux-binary-accepted-2026-11-03)). Key echo is now about 10x faster than the 3–5 ms it published, so latency is no longer a gap.
- **It loses the status bar and murmur.** The status line built from murmur's counts, the muzzle pill, the poller segments and `@win_label`, the focus hooks and the `a` / `G` / `u` binds all go. The replacement is tab marks and a `murmur rex-feed` pane you have to look at. murmur does not read Rex panes.
- **Agent status and phone control are the wrong layer for a terminal.** By the time an agent's state reaches the terminal it is one OSC 7501 record. Agent state and orchestration belong above it: mu's task graph, murmur's pi events, Cursor's cloud agents, t3code. herdr and murmur already track agents better than Rex's protocol. Phone access is Tailscale plus mosh and `tmux attach`; Rex's iOS client is nicer, not new. Rex has the best layering of the bundles: it merges terminal and hosting, which is legitimate, and stays out of orchestration. But it owns presentation, and it is closed source; see [Agent tooling is composable layers](#agent-tooling-is-composable-layers-not-a-kitchen-sink-accepted-2026-11-11).
- **Remote is the real feature, and it does not fit.** It is not SSH: each host runs a Rex server, the client connects over HTTPS and WebSocket (TCP), and the server sends raw terminal output to each client's libghostty. Remote hosts therefore get native scrollback, selection, tabs and the same CLI as local, and the login server does real PAM logins. The caveats:
  - Authentication today is Tailscale identity only, with no keys or passwords. SSH-key support is "planned". Plain HTTP gives every caller full access.
  - Remote work hosts are not on the tailnet, and should not run a closed-source server with full access to my account.
  - The fallback, a host reached through an `ssh -L` socket, puts SSH back underneath and spends a session channel on a `MaxSessions 1` host.
  - It fixes the wrong problem. Remotes on my own network were never slow. On cloud hosts across the Atlantic the delay is the round trip, which no TCP transport hides. Only mosh's predictive local echo masks it, and Rex does not claim to do that.
- **Rex is for people who never wanted a tmux setup.** That is most developers, and a good product for them. It is not for someone with seventeen years of tmux, a working stack on top, and the same setup on Linux, macOS and ssh. Rex is macOS-only for now.
- **Each tool needs a backend.** vtmux runs everywhere, and every tmux plugin and script already works with it. Rex makes each tool add a backend, as I just did five times. Pillar #11 applies as well: Rex is a beta.

The Rex support already merged in mu, murmur, muzzle, debrief and ramble stays, but gets no new features. The `rex/` package, `_dotfiles_sync/rex_settings.py` and the nvim Rex branch go if Rex stays unused for a month or two.

**Reconsider only if:** Rex goes open source. Even then it has to run on Linux, *and* either vtmux stalls or Rex's remote gains key-based authentication *and* hides a transatlantic round trip better than mosh does. If vtmux stalls while Rex is still closed, the fallback is tmux, not Rex.

---

## Accepted (non-obvious)

---

### Agent flows live in T3 Code; the terminal is substrate, not the cockpit (accepted 2026-12-13)

Daily agent work — chats, one-shot helpers, multi-model crews, review gates, and landing — runs in [T3 Code](https://github.com/pingdotgg/t3code). Orchestration state is [`mu3`](https://github.com/mu-crew/mu3). The terminal stack (Ghostty + vtmux + murmur + the status line) stays for shells, editing, SSH, and long-running non-agent jobs; it is no longer where agent crews are driven.

This supersedes [T3 Code as the agent cockpit](#t3-code-as-the-agent-cockpit-tried-2026-09-25-retried-2026-10-22-rejected). The earlier rejection was right for the product and the stack of late 2026-10: classic `mu` needed attachable tmux panes, T3's embedded terminal was unusable as a daily shell, and giving up pane-level control bought too little. What moved:

- **Stock T3 is good enough as the agent surface.** Rendering, copy/paste, image drop, thread/worktree tools, Linked Environments, and `delegate_task` cover the cockpit job. The embedded terminal does not need to replace Ghostty + tmux for everything else.
- **Orchestration no longer requires tmux panes.** `mu3` is a durable unit DAG and landing verifier for T3; it never spawns panes and forbids classic `mu_delegate`. Visibility of each run is the T3 thread plus `mu3 status` / inline boards, not `tmux attach`.
- **Less terminal-focused is the point, not a side effect.** Agent attention used to live in murmur glyphs and pane hunting. With flows in T3, that HUD is optional for agent work. murmur and the status bar remain useful for the terminal world; they are not the daily agent cockpit.
- **The nix install matches the flip.** Flake input is `mu3`; `crew-init` runs `mu3 init` and no longer installs `@mu-crew/mu`. Skills point at `delegate_task` / `/mu3-*`, not `mu_delegate`.

What this is *not*: deleting tmux, murmur, muzzle, or mule. Remotes, build admission, session archives, and plain shells keep their owners. The layering rule in [Agent tooling is composable layers](#agent-tooling-is-composable-layers-not-a-kitchen-sink-accepted-2026-11-11) still holds — T3 + `mu3` own the agent view and orchestration layers; the terminal stack stays swappable underneath for non-agent work.

**Reconsider if:** T3 regresses enough that daily agent work is worse than pane-driven `mu` again; or a thinner view layer can steer `mu3` (or a successor) without owning process hosting, and that split is clearly better than today's bundle.

---

### Agent tooling is composable layers, not a kitchen sink (accepted 2026-11-11)

This is the principle behind the herdr, Rex and T3 Code verdicts. Agent tooling splits into four layers. Each layer is owned by a separate tool that talks to its neighbours through open interfaces, so any one tool can be swapped without touching the rest.

| Layer | Mine | herdr / cmux | Rex | T3 Code |
|---|---|---|---|---|
| Views (HUD, phone, GUI) | murmur, the tmux status bar | built in | tab dots, iOS app | desktop, web and mobile apps |
| Orchestration (tasks, delegates, review) | mu | built in | none | threads, worktrees, MCP subagents, handoffs |
| Process and session hosting | tmux (vtmux) | built in | the core product | the T3 server owns agent processes and terminals |
| Terminal | Ghostty | Ghostty | built in | embedded terminal panels |

- **herdr and cmux put agent features into the multiplexer.** Agent state ends up wherever the multiplexer happens to see it, and replacing either half means replacing both. See [herdr](#agent-state-awareness-tmux--murmur-not-herdr-accepted-2026-05-29).
- **Rex has the right scope and the wrong licence.** It stays in the bottom two layers and leaves orchestration to someone else, which is the correct split. Its one design fault is that it keeps presentation for itself. It lost on closed source, not on design. See [Rex](#rex-as-the-multiplexer-tried-2026-11-03-rejected).
- **T3 Code is not a layer above tmux.** It takes the top three layers and replaces the multiplexer with its own Node server and terminal panels. That is why I lost control there: I could not attach to every agent, the terminal was unusable, and keybindings were bound to its window. See [T3](#t3-code-as-the-agent-cockpit-tried-2026-09-25-retried-2026-10-22-rejected). It is the strongest open candidate for the *view* layer, not a replacement for mu plus tmux.
- **The "next-gen" path is better parts, not a new bundle.** vtmux replaces the core under tmux and is invisible to everything above it. mu stays the orchestration core and runs agents in panes I can attach to. Views stack on top: murmur, the status line, and possibly a GUI or phone client that reads and steers mu's tasks without owning the processes.
- **Prefer open protocols between layers.** OSC 7501 and similar standards let each layer change on its own. A protocol is welcome as one input to a layer. It does not replace the layer above it: 7501 is too thin to stand in for murmur or the status bar.

**Test for a new tool:** which layers does it own, and can the layers above it still plug in?

- **A candidate** owns one layer and talks to its neighbours through open interfaces.
- **An adjacent merge is allowed when the merge is the point.** Terminal plus hosting, merged to avoid rendering a terminal inside a terminal, is an example. Every layer above must still plug in through open interfaces: a session API, a protocol, programmable presentation.
- **A kitchen sink** owns orchestration, or locks the view layer so I can't draw my own. Borrow its ideas (pillar 5), not the bundle.

Applied:

- **herdr and T3** own orchestration, so they are kitchen sinks.
- **Rex** merges terminal and hosting, which is legitimate, and exposes Lua, a server API and OSC 7501 upward. That makes it architecturally the best of the three. It is docked for owning its own presentation: tab dots and the session picker, with no programmable status area. That falls short of locking the view layer, because other views can still be built on its server API (`murmur rex-feed` was one). It is ruled out on licence.
- **vtmux** gets most of Rex's rendering win with the layers kept apart and the view layer left open.

**Reconsider if:** a bundled tool exposes each of its layers separately, for example a T3 view that can show and steer agents that mu runs in tmux. Then judge it layer by layer.

**Amended 2026-12-13: agent view + orchestration accepted as a T3 + `mu3` bundle.** Daily agent flows moved into T3 Code with `mu3` as the durable coordination layer; see [Agent flows live in T3 Code](#agent-flows-live-in-t3-code-the-terminal-is-substrate-not-the-cockpit-accepted-2026-12-13). The kitchen-sink objection still applies to tools that *also* swallow the terminal substrate or lock presentation with no open seam — not to choosing T3 as the agent surface while Ghostty + vtmux keep non-agent sessions. The table's "Mine" column for Views / Orchestration is now T3 + `mu3` for agent work; murmur + tmux status remain for the terminal world.

---

### mise owns CLI tools on both OSes; brew keeps only casks and what mise can't do (accepted 2026-10-19)

The Mac installed its CLI tools from brew (and cargo for debrief/ramble/mdroots) with nothing declared, while Linux used a tracked mise manifest. The two lists drifted.

- **One shared list.** `mise/.config/mise/config.toml` holds tools used on both OSes. Per-OS extras link into `~/.config/mise/conf.d/` from `mise-linux/` and `mise-macos/`, so the OS split is which package links (pillar #8), not `os = [...]` conditions in a shared file.
- **Brew holds what mise can't.** GUI casks and Homebrew's `python3` for `dotfiles-sync`. Nothing else. (rsync 3 for museum-sync started here and moved to mise's `conda:rsync` in `mise-macos/`.) `homebrew/Brewfile.base` is what every Mac needs (terminal, fonts, Hammerspoon + Hyperkey, Caffeine, Chrome); `homebrew/.Brewfile` includes it plus an untracked `~/.Brewfile.local` for per-machine apps. node comes from mise on both OSes, so `npm i -g` lands in `~/.local` everywhere.
- **Nix flakes rejected** for this: Fedora atomic is a poor host for `/nix`, personal tools would need derivations, and nix-darwin still drives brew for casks. See the 2026-06-21 council in the session archive.
- **lesspipe dropped.** It only coloured plain `less`; `bat` (alias `b`) already pages long files through `less --quit-if-one-screen`.
- `.zshenv` puts `~/.local/bin` and mise shims ahead of `/opt/homebrew/bin`, so non-interactive ssh (murmur's collector) resolves the mise/npm copies.

**Reconsider only if:** mise loses Mac builds for several shared tools, or brew-only formulae creep back past a handful.

---

### Keep one-file packages that change behaviour, not just looks (accepted 2026-05-01, restated 2026-10-09)

The test for a one-file package isn't "does it only change colours?" but "would removing it degrade the workflow that uses the tool?". It came from briefly deleting the `tuicr/` theme override, whose white default was unreadable in nvim (tuicr is gone since 2026-10-09).

- `vale/` keeps: its `.vale.ini` sets `MinAlertLevel = suggestion` and the base style, which decides what vale reports at all.

**Reconsider if:** the tool behind the package is dropped.

---

### Consolidate the workflow around ramble, debrief and mdroots (accepted 2026-10-09)

Three own tools replace a spread of plugins and wrappers, and nvim shrinks to a rarely used hand editor.

- **ramble reads markdown and notes.** It replaces glow, the `m` reflow wrapper, tuicr for markdown files, and zk as the notes front end (zk-nvim, `zknew`, nvim's notes keymaps). `m` is the alias.
- **debrief reviews VCS diffs.** It replaces tuicr for diffs, and with it lazygit, redline.nvim, jj-fugitive (and fugitive-core), sl-fugitive, mini.git, mini.diff, `nvdiff` with `gvd`/`jvd` and the nvim tab-terminal helper. `d` is the alias.
- **mdroots is the markdown language server**, for ramble and nvim. It replaces `zk lsp` and marksman. It finds note roots by itself, so nothing needs a notebook marker.
- **nvim stays as vanilla as possible.** It is used rarely, for hand editing. Keep stock LSP maps and fzf pickers; don't add VCS views, review tools, or note-navigation keymaps that duplicate ramble or debrief.
- **Same pass, cut on history:** vecgrep.nvim (the CLI stays), `:Sh`/`:Shk`, the messages/notification history viewers, the TODO grep, the duplicate-keymap guard, and zsh `nv`, `mvln`, `serve`, `ffd`.
- **Kept on purpose:** the remaining mini modules, the fzf `<leader>f` pickers (zoxide included), the start screen and the `:TSSync` it runs, `:LspInfo` (now a one-line alias for `:checkhealth vim.lsp`), `hg-aliases.zsh` (work machine), `rmhist`, the `lt`/`llt` variants, every jj alias, and the `vale` package.

**Reconsider if:** one of the three stops being maintained, or hand editing in nvim becomes daily work again.

---

### Skills are single-agent discipline; orchestration is `mu`'s (accepted 2026-08-04)

The 2026-08 skills audit had to decide, repeatedly, whether to vendor skills that ship their own multi-agent machinery — superpowers' `subagent-driven-development` (503 lines), `dispatching-parallel-agents`, `requesting-code-review`; LifeOS `council`'s parallel debate rounds. The rule that fell out: a skill may describe *how one agent behaves*, never *how several are coordinated*.

- **The duplication is prose vs. a program.** `subagent-driven-development` is `mu`'s `implement → review → address → ship` DAG written as instructions the agent hand-executes. Vendoring it trades a real task graph, per-agent workspaces, and the cherry-pick flow for a description of them.
- **Orchestration skills assume a dispatch primitive.** They call `Task` / `subagent_type`, which pi doesn't have. `council` had been installed and broken for months for exactly this reason — every trigger word loaded 79 lines of SKILL.md that dead-ended at a nonexistent tool. Discovered only because the audit tried to run it.
- **The four superpowers skills kept** (`test-driven-development`, `systematic-debugging`, `receiving-code-review`, `verification-before-completion`) share the property that makes them safe: they change one agent's behaviour in one context, need no dispatch, and therefore compose with `mu` — including inside a `mu` worker pane.
- **`mu` stays out of this repo, not a vendored copy.** It's a real program with its own repo and tests. Originally `~/.agents/skills/mu` symlinked to its checkout; it now ships its skill and prompts as the `npm:@mu-crew/mu` pi package.

The operational form of this, plus nine other rules extracted from the same audit, is *Zen Of These Skills* in [`skills/README.md`](../skills/README.md).

**Amended 2026-10-02: one-shot delegation is `mu_delegate`.** The original reconsider clause ("pi gains a first-class subagent tool") was met by `mu`, not by pi. The `mu` pi extension, installed by `mu link pi`, ships a `mu_delegate` tool: one call spawns a `scratch` agent in its own pane, hands it the task, and posts its answer back as a follow-up. `council` now runs its members that way (one call per member per round, rounds sequential) and falls back to in-context only when the tool is absent.

- **pi-subagents-style packages rejected.** They come with built-in agent types and run hidden subagents: no pane to attach to, no way to steer one mid-run or keep talking to it, and the transcript collapses into a result. A delegate is a visible, attachable, steerable agent with an ad-hoc brief; that is the property worth keeping.
- **Not optional, not a second install.** `mu_delegate` ships with `mu link pi`; `MU_DELEGATE=0` is a kill switch, not a feature flag. `mu doctor` checks the extension and the skill, so `dotfiles-sync` adds no check of its own.
- The rule above still holds: a skill describes one agent's behaviour, and `council` only names the tool. Multi-step coordination with review gates stays a `mu` DAG.

**Reconsider if:** `mu` stops being the daily driver, or `mu_delegate` proves too coarse for skills that need it (e.g. they want results structured rather than as follow-up text).

**Amended 2026-12-13: daily driver is `mu3`.** Classic `mu` (tmux panes +
`mu_delegate` + pi package) is replaced by [`mu3`](https://github.com/mu-crew/mu3)
for T3 Code: unit DAG, review gates, landing proof, `/mu3-*` prompts, installed
by `mu3 init` via `crew-init`. One-shot helpers use T3 `delegate_task` (or the
harness native subagent); multi-step crews stay a `mu3` workstream. The nix
flake input is `mu3`; crew-init no longer calls `mu init` or registers
`@mu-crew/mu` as a pi extension. Historical sections above keep the `mu` names
they had when written.

---

### Gate the two unchecked languages: shellcheck and tsc (accepted 2026-08-01)

A repo-wide audit found `pi/` (2,955 lines of TypeScript) was prettier-formatted but never type-checked, and 37 shell files across 8 packages had no linter at all — the two largest ungated surfaces in the repo.

- **Measured, not assumed:** `shellcheck --severity=style` over all 37 shell files exits 0 with zero output today. The gate costs ~5 Makefile lines and zero remediation.
- `tsc` closes the TS hole. `ty` was verified to already resolve per-directory sibling `_common.py` imports correctly, so Python coverage was never the gap.
- This is a ratchet, not a testing policy change; [Tests are bug-driven](#tests-are-bug-driven-not-coverage-driven-accepted-2026-05-01-rewritten-2026-08-01) still stands.

**Reconsider only if:** either tool starts producing noise that outweighs the regressions it catches.

---

### Drop the Claude Code plugin; make `skills/` and `pi/` plain stow packages (accepted 2026-07-12)

Removed the Claude Code integration surface (`.claude-plugin/`, `hooks/`, the marketplace install flow) entirely, and converted the two agent source trees from a custom symlink fan-out to normal stow packages.

- **Claude removal:** Claude Code is no longer a supported harness. The universal `~/.agents/skills/` path already reaches every other agent (Codex, OpenCode, Pi, Cursor, Amp, Cline, Warp, OpenClaw); only Claude wanted its own plugin cache, and that special case earned its keep only while Claude was in use. `CLAUDE.md` became the canonical `AGENTS.md` (all agents read it).
- **Fan-out → stow:** `_dotfiles_sync/external.py` grew an ~88-line `_agent_link_apply` helper that hand-rolled per-item symlinks with pruning for skills and pi extensions. Both are now stow packages: `skills/.agents/skills/<name>/` and `pi/.pi/agent/extensions/*.ts` mirror `$HOME`, so `--restow` produces the same links with automatic pruning. Deleted the helper, both wrapper functions, the two apply-tasks, and the now-unused `relative_symlink_target`.
- **Why the skills refactor was blocked until now:** the Claude plugin bundled `skills/` with the plugin-relative shape `skills/<name>/SKILL.md` — a published marketplace contract. Restructuring to the `$HOME`-mirroring `skills/.agents/skills/<name>/` would have broken Claude's in-bundle skill discovery. Claude pinned the top-level `skills/<name>/` shape; removing Claude unpinned it, which is what made the stow conversion possible.
- **The one subtlety — folding:** the repo stows everything `--no-folding` (per-leaf) to avoid the shared-target fold bug. But skills *must* fold so each skill links as one opaque directory symlink — otherwise stow descends per-file and `.stowrc`'s global `README.md`/`LICENSE.*` ignore drops `unslop/LICENSE` and `detector/README.md`. So `skills` opts back into folding via `PackageSpec.fold`, and a `fold_anchors` mkdir (`~/.agents/skills/`) pins the fold level (without a pre-existing real dir, stow folds `~/.agents` into a single repo symlink). Pi extensions are all `.ts`, so the ignore never fires and they stow per-file under plain `--no-folding`.
- Net: fewer moving parts (one mechanism, stow, instead of stow + bespoke fan-out), and `pi`/`skills` now show up in `--check` package coverage like every other package.

**Mechanism superseded 2026-08-01:** stow is gone; the planner links skills as one directory each via `bundle_dirs`, so `fold`/`fold_anchors` no longer exist. See *Replace GNU Stow*.

**Reconsider only if:** Claude Code comes back as a daily driver (re-add the plugin surface).

---

### Quarantine the Fedora gaming layer into `fedora/gaming/` as an opt-out scope (accepted 2026-07-12)

The main rig's gaming/streaming/RGB stack (Steam, gamescope,
OptiScaler, MangoHud, GameMode, OpenRGB, controller-firmware) is a deliberate
break from the baseline's minimal-overlay rules — that break was already
accepted (why it earns its place is in
[`fedora/gaming/docs/DECISIONS.md`](../fedora/gaming/docs/DECISIONS.md)). The
problem was that it had *sprawled* across `fedora/os/`, `config/`, `bin/`,
`systemd/`, `data/`, `docs/`, and two repo-root packages (`gamemode/`,
`mangohud/`), so the baseline/break boundary was invisible and there was no way
to stand up a gaming-free work box from the same repo.

The fix:

- **Physical quarantine.** All gaming material moved under one namespace,
  `fedora/gaming/` (`os/`, `config/`, `data/`, `docs/`, plus a single `home/`
  stow package for what lands in `$HOME`). `fedora/` is now a clean minimal
  Sway baseline; `fedora/gaming/` is deletable as a unit. `gamemode`/`mangohud`
  configs folded in from repo-root (they were pure-gaming, a leak).
- **Opt-out scope.** `dotfiles-sync` gained a `gaming` scope, default-on for
  Fedora and dropped by `--skip-gaming`. Default-on because the daily driver
  *is* the gaming rig; the flag exists for work/laptop hosts.

Alternatives weighed:

- **A separate OS for gaming (SteamOS / Bazzite dual-boot).** Researched and
  rejected. SteamOS desktop mode is a stale, locked-down appliance; single-SSD
  dual-boot is bootloader-fragile and fights the "boring" pillar; a second
  drive + Bazzite would work but throws away the Sway gaming mode that already
  works. The complaint was repo hygiene, not a missing capability — wrong tool.
- **`~/.local/bin/gaming/` subdir for the helpers.** Rejected: PATH is set in
  two places (`zsh/.zsh/exports.zsh`, `environment.d/10-local-bin.conf`) and
  neither recurses; the gaming helpers are exactly the ones invoked
  non-interactively (SDDM session, `.desktop`, systemd unit), so a subdir would
  need *both* PATH entries edited — more surface to solve a cosmetic problem.
- **Opt-in `--include-gaming`.** Rejected: would force the main rig to pass a
  flag on every apply. Default-on + `--skip-gaming` matches actual usage.
- **Leaving `~/.config` reorg as a goal.** Dropped: stow decouples repo layout
  from `$HOME`, and almost nothing gaming lands in `~/.config` anyway
  (`/etc`, `~/.local/bin`, SDDM dirs). Repo cleanliness was the real, achievable
  win; `~/.config` cleanliness was neither the problem nor changed by this.

**Pillar fit:** #8 (the rig is a gaming box, but the *repo* serves many hosts),
#2 (one namespace + one scope flag, no framework).

**Reconsider only if:** the rig stops gaming (then `rm -rf fedora/gaming/` and
drop the `gaming` scope — the baseline is already clean), OR a second host also
needs gaming (the scope already supports it; no per-host branching required).

---

### Cmd+C / Cmd+V everywhere via Rainy75 firmware layer, not xremap (accepted 2026-05-28)

MacOS muscle memory wants one chord for copy/paste everywhere. Linux gives two: `Ctrl+C` in GUI apps, `Ctrl+Shift+C` in terminals (because `Ctrl+C` is SIGINT). Living with both was a constant low-grade annoyance — different motor program per focused-app type, no way for the brain to fork it cleanly.

The walk through the alternatives:

- **xremap with per-window-class rules** is the only thing that actually delivers "Super+C means copy in Chrome but stays uninterpreted in foot." Rejected: not packaged in Fedora, needs `cargo install`, needs a udev rule on `/dev/uinput` plus `input` group membership, needs a user systemd unit. Too much infrastructure for a chord preference (pillar #1, #4). Vendoring the static-linked binary was considered — rejected for the same reasons plus opacity in `jj diff`.
- **keyd / input-remapper** are in Fedora but global-only on Wayland. No per-app context means any Super→Ctrl remap turns terminal Super+C into SIGINT. Dead end.
- **Sway-level synth with wtype** can't scope bindsym per focused window without a focus-watcher hack. Racy, not worth it.
- **Going back to defaults** (`Ctrl+Shift+C/V` in terminals, `Ctrl+C/V` in GUI) is the obvious right answer for most people, and was briefly accepted. The two-chord cognitive split never embedded after years of trying.

The accepted solution: **the programmable keyboard does the translation in firmware.** Rainy75 supports VIA. Left Cmd is `MO(1)`; on layer 1, `C`→`LCTL(KC_INS)`, `V`→`LSFT(KC_INS)`, `X`→`LSFT(KC_DEL)`. `Ctrl+Insert` / `Shift+Insert` / `Shift+Delete` are the universal Linux legacy clipboard chords that every GTK/Qt/Chromium app and every terminal already honors. The terminal needs one additive line: Ghostty already copies on `Ctrl+Insert`, and `keybind = shift+insert=paste_from_clipboard` moves `Shift+Insert` off its default primary-selection paste.

Right Cmd stays raw Super so the sway `$mod+...` universe is untouched. Asymmetric split, one hand each.

Why this is the right layer:

- Firmware doesn't care about Wayland security, app focus, or distro. The remap lives below the OS entirely.
- Zero new infrastructure: no daemon, no udev rule, no group, no systemd unit, no COPR, no vendored binary. Repo policy intact.
- Additive at the terminal layer: every existing chord (`Ctrl+Shift+C/V`, `Ctrl+C` = SIGINT, mouse-selection-to-clipboard) still works. Anyone with standard Linux muscle memory hits zero surprises.
- Portable: the keyboard does the same thing on any host. macOS users get Cmd+C natively from Mac mode (Win key remapped to Cmd position by firmware), so no layer needed there.

**Reconsider only if:** the Rainy75 dies and the replacement keyboard lacks programmable layers, OR an app appears in the daily stack that ignores `Ctrl+Insert` / `Shift+Insert` (rare — some Electron and Java Swing apps).

---

### Waybar is a restrained statusline, not a widget strip (accepted 2026-05-23; geometry revised 2026-09-20)

Waybar should visually read as the topmost statusline of the Sway/tmux/nvim stack. The old slash/backslash spacer layout made it feel like floating text with decorative separators. The current design uses compact rounded pills only for navigation, selection, and states that need attention. Weather and the clock remain plain text on the translucent bar.

Several more colorful variants were tried first: full pastel fills, then high-alpha pastel cluster backgrounds, then only selected pastel clusters. Dark text on pastel blocks was very legible, but it reduced refinement and fought the terminal-first desktop. The accepted compromise is deliberately bland: surfaces for structure, lavender only for the active workspace, red only for warnings and offline states. Rounded geometry now matches Swayward's windows without turning every module into a widget.

The custom spacer modules were removed because CSS margins provide separation without extra config objects. Unused modules (`sway/mode`, `battery`, `backlight`) were also removed because they were configured but not displayed. `sway/mode` can return if Sway binding modes become part of the workflow; today resize is done through direct keybindings.

A one-pixel seam under the bar on bright wallpapers appears to be a Sway/Wayland fractional-scale artifact (`scale 1.5`) rather than a Waybar border. CSS borders, padding, and negative Waybar margins did not fix it reliably. Keep the bar slightly translucent (`alpha(@base, 0.75)`) and avoid spending more time on the seam unless it becomes worse or an upstream fractional-scale fix lands.

### nvim format-on-save uses a hand-rolled LSP → CLI fallback, not conform.nvim / none-ls (accepted 2026-05-15, superseded 2026-09-11)

**Superseded 2026-09-11** by the review-slim cut: nvim no longer formats on save. Trailing whitespace is highlighted (`mini.trailspace`) but not trimmed on `:w`. Formatting is `make format-*` (ts/json/css) and the agents' job; nvim does not run prettier/stylua/shfmt.

What it was: ~30 lines in `format_on_save.lua` that tried LSP formatting, then fell back to a filetype → CLI table (prettier, stylua, shfmt) over `vim.system` stdin. `conform.nvim` was rejected as a plugin wrapping shell-outs to binaries already on `$PATH` (pillars #2, #4, #5); efm-langserver as swapping a plugin for a daemon. If this comes back, start from that design, and use `prettierd` if prettier's 150–300 ms start bites.

**Reconsider only if:** reviewing again becomes writing, and format-on-save for markdown/lua/sh is worth owning locally rather than leaving to agents and `make format-*`.

---

### Ghostty on Linux too, plain launches, no foot (accepted 2026-10-28)

Replaces the Linux half of ["Each OS gets its native terminal"](#each-os-gets-its-native-terminal-foot-on-linux-ghostty-on-macos-accepted-2026-05-15-linux-half-superseded-2026-10-28) below. Ghostty 1.4 fixed the two things that kept it off Linux, and measuring it on this machine settled the text weight problem foot never could.

**Why it is worth it:** one terminal and one config on both OSes, and the move deletes infrastructure rather than swapping it: the foot server unit and its stop-timeout drop-in, the vendor masks, the theme template, and the wallpaper picker's Sixel workarounds all go. Unification plus net deletion is the case; the text weight made it tip.

- **Text weight, measured.** Same method as ["Foot text weight"](#foot-text-weight-plain-hack-regular-no-renderer-setting-thickens-it-accepted-2026-10-03-replaces-the-2026-09-26-gamma-pick): Hack Nerd Font Mono 12pt, opaque Mocha, grim screenshots in physical pixels at 1.5x. Coverage: foot 15.1%, Ghostty default (`linear-corrected`) 15.5%, **Ghostty `alpha-blending = linear` 18.1%** (3px stroke, Hack's shape kept, bold/regular 1.14 against foot's 1.22). Hinting variants were within ±0.5%. `alpha-blending = native` greys the background on Linux. `font-thicken` is CoreText-only: byte-identical screenshots under FreeType, matching the source.
- **Fractional scaling.** 1.4's EGL/DMABUF renderer draws at the true 1.5x scale; earlier GTK builds blurred.
- **Images.** Ghostty has no Sixel; Kitty graphics go through tmux passthrough (`allow-passthrough on`, already set). Measured working: direct, passthrough-wrapped, Unicode placeholders, fzf preview, yazi (detects `Kgp` inside tmux on its own). The `wallpaper` picker switched to Kitty placeholders, which deleted the fixed canvas, the colour quantize and the payload cap that foot's Sixel needed. Plain placement (`a=T` without `U=1`) draws at the real cursor, which under tmux is fzf's prompt line, not the preview box.
- **Plain launches, no daemon.** Measured window-mapped latency: footclient 19 ms, `ghostty` 240 ms, `ghostty +new-window` to a running instance 62 ms. The shared instance needs its own unit (upstream's calls a bare `ghostty` systemd can't find) and one crash closes every window, which is the failure mode this repo already met (the 2026-04-30 OOM). Always-in-tmux makes a window cheap and losing one free, so one process per window wins. 240 ms is the price.
- **Popups use `--class=ghostty.<name>-float`.** GTK rejects an app id without a dot (`invalid 'class' in config, ignoring`), so the sway rules match `^ghostty\.<name>-float$`.
- **Built from source, not packaged.** No Fedora package, and the COPRs have blocked Atomic rebases before. `ghostty/build-ghostty.py` builds signed release tarballs only (minisign key, Zig sha256) in a `ghostty-build` toolbox, into `~/.local/opt/ghostty-<ver>`. Sericea lacks gtk4-layer-shell, so the toolbox's copy rides in the prefix's `lib/` via RPATH; nothing is layered.
- **Removed, not replaced:** the foot package and theme template, `sway-foot-server.service` and its drop-in, the `foot-server` vendor masks, tmux's `foot*` features line.
- **Pillar fit:** #1 still holds for the substrate (tmux owns sessions; the terminal stays narrow), #2/#3 (one config, every line explained), #8 rewritten: one terminal on both OSes, each split by package (`ghostty-linux`, `ghostty-macos`).

**Reconsider if:** Ghostty has a second OOM-class incident, a release breaks the toolbox build or drops Kitty placeholders through tmux, or 240 ms launches start to grate (then add the single-instance unit and `ghostty +new-window`).

**Looking ahead, since resolved:** Superlogical's Rex (from Ghostty's author, on libghostty) was the terminal-plus-multiplexer this entry expected to evaluate. It was tried on macOS on 2026-11-03 and rejected, closed source alone ruling it out; see [Rex as the multiplexer](#rex-as-the-multiplexer-tried-2026-11-03-rejected). The tmux-side fix for double rendering is vtmux, a tmux drop-in on libghostty-vt, so the passthrough workarounds above stay.

---

### Each OS gets its native terminal: foot on Linux, Ghostty on macOS (accepted 2026-05-15, Linux half superseded 2026-10-28)

Replaces the brief alacritty-everywhere experiment ([above](#alacritty-as-the-cross-os-terminal-tried-2026-04-30-reverted-2026-05-15)). Principle: **let each OS bloom in its own direction.** Most-native-per-platform beats same-everywhere.

- **Linux → foot.** Ships in Sericea. Wayland-native. Run as a server (`sway-foot-server.service`); `footclient` spawns near-instant windows sharing one process — right shape for sway's many-windows model. fuzzel and waybar launch `footclient` directly.
- **macOS → Ghostty.** The most macOS-native option: native AppKit, real app-bundle launch, single-process tab/split model aligned with Mission Control. 2026-04-30 OOM acknowledged as a known risk; daily `~/.zsh_history` snapshot is the mitigation that keeps it survivable.
- **Shared behavior lives in tmux/zsh.** Always-inside-tmux means the terminal's job is narrow: rendering, input, clipboard, current-Space window creation.
- **No fallback chains.** Hammerspoon binds Ghostty-only; sway binds footclient-only. If a daemon is down, fix the unit.
- **Pillar fit:** #8 (each OS gets its native primitive), #4 (best fit per OS, not a both-sides compromise), #2 (foot ships in Sericea; Ghostty is the macOS native option).

**Reconsider only if:** Ghostty has a second OOM-class incident (then revisit, likely WezTerm or back to Alacritty), OR foot regresses on Wayland, OR always-in-tmux stops holding.

**Superseded on Linux** by ["Ghostty on Linux too"](#ghostty-on-linux-too-plain-launches-no-foot-accepted-2026-10-28) above: Ghostty 1.4's renderer and `alpha-blending = linear` beat foot on the measured text weight.

---

### Foot text weight: plain Hack Regular; no renderer setting thickens it (accepted 2026-10-03, replaces the 2026-09-26 gamma pick)

*Historical: foot is gone. Ghostty's `alpha-blending = linear` delivers the in-between weight this entry looked for; see ["Ghostty on Linux too"](#ghostty-on-linux-too-plain-launches-no-foot-accepted-2026-10-28).*

Hack Regular read too thin on the 1.5x-scaled 4K output. The goal was text slightly fuller than Regular and still short of Bold. Hack is built on DejaVu Sans Mono and ships only Regular and Bold, so it has no in-between face.

**The 2026-09-26 pick was wrong.** It chose Hack Regular plus foot's `gamma-correct-blending=yes`, judged by eye in side-by-side windows. On 2026-10-03 the same text was measured from screenshots, and gamma blending changed nothing: 861 vs 858 ink per column, the same stroke coverage. Impressions by eye were unreliable in both directions. Hack with FreeType stem darkening looked clearly fuller, then measured within 2% of plain Hack. The measurements are below.

Measured 2026-10-03, Hack 12pt on Catppuccin Mocha with an opaque background. "Coverage" is the share of pixels in a text line at least half-bright.

| Setup | Coverage | Stroke |
|---|---|---|
| foot, Hack Regular, gamma off or on | 14.4% | 2px |
| foot or Alacritty, Hack Regular + FreeType stem darkening | 14.5% | 2px |
| Alacritty, Hack Regular | 14.4% | 2px |
| foot, Iosevka Term SS04 Medium | 17.4% | 3px |
| foot, GeistMono Medium | 17.9% | 3px |

Ruled out:

- **Renderer settings:** gamma-correct blending, FreeType stem darkening (`FREETYPE_PROPERTIES=autofitter:no-stem-darkening=0` with autohinting), and switching to Alacritty all render Hack within about 2% of each other. Linux has no setting like Ghostty's macOS-only `font-thicken`.
- **Synthetic bold (`embolden=true`):** Alacritty's only stroke control on Linux. Both earlier sessions found it about as heavy as real Bold, so bold text stops standing out. (The 2026-09-26 measurement of it may share the scaling mistake noted below.)
- **Hack Bold for all text:** very full, and bold text can't be told from normal text.
- **JetBrainsMono Medium:** right weight, too angular.
- **Iosevka Term SS04 Medium:** right weight, but about 15% narrower, and its Bold is barely heavier than its Medium.
- **GeistMono Medium:** right weight, same width as Hack, and the font Ghostty uses on macOS. Judged worse than Hack side by side on 2026-10-03, and it has no italic faces.
- **The rest of Nerd Fonts v3.5.1:** all 72 packages, 332 upright Mono faces, measured from the font files at 24px (12pt at 1.5x). The closest nine then ran in foot, measured from screenshots against Hack Regular's 14.6% coverage: Fira Code Retina 14.4%, Monaspace Neon 15.0%, Go Mono 15.3%, Cascadia Mono 15.5%, Noto Sans Mono Medium 15.9%, Lilex Medium 16.1%, Fira Mono Medium 16.2%, IBM Plex Mono Medium 16.9%. None was worth a switch.
- **Adwaita Mono:** Fedora's package ships only Regular and Bold.

The pick is **plain Hack Regular**, with Hack Bold for bold text and no renderer tweaks. Every heavier option either looked wrong or stopped bold text standing out, and the renderer settings that sounded like an in-between step measured as no change. `gamma-correct-blending` is off: it did nothing measurable, and a line that claims an effect it doesn't have misleads the next attempt.

**Measuring:** screenshots are in physical pixels (3840 wide at 1.5x), while sway reports window geometry in logical pixels (2560 wide). Multiply sway's `rect` by the scale before cropping, or the measurement covers the wrong part of the screen. Compare with opaque backgrounds (`-o colors-dark.alpha=1.0`), since the wallpaper otherwise changes the numbers.

Foot has a server/client split. `footclient` windows keep the config the server loaded, so a font change needs `systemctl --user restart sway-foot-server`. A standalone `foot -o 'font=...'` window reads config fresh, which makes it the way to compare candidates without touching open windows.

**Reconsider if:** a Hack-shaped font with a real Medium face appears, or the background moves to light, where the weights need measuring again. Measure candidates rather than judging them by eye, then still look at the winner: GeistMono won on numbers and lost side by side.

---

### vtmux as the tmux binary (accepted 2026-11-03)

[vtmux](https://github.com/martintrojer/vtmux) is a drop-in tmux 3.8 in Rust on libghostty-vt: same CLI, config, formats, hooks and control mode. I wrote it to fix my own nits with tmux, and it is my daily driver on Linux and macOS, installed as `~/.local/bin/tmux`. The reasons (rendering, memory, CPU, live upgrades) and their measurements are in its README; they are not repeated here.

- **It keeps the substrate.** Every argument above for tmux (plugins, `vim-tmux-navigator`, `tmux-fingers-rs`, tsesh, mu-crew's wiring, seventeen years of muscle memory) still holds, because vtmux is tmux to every script and plugin. That is the difference from herdr, tuios and Rex, which each ask for a new substrate.
- **The config stays plain tmux.** vtmux-only options sit behind `%if "#{vtmux_version}"` in `.tmux.conf`, so the same file works under real tmux.
- **Pillar #11 fit.** vtmux is a beta with one maintainer, but that maintainer is me: it is human-owned, and the person accountable for it is the one running it. It is heavily tested: compatibility is checked against tmux's own regress suite and a behaviour oracle recorded from real tmux 3.8. What it lacks is a track record, and that is covered by leaving costing nothing: point `~/.local/bin/tmux` back at real tmux and nothing else changes.

**Reconsider if:** vtmux loses a session or data, OR it stops being drop-in (a plugin or script needs a vtmux branch), OR it stalls. The fallback is real tmux, not another multiplexer.

---

### Tmux owns in-buffer text ops; the terminal owns only what it structurally can (accepted 2026-05-02, revised 2026-05-15)

Recurring temptation: every modern terminal (Alacritty, Ghostty, foot) has hint/url-picker/vi-mode. Each overlaps with tmux copy-mode + `tmux-fingers-rs`. Resist.

**Killer fact, given always-inside-tmux:** the terminal operates on the *viewport* — the rendered frame tmux paints. It cannot see tmux's per-pane scrollback. So terminal vi-mode "scrollback" is just the current frame, terminal hints can't match buffered content, and the terminal can't paste back into the active pane.

| Use case | Owner | Why |
|---|---|---|
| Scrollback search/nav/copy | tmux copy-mode | sees per-pane history |
| Pattern-pick + paste back | `tmux-fingers-rs` (`prefix + Tab`) | one-keystroke paste-back |
| Open URL in browser | terminal | Ghostty Ctrl/Cmd+click |
| RGB / undercurl | terminal | wired via `terminal-features` |

**Carry-over notes worth keeping:**

- `Ctrl-v` rectangle-toggle and `Alt-Up`/`Alt-Down` shell-prompt jumping (OSC 133) live in copy-mode-vi.
- tmux 3.6a's OSC 133 parser accepts only BEL, not ST (despite the man page).
- OSC 133;A from precmd gets stomped by zsh's prompt-redraw — embed in `PROMPT` via `%{..%}`.
- Terminal link handling is *not* expanded to non-URL patterns; those belong to tmux-fingers.

**Reconsider only if:** workflow stops being always-inside-tmux, OR terminal gains structural access to tmux scrollback (would need IPC tmux doesn't expose), OR tmux copy-mode regresses.

---

### Per-tool learning guides, authored as Markdown under `guides/` (accepted 2026-05-01)

Browser-friendly walkthroughs with quizzes for keyboard-heavy tools where forgetting a binding costs time. Each per-package README links to its matching guide.

- Originally hand-written HTML with ~85% duplicated boilerplate (~188 KB). Replaced with `guides/*.md` rendered by stdlib-only `guides/build.py` to gitignored `guides/build/*.html`. One CSS, one JS, one wrapper template. `make {build,serve,check}-guides`.
- **Why Markdown + tiny Python over Hugo/mdBook:** Hugo would add a binary dep for a 5-page site whose features (tabs, quizzes, scoreboard) Hugo doesn't model anyway. Python is already required by `_dotfiles_sync`. Pillars #2, #3, #5.
- **Why a Markdown subset:** the format needed is tiny (headings, bullets, inline code/bold/links, ```` ```quiz ```` blocks with TOML). Constrained format → ~80-line renderer, zero third-party dep.
- **Why `guides/` not `docs/`:** source is Markdown, gets committed; HTML is build artifact in gitignored `guides/build/`. Pillar #10 (source next to its build target).

- **`NVIM.md` dropped 2026-10-19:** nvim is a rarely used hand editor now, and the guide had to be edited in every nvim trim.

**Reconsider only if:** an individual guide stops being opened over 12 months (delete just that one), OR the Markdown subset has to grow far enough that a real library is cheaper than maintaining the renderer.

---

### Keep `_dotfiles_sync/` split across small modules (accepted 2026-05-01)

Audited the 12-file split (1,395 lines, largest file 291). Considered collapsing.

- Smaller files win on readability per file. Directory listing reads as a TOC.
- Collapsing would save a few cross-imports at the cost of 250-line modules with multiple concerns.
- `model.py` is types-only Java-style; cross-imports between `external.py` and `integration_checks.py` smell mildly. Acceptable.

**Reconsider only if:** module count crosses ~20, OR cross-imports form a real cycle, OR a single function needs to span three modules.

**Trigger reached 2026-11-09:** 20 modules (3.3k lines, largest `render_theme.py` at 543). The `*_settings.py` files (cursor, pi, rex) are the likely merge candidates. Not yet re-audited.

---

### Replace GNU Stow with an in-repo symlink planner (accepted 2026-08-01)

Stow was doing very little. We passed `--no-folding` on 33 of 34 packages, which turns off its signature feature, then regex-scraped its English output to recover the package/source/target structure we had just handed it.

- **Deleted the seam.** Seven of thirteen functions in `stow.py` existed only to talk to stow: probe the binary, filter its chatter, parse conflicts, parse foreign targets, map an output line back to a package. `package_for_conflict` was recovering information we passed in.
- **One ignore rule set, not two.** `.stowrc` fed stow; `repo_checks` hand-reimplemented stow's matching so the backlink audit could agree with it — including a `SystemExit` guard for stow's footgun that slash patterns silently never match. Now `ignore.py`, shared by planner and audit.
- **Folding became a declaration.** `fold` + `fold_anchors` + pre-`mkdir` existed to coax stow into linking `~/.agents/skills/<name>` rather than folding `~/.agents` whole. Now `bundle_dirs = (".agents/skills",)` says it outright.
- **Conflicts are objects.** `LinkState` (OK / MISSING / STALE / CONFLICT) replaces string matching, so `--check` reports per-link instead of forwarding stow's stdout.
- **Not a line-count win.** ~360 removed against ~265 added; roughly break-even. The case is bug density: three bugs fixed in one audit (the package-skip index, the dead slash-path branch, and the ignore scan) were all in the seam, none in the linking.
- **Verified against a golden capture.** All 158 stow-created links reproduced byte-for-byte, in the plan and in a real `--apply` to a scratch target. The other 4 repo-pointing links in `$HOME` turned out to be `mise` and `systemctl enable` artifacts, never stow's.

**What we gave up:** `stow -t ~ zsh` as a bail-out on a machine where `dotfiles-sync` is broken. Pillar #6 already says recreate rather than restore, and a fresh machine runs `--apply` anyway.

**Reconsider if:** the planner develops edge cases stow had already solved — cross-device links, adopt semantics, or partial-`$HOME` states — faster than the tests pin them.

---

### Tests are bug-driven, not coverage-driven (accepted 2026-05-01, rewritten 2026-08-01)

Was "no unit tests for the control-plane"; three amendments in one day inverted it (44 → 288 checks, seven directories). Restated as a rule rather than a pile of exceptions.

- **Earns a test:** it can fail *without you noticing* — headless renderers, silent wrong answers, destructive/unattended paths.
- **Does not:** being large, complex or important. Loud failure is covered by pillar #3. Still bare on purpose: `compact_condition`, `infer_remote`, most of `wallpaper`, `local-bin/`, most of `fedora/bin/`.
- **Write it when the bug lands**, not before. Every suite here pins something that already broke; `wallpaper`'s found a live data-loss bug while being written.
- **A test that cannot fail is worse than none.** Two shipped in one session, both asserting things true regardless of the code. Break the code, watch it fail, then commit.
- **Location:** repo-internal under the package; for linked scripts, beside the script (`sys.path[0]` colocation), kept out of `$HOME` by the `tests` rule in `ignore.py`. If no `make` target discovers it, it is not a test.

**Reconsider if:** test code outgrows script code without a bug history, OR `check-all` (~32s) gets slow enough you skip it, OR you are writing a test to satisfy the rule rather than pin a failure.

---

### Split the repo control plane into `dotfiles-sync` + `_dotfiles_sync/` (accepted 2026-04-27)

Replaced a ~1300-line bootstrap script with a root entrypoint (`dotfiles-sync`) and a repo-local Python package (`_dotfiles_sync/`; `stow.py` became `link.py` with the stow removal, 2026-08-01). Cross-cutting repo docs moved to `docs/`; the tiny `vscode/` pseudo-package was demoted to `docs/VSCODE.md`.

- Driver: the old script mixed stow orchestration, package inventory, pinned clones, agent fan-out, drift checks. No longer read like intentional software.
- Top-level stow packages, `fedora/`, `skills/`, and `pi/` all stayed put.
- Improves #1, #3, #10. Tax is one new directory.

**Reconsider only if:** control plane shrinks below ~300 lines (collapse the split), OR grows into a reusable tool (promote to standalone).

---

### Switch to `martintrojer/tmux-fingers-rs` (accepted 2026-04-27)

Replaced `Morantron/tmux-fingers` (Crystal) with a personal Rust port.

- **Driver:** Crystal toolchain is painful on macOS and Linux. Homebrew's formula lags, distro packages are inconsistent, LLVM dep makes container builds slow. Upstream's prebuilt binaries are Linux x86_64 / Intel macOS only. On Apple Silicon and the Linux laptop, the real path was "install Crystal first" — which kept failing. Rust port: `cargo install` works everywhere.
- **Why this looks like it contradicts "vendor tmux plugins" above:** that entry rejected *forking* on the grounds that fingers was too large to rewrite and a fork would freeze upstream. The Rust port already exists with feature parity. Upstream tracking is preserved via an `upstream-crystal` branch that fast-forwards from Morantron's master; new commits get manually ported with `Port:` messages.
- Installed via TPM (`set -g @plugin 'martintrojer/tmux-fingers-rs'`); binary is `tmux-fingers-rs` so it can coexist with upstream on `$PATH`. All `@fingers-*` option names unchanged.

**Reconsider if:** Crystal's install story improves dramatically, OR porting upstream becomes >1 hr/quarter, OR a critical upstream fix lands and we're slow to port twice in a row.

---

### Agent state awareness: tmux + murmur, not herdr (accepted 2026-05-29)

**Current state (2026-11):** tmux is the substrate (the vtmux build where installed; `.tmux.conf` gates its options on `#{vtmux_version}`). [murmur](https://github.com/mu-crew/murmur) owns agent state across machines, mu orchestrates, and mule holds long remote jobs on session-capped hosts. The tmux wiring lives in [mu-crew/dotfiles](https://github.com/mu-crew/dotfiles); this repo keeps placement and theme. `agent-attention`, `tms` and the `herdr/` package are gone. herdr, workmux, tuios and Rex were each considered and rejected. The dated sections below record how it got here; in them, the first section's `agent-attention` design is history.

herdr (`github.com/ogulcancelik/herdr`) is a Rust terminal multiplexer purpose-built for coding agents. It replaces tmux and adds per-pane agent-state detection (`idle / working / blocked / done`), a cross-workspace urgency sidebar, a socket API for agents to drive panes, and persistence with session restore.

Evaluated it against the existing tmux setup. Decision: stay on tmux, port the one idea that earns rent (agent state awareness), skip the rest.

- **What herdr does better:** real-time agent-state sidebar across workspaces. Our old `agent-attention` script had a binary flag (`!` or nothing). herdr's model is richer.
- **What we'd lose:** `vim-tmux-navigator` (prefix-free nvim↔tmux pane movement), `tmux-fingers-rs` (hint picking), `tms` session recipes, the TPM plugin ecosystem, 17 years of tmux stability, and full control over the status bar. herdr's always-visible left sidebar wastes screen real estate for information you only need occasionally — `prefix+a` surfaces the same data on demand without a permanent column tax. herdr is v0.x, one maintainer, AGPL, with active churn.
- **What we built instead:** upgraded `agent-attention` from a binary attention flag to a three-state push model (`working / blocked / crashed`) using an `IntEnum` with urgency as the value. Pi's extension pushes state on `agent_start`, `agent_end`, and `session_shutdown`. A pid-liveness reaper detects crashes (zero-fork `os.kill(pid, 0)`). Events are stored in SQLite WAL for crash detection and picker history; `@agent_state` tmux window option is the authoritative display state, written by the extension (direct tmux calls for `agent_end`/`session_shutdown`, Python script for `agent_start` which records the pid). Status pill and window glyphs color by state. `prefix+a` popup groups by urgency with idle agents at the bottom.
- **Design rule applied:** port the idea, keep the substrate. tmux is the substrate. herdr is a collection of ideas, one of which was worth stealing. Generalised 2026-11-11 as [Agent tooling is composable layers](#agent-tooling-is-composable-layers-not-a-kitchen-sink-accepted-2026-11-11).
- **Scope guard:** push-only, no terminal scraping. Pi extension resolves the tmux pane at load time via `tmux display-message` (works across toolbox/container boundaries where `TMUX_PANE` is stripped). Other agents (codex, opencode) still emit the old single-bit `blocked` signal via the `notify` subcommand — they don't get `working` or `done` because they don't push `agent_start`/`agent_end`, and their own signals can't stand in: opencode's `session.idle` fires both for "finished" and "waiting on you", and codex's `notify` carries no state at all, so inferring `done` would mean guessing or scraping. It cuts the other way too: pi has no permission *event* (approval is an in-process `ctx.ui.confirm()`), so its unfocused `agent_end` writes `done` and `blocked` is now notify-only. Capability table in [`tmux/README.md`](../tmux/README.md#harness-support).

**Reconsider if:** something extraordinary happens. tmux has been the terminal substrate for 17 years and the switching cost is total.

**Extended 2026-08-09 — two more herdr ideas ported.** The decision matured rather than changed: same substrate, same push-only rule, two more borrowed ideas.

- **Per-agent glyphs instead of a rollup count.** `status-ai` now renders one glyph per running agent, grouped into contiguous colored runs, urgency-descending, behind a robot icon (the `AI` label is gone — the icon is the label). "Three working, one blocked" is a shape you read, not a number you decode.
  - **Amended 2026-08-10 — per-state rollup replaces the global `+N` tail.** The shipped version fitted runs into a 10-glyph budget and summarised the overflow as one muted `+N`, which erased *state identity*: `x !!! >>>>>> +3` and `x vvv >>>>>> +3` are different fleets that render alike, and a five-state fleet collapsed nine agents into a `+10` from which nothing could be recovered. Now each run repeats its glyph up to `ROLLUP_THRESHOLD` (3, chosen on a live render) and reads `<N><glyph>` past it, so no state is ever swallowed. At or below the threshold the output is byte-identical to before — this is a better failure mode for large fleets, not a redesign of the common case. The glyph cap is retired as redundant (a run is now at most a number plus one glyph), but the reason it existed is not: `.tmux.conf` re-expands `@ai_status` through `#{E:...}`, so the length of the value must not be upstream's to choose. Digits are not self-bounding, so `MAX_COUNT = 999` inherits that job and a count of `10**400` renders `999+▶`.
- **The seen/done bit.** A finished-but-unseen agent gets its own state, `done`, with a teal `✓`. It outranks `working` in the urgency order because state urgency ranks *what wants you*, not *what is busy*: a working agent needs nothing from you, a finished one is waiting. `done` is cleared by focusing the pane — it is an unread marker, not a result.
- **State filters as an axis, not a search.** `prefix+a` binds `ctrl-a/b/w/d/x` to all/blocked/working/done/crashed, filtering rows rather than typing into the query, plus a `◆` current-window marker and an event-history preview pane.
- **The boundary that held.** We took the state vocabulary and the display grammar. We still refused the permanent sidebar, live refresh inside the modal (it renders a snapshot; reopen it if you want fresher), and the row-token config DSL. Port the idea, keep the substrate — and keep the config a tmux config.
- **The modal-vs-pane trade decides everything else.** herdr pays a permanent column of screen for information you need a few times an hour. `prefix+a` pays a keystroke on demand instead. Everything above follows from that: the status segment must compress to a glyph run because it is always visible, and the picker can afford preview panes and filter keys because it is not.

**Confirmed 2026-08-10 by running it, not reasoning about it.** The 2026-05 decision was made from the outside, which is a weak way to reject a tool. So herdr got real dotfiles ([`herdr/`](../herdr)), the tmux keymap ported onto it, and a day of actual use. Outcome: back on tmux. The entry stands, now on evidence.

- **What the eval cost, and why it was still cheap.** One package, one backend seam in `tms`, and no change to tmux. `tms` now runs on either substrate from one file and one `tms.toml`, so the switch back was a shell away rather than a revert. Keeping herdr installed and configured means re-testing later costs a `prefix+b`, not another day.
- **The stated objection was right but for the wrong reason.** "Permanent column tax" was the 2026-05 argument. Measured, the compact rail is 4 columns — 1.5% of width on this display, 2.8% of cells including the tab row. That is not what grates. What grates is that it is *fixed and left-edge*: herdr exposes `sidebar_width`/`min`/`max`, `sidebar_start_collapsed` and `sidebar_collapsed_mode`, and no position setting at all (`sidebar_position`, `_placement`, `_side`, `_orientation`, `_location` are all unknown keys; `tab_bar_position` moves the tab row, a different thing). A horizontal strip is not on offer. tmux's pills share a row that was already being spent — the status bar is overhead you have already paid, so the marginal cost of another segment is zero. A column is a new bill.
- **The features that justify a sidebar are fleet features.** Priority-sorted agent panel, cross-workspace blocked detection, `herdr agent prompt --wait`. At one or two agents they show you what you already know, which is why herdr felt like it was charging rent for nothing. The honest test is 4–6 agents across 3+ workspaces — and that is the same experiment that decides `mu`-on-tmux versus the herdr agent CLI, since `mu` spawns tmux panes and `allow_nested = false`. Not run yet. Until it is, "unclear what it buys" is an accurate read rather than a premature one.
- **What the eval bought anyway.** Two things that outlive it. `tms` grew a backend seam and got its first coverage of the agent-glyph path — which immediately caught a real bug (row content depended on which multiplexer the process was launched from). And the sidebar objection is now a measurement instead of an intuition, which is what makes it re-testable.
- **The provenance objection, added as pillar #11.** The screen-real-estate complaint is the one that got noticed first, but it is the smaller one. herdr is agent-era infrastructure *for* agents: v0.x, one maintainer, AGPL, pre-1.0 protocol bumps that stop old clients attaching to a new server, and a release cadence fast enough that this eval spanned a version. That is the opposite end of the axis from tmux (17 years, many maintainers, distro-packaged, exhaustively tested) and from everything else this repo stands on. Pillar #11 now names it directly: prefer infra a human designed, owns, and tests. Note the asymmetry that makes this consistent rather than hypocritical — this repo hands agents plenty of *work* (see `mu`, the skills tree, most of the scripts in these packages), all of it reviewed, tested, and reverted in one command. The substrate under it is where the standard is different, because a bad line in a script is a bug and a bad line in the multiplexer is a rebuild. **Scope, honestly:** this is a judgement about maturity and accountability — age, maintainer count, test surface, protocol stability — not a forensic claim about how any particular line of herdr was written, which is not something to assert without evidence.

**Reconsider if:** a real fleet (4–6 agents, 3+ workspaces) makes the agent panel pay for itself, OR herdr gains a movable/horizontal panel, OR `mu` stops being the daily driver for orchestration. Any of those has to clear pillar #11 as well: a 1.0 with a real test suite and more than one maintainer is a different proposition from what was evaluated here. The package stays in the repo so re-testing is a config edit, not a rebuild.

**Superseded in scope 2026-08-28 — the multi-machine question, and `murmur`.** The entries above argue a single-machine trade: modal picker versus permanent sidebar, on one host. The question that actually matters turned out to be a different one — *every agent on every machine, in one view* — and nothing on offer answers it. Design lives in [`~/hacking/murmur`](https://github.com/martintrojer/murmur); this entry records why it is a separate tool and what leaves this repo when it ships.

- **Neither candidate solves it, and herdr structurally cannot soon.** Verified against installed herdr 0.8.2: `--remote` takes one target, and no `agent`/`pane`/`notification` subcommand has a `--host` flag. It is 1:1 by construction. The maintainer calls multi-client "top priority" ([discussion #515](https://github.com/herdrdev/herdr/discussions/515), 2026-07-13) but gated behind a server/client refactor that `AGENTS.md` still describes as in progress six weeks later. T3 Code has better remote *access* (bearer, relay, Tailscale, SSH) but its own `docs/internals/remote.md` lists "richer multi-environment UI" as unbuilt. Those are August observations, not current capability claims. By the October retrial, herdr supports remote machines but still cannot handle a restricted remote host's `MaxSessions 1` constraint. T3's native pi RPC provider and its retrial are recorded in the T3 cockpit verdict above.
- **Waiting for herdr would be a downgrade even if it landed.** Its scope is one client attaching to many *herdr* servers, so every machine must run herdr — including remote hosts where `mu` then could not run (`allow_nested = false`). And herdr infers state by matching terminal output. This repo already pushes authoritative state from inside pi. Adopting herdr means trading better data for worse.
- **Why a separate repo rather than more `tmux/` scripts.** `agent-attention` is 1511 lines of Python living in a config directory, fed by two other packages (`pi/`, `opencode/`), referenced from six docs, with no test file of its own. It is a tool wearing a config file's clothes. The forcing move is deployment: the moment a second machine must export state, an installable artifact is required, and dotfiles cannot be deployed to every remote host. Any design here produces a distributable tool; the only question is whether it admits it.
- **TypeScript, on install-story grounds.** pi is an npm package, so every node running agents already has Node — npm is not a new dependency on exactly the machines that matter, and `@martintrojer/mu` proves the shape. Python has no global install one would trust across a Mac, a Fedora box, and a remote host where system Python is least ours to touch. The "keep 1511 working lines" argument is weaker than it looks: those lines work because dotfiles symlink them, so a remote node means packaging from scratch either way.
- **What leaves and what stays.** Out: `agent-attention`, the agent half of `_tmux_common`, `scan_agent_states`, the fzf picker plumbing. In: the `prefix+a` bind, `@agent_glyphs` theming (still catppuccin via `docs/palette.toml` and `make theme`), and a thin `status-ai` consuming `murmur status --json`. The line is *tool owns behaviour, dotfiles own appearance and keys* — the same boundary `tms` drew for multiplexer backends.
- **One prerequisite is a dotfiles change on its own merits.** `ssh/.ssh/config` has no `ControlMaster` at all, so every `ssh dev` costs a yubikey touch. A control socket makes "adhoc ssh" and "open tunnel" the same code path, and lets a background collector ride an existing authenticated connection without ever prompting. herdr reached the same conclusion and ships its own per-attach control socket; stock OpenSSH config is enough here.
- **The pillar #11 read, applied to ourselves.** Rejecting herdr partly for being young single-maintainer infra and then writing a young single-maintainer tool needs an answer. It is the substrate/work asymmetry from the entry above: murmur is not the multiplexer. tmux still owns the panes, and murmur owning the answer to "what is every agent doing" is a script-tier bet — reviewable, testable, revertible in one command. If it dies, `prefix+a` gets worse; nothing stops working.

**Shipped 2026-08-29.** murmur is installed and owns agent state; `agent-attention` and its pi extension are deleted. Three deltas from the plan above worth recording, because each was only visible once the seam was real:

- **`status-ai` parses `murmur status`, not `--json`.** Both exist. The plain `<state>\t<count>` form is what a status renderer wants — no JSON parse on a path that runs every tmux tick — and validating a closed vocabulary out of two tab-separated fields is a smaller sink for the `#{E:...}` re-expansion hazard.
- **The `prefix + a` filter keys went away with the script.** `murmur pick` has no `ctrl-a/b/w/d/x` state filters; it takes `--all` for orchestrated agents and owns its own UI. Docs promising the old key map outlived the script that implemented it.
- **`@agent_state` has a second consumer that outlived the migration.** `tms` colours its session rows from it via `_tmux_common.scan_agent_states`, so the agent half of `_tmux_common` did *not* leave as planned — `AgentState`, `AgentStats`, `STATE_GLYPH` and `scan_agent_states` all stayed. "Out: the agent half of `_tmux_common`" was too strong.

**Reconsider if:** herdr ships multi-host in stable core *and* clears pillar #11 (1.0, real test suite, more than one maintainer) — that is a crisper trigger than the fleet experiment above, since it is a checkable event rather than an experiment yet to be run.

**Landed 2026-09-12 — the stack is tmux + murmur + mu + coop.** *(coop was renamed mule on 2026-09-27; this entry keeps the name it had.)* Several of the reconsider triggers above moved (herdr is Apache 2.0 now, multi-machine work advanced, mu can drive herdr). None of that changes the daily spine. This extension records why, and where workmux fits (it does not).

#### The jobs, one each

| Tool | Job |
| --- | --- |
| **tmux** | Pane substrate. Sessions, status bar, plugins, jump target for murmur. |
| **murmur** | Observe + jump across machines. Reported state, peer collect over ssh, `status` / `pick` / `dash`. |
| **mu** | Orchestrate. Task DAG, crew, worktrees for workers. Places work; does not own fleet attention. |
| **coop** | Long remotes under session-capped SSH. Own `ControlPath`, detached dispatch under a private tmux, so a build or test suite does not starve murmur's collect. |

murmur observes, mu orchestrates, coop owns long holds on capped hosts. No merge planned. Design detail lives in each tool's repo; this entry is the seam for this setup.

#### Why not herdr as the daily multiplexer (still)

herdr moved: license Apache 2.0, multi-machine closer to the dream, mu grew a herdr backend. The blocker that matters here did not move. *(Confirmed 2026-10-22: herdr supports remote machines now; the `MaxSessions 1` problem below remains.)*

- **`MaxSessions 1` on the work remote.** herdr multi-machine wants durable remote attachment. On a host that caps one session channel per connection, that attachment *is* the starve: collect and jump compete for the same slot, and ssh's failure mode reads like auth. That is the environment that forced [coop](https://github.com/martintrojer/coop) for mu — not a preference about sidebars.
- **Substrate cost is still total.** Switching the daily driver means losing `vim-tmux-navigator`, `tmux-fingers-rs`, the TPM surface, and seventeen years of muscle memory for a multiplexer that is still young on pillar #11. Steal ideas; keep tmux.
- **The package stays.** `herdr/` remains an eval config. Re-test is a command, not a rebuild. Daily home is tmux. *(Removed 2026-10-19: unused since the September eval; re-adding it is one package plus a mise line.)*

#### Why not workmux

[workmux](https://github.com/raine/workmux) (tracking clone under `~/hacking/workmux`) sells worktree windows + agent status + sidebar chrome on tmux.

- **Wrong unit of work.** workmux's spine is *you create a worktree window*. mu's spine is *task DAG → spawn worker → workspace*. This setup already has the second. Adopting the first means two owners of worktrees, or demoting mu. Neither is clean.
- **Status is not better *for this stack*.** Both murmur and workmux are mostly hook/push for pi, not herdr-style scrape. murmur already has in-process claim, activity, crash-via-pid, and multi-host collect. workmux's polish is single-machine tmux chrome bolted onto the worktree workflow — steal a layout idea if useful; do not adopt the product.
- **It does not touch `MaxSessions 1`.** Fleet attention across capped remotes is murmur + coop's problem. workmux does not help.

#### What murmur shipped after the migration

- **0.3.0 — `murmur dash`.** Live cards + pane glance over the same view as `status` and `pick`. Floored collect while open; paint from cache. Nerd Font + Catppuccin Mocha. Layout ideas borrowed from herdr/workmux; no worktree lifecycle, no task graph, no permanent sidebar.
- **`murmur pick` stayed jump-first.** Popup: enter jumps, typing narrows, `ctrl-a` / `--all` toggles crew. Richer browse lives in dash.
- **Peers, doctor, jump overrides, harness notify** — see murmur's `docs/setup.md` and [SSH.md](https://github.com/mu-crew/murmur/blob/main/SSH.md). The tmux wiring moved to mu-crew/dotfiles on 2026-09-27; see below.

#### What this means for reconsider triggers above

- "Fleet experiment vs herdr agent CLI" — mu-on-tmux is the daily path; coop is how long remotes coexist with murmur on capped hosts. herdr as multiplexer remains optional eval.
- "herdr multi-host in stable core" — necessary but not sufficient while `MaxSessions 1` and pillar #11 still apply.
- workmux is not on the reconsider list.

**Reconsider the stack if:** a capped remote stops being part of daily work *and* herdr clears pillar #11 *and* mu's herdr path is the better daily driver end-to-end — or if murmur dies and the replacement still answers multi-host attention without owning the panes.

**Extended 2026-09-27 — the tmux wiring moves upstream.** The stack now lives under the [mu-crew](https://github.com/mu-crew) org (coop is now mule), and the tmux side of it is shared config rather than this repo's alone.

- **Out:** `status-ai`, `status-ai-poller`, `_status_ai.py`, `_status_poller.py`, the `@agent_glyphs` / `@murmur_pane_glyph` chains, the focus hooks, the `a` / `G` / `u` binds, `tmux-mu-session`, `tms`, and the agent half of `_tmux_common` (`AgentState`, `STATE_GLYPH`, `AgentStats`, `scan_agent_states`).
- **In:** [mu-crew/dotfiles](https://github.com/mu-crew/dotfiles), cloned at a pinned ref like the zsh plugins and sourced from `.tmux.conf`; and [tmux-session-picker](https://github.com/martintrojer/tmux-session-picker) (`tsesh`, ex-`tms`) as a TPM plugin, config in the `tsesh/` package.
- **What made it cheap.** murmur now publishes `@murmur_session_state` and `@murmur_count_<state>`. The pill became pure tmux format (no process per redraw, which was the reason `status-ai-poller` existed) and tsesh reads one option instead of vendoring a window scanner. Both pieces lost their only coupling to this repo.
- **What stays here:** placement (status-right, window-status formats) and theme. `tmux-mu-crew-glyphs` overrides mu-crew's `@mu_crew_c_*` / `@mu_crew_g_*` from `docs/palette.toml` and `docs/glyphs.toml` after sourcing it, so the look is still generated here while the chains live upstream once. The line is now *tools own behaviour; mu-crew/dotfiles owns the shared wiring; this repo owns placement and theme*.
- **Moving forward together:** bump `MU_CREW_DOTFILES` in `_dotfiles_sync/pins.py` and `--apply tmux`; `prefix`+`U` for tsesh.
- **Supersedes** the 2026-08-01 rejection of extracting `tms`. Its objections were coupling to `_tmux_common` and to `render_theme.py`; the murmur options removed the first and the THEME-region override removed the second.

- **Status segments, 2026-09-28.** CPU, RAM and uptime moved from `#()` scripts (Python per redraw: measured 10 RAM and 20 label runs per 30 s) and the tmux-cpu plugin to mu-crew/dotfiles' poller: one long-lived loop writes numbers into options, and the segments are formats with warn/high levels. The window label became a pure format over murmur's `@murmur_pane_label`. `status-right` now runs no command on a redraw; a test enforces it. Rejected along the way: rewriting the scripts in sh (the macOS pressure scorer and the label's process-tree walk are not shell-shaped) and in Rust (saves only interpreter start, ~20 ms, and adds a build step; the 2026-08-01 "unified Rust CLI" reasoning still holds). The poller lives in mu-crew/dotfiles, not here, because every user of the stack wants these segments and its README already prescribed the pattern.

**Considered 2026-10-23 — tuios.** [tuios](https://github.com/Gaurav-Gosain/tuios) is a Go multiplexer and window manager with an agent layer bolted on: rail, Inbox, agent-to-agent mail, fleets, worktrees, multi-host federation, tmux and herdr shims, MCP, web. It is a kitchen sink. Version 0.10, about 600k lines, one main author, about 3.5k commits in 60 days: it fails pillar #11 harder than herdr did, and the substrate cost is the same. It also scrapes the screen when nothing reports, and its mail is the agent-to-agent chat mu-crew rejects, since models can read and write tmux panes and a broker only adds failure modes. What earns attention is ideas, not the product. Fan-out (one prompt, N agents, one worktree each) belongs in mu. Its federation is a daemon holding one long-lived ssh link per host, with tuios installed on every host. That is the opposite trade to mule, and on a `MaxSessions 1` host over a shared master it is the starve mule exists to remove. But it handles one case mule does not: after a laptop sleeps, a master still passes `-O check` while a new ssh over it hangs. That is a possible mule hang while it holds the ticket lock. It needs a repro. The full steal / evaluate / rejected list lives outside this repo, in `~/hacking/crew/IDEAS.md`. Nothing in the stack changes.

---

### Pane-controlled values never reach a tmux format shell line (accepted 2026-08-09)

tmux expands `#{...}` *into* the `#(...)` command line and hands the finished string to `sh -c`. Any pane-writable value interpolated there is therefore executable, and there is no argv boundary to protect — so quoting is not a fix. `#{q:}` is a half-fix at best: it escapes shell metacharacters but not the newline separator, and a payload was executed through it via a directory name containing a newline.

This was live: `#{pane_title}` was interpolated into the window-label command. Any program in any pane sets its title with a bare OSC 2 escape — no tmux access needed — and the payload ran on every status redraw. `#{window_name}` and `#{pane_current_path}` had the same shape.

**The rule:** a `#()` command line may only carry values this config generates — ids (`#{pane_id}`, `#{window_id}`), integers, flags. Anything a pane can write is fetched by the script itself, over a pipe, as data. `#{T:}`/`#{E:}` re-expansion of a script's *output* is safe by contrast: neither re-expands `#()`.

**Reconsider if:** never for the rule itself. Re-audit whenever a new `#()` call site is added — the audit that found this also found a second hole (`prefix+T` passing `#{pane_current_path}` to `run-shell`) that the original report had missed.

### mu-crew targets vtmux/Rex OSC 7501 + 7577; murmur 2.x is the vanilla-tmux out (accepted 2026-11-26)

`mu-crew` (murmur 3.0, mu, `mu-crew.conf`, tsesh) now targets the OSC 7501 (program status) and OSC 7577 (program resume) surface of vtmux (>= 3.8-rc3, with `vtmux-program-status on` and `vtmux-program-resume on`) and Rex, not the lowest common denominator of tmux 3.8. pi, Claude Code and Codex speak both natively; Cursor is bridged in ~100 lines. That deleted ~20,000 lines of harness hooks, inboxes, process-chain walking, pi extensions and `@murmur_*` option publishing, and made window/pane/session decorations instant with native focus clearing. Spec: `~/hacking/crew/docs/specs/2026-11-26-osc-7501-all-in.md`.

**Cost, stated plainly:** stock tmux 3.8 drops both sequences. There, `mu-crew.conf` glyphs are blank (only `crashed` on dead panes works), tsesh loses its state column and local agents in `PREFIX a`, murmur 3.0 sees no local panes, and mu's non-pi workers go `state: unknown` (pi workers still work via `ctl`). mule and muzzle are unaffected.

**Rejected:** a dual path (7501 plus legacy hooks/inbox on vanilla tmux). It saves almost no code and doubles the test matrix. Instead murmur keeps a `release/2.x` branch as the clean out for vanilla tmux users.

**Reconsider if:** tmux upstream adopts OSC 7501/7577, or vtmux stops being viable on a platform I use.

---

### Unified NixOS + nix-darwin flake under `nix/` (no Home Manager, accepted 2026-12-02)

Replaced Fedora Sway Atomic (`fedora/`), `mise/` (`mise-linux/`, `mise-macos/`), `homebrew/.Brewfile`, Flatpaks, `toolbox`, and `thunar/` with a single plain flake under `nix/` (`nixos-unstable` + `nix-darwin`, one shared `nix/flake.lock`, `nix.channel.enable = false`) covering `linuxpc` (NixOS) and `macmini` / `macbookair` (`nix-darwin`), with shared `nix/modules/cli.nix` and `nix/modules/fonts.nix`.

- **Why NixOS + nix-darwin instead of Fedora Atomic + mise + Brewfile:** one declarative system layer replaces four overlapping package mechanisms (rpm-ostree layered packages, Flatpaks, `mise` shims, and `Brewfile`), gives atomic rollback on Linux (`systemd-boot`, `configurationLimit = 10`, btrfs `@`/`@nix`/`@log`/`@home`), and keeps Linux and macOS on the exact same pinned CLI tool and Nerd Font versions (including `vtmux-as-tmux`, `debrief`, `mdroots`, `ramble`, all following the single root `nixpkgs`).
- **Why no Home Manager, `flake-parts`, `snowfall-lib`, or Impermanence:** `dotfiles-sync` already owns `$HOME` symlinks with live edits and zero rebuild latency. Adding Home Manager would duplicate `$HOME` management and slow down every dotfile edit; flake frameworks add abstraction over a 70-line `flake.nix`.
- **Why `npm/globals.txt` + `dotfiles-sync` instead of `buildNpmPackage`:** fast-moving global npm packages (`@mu-crew/*`, language servers, `chrome-devtools-mcp`) churn hashes weekly; keeping them in `npm/globals.txt` with `NPM_CONFIG_PREFIX="$HOME/.local"` lets `dotfiles-sync --check` verify them offline and `dotfiles-sync --apply` / `make npm-sync` install them identically across OSes.
- **Why Homebrew stays for macOS GUI casks only:** macOS GUI apps update cleanly as Homebrew casks managed declaratively by `nix-darwin`'s `homebrew.casks` (`modules/darwin/base.nix` + `personal.nix` + per-host extras, `cleanup = "none"`), with zero Homebrew formulae on Nix-managed Macs.
- **Zero-base migration:** dropped accumulated Fedora workarounds (RTL8761BU Bluetooth firmware override, custom zram sysctls, OpenRGB, USB wakeup udev rules, `steam-pause`, custom `steam-session`, `build-ghostty.py`, `SF Compact Text` in Waybar → `Inter`) — re-add only if a real symptom appears.
- **Flattened gaming layer:** moved `optirun`/`optiscaler-sync` to top-level `gaming/` (`--skip-gaming` opt-out scope) and Steam/gamescope/Proton-GE/gamemode to `nix/modules/linux/gaming.nix`.

**Reconsider if:** a host OS cannot run Nix, or `nixos-unstable` breakage on desktop/gaming packages becomes frequent enough to outweigh the single-flake simplicity.

---

### No `tuned` / PPD daemon on `linuxpc` (accepted 2026-12-10)

Considered adding `services.tuned = { enable = true; ppdSupport = true; };` to match Fedora's balanced default and expose the `power-profiles-daemon` D-Bus API. Skipped:

- **Kernel already runs balanced:** `linuxpc` (Ryzen 7 5700X3D desktop) runs `amd-pstate-epp` in `active` mode with `scaling_governor = powersave` and `energy_performance_preference = balance_performance` out of the box.
- **No laptop/ACPI hooks or PPD callers:** `/sys/firmware/acpi/platform_profile` is absent on this desktop board, there is no system battery, and nothing in Sway/Swayward/Waybar queries `powerprofilesctl` or the PPD D-Bus API.
- **Avoids overlap with GameMode:** `nix/modules/linux/gaming.nix` uses native `programs.gamemode` (`desiredgov = "performance"` on game start, restored on exit). Adding `tuned` would put a second daemon writing `cpufreq` state plus wall-power sysctl/audio power-saving tweaks for no gain.

**Reconsider if:** a NixOS laptop host is added (scope `services.tuned` to that host rather than shared `modules/linux/base.nix`), or a Waybar/Fuzzel profile switcher is added (in which case reconcile `programs.gamemode`'s `desiredgov` ownership).

---

*(Promote entries from `README.md § Zen Of This Setup` or `AGENTS.md` to here when they need longer-form than a pillar bullet.)*
