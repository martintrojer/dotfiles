# System Flake: NixOS and nix-darwin

This flake configures `linuxpc` on NixOS, `macmini` / `macbookair` on nix-darwin, and `bubba` as a standalone Nix profile (`packages.aarch64-linux.bubba`). The base follows matching stable branches; selected fast-moving tools in `modules/cli.nix` and Linux Ghostty use a separate `nixpkgs-unstable` input.

`dotfiles-sync`, not Home Manager, owns `$HOME` config symlinks. The [repo-root flake](../flake.nix) is separate: it provides the Nix dev shell for working on dotfiles, not a system configuration.

See the [setup guide](../docs/SETUP.md) for dotfile deployment and local checks.

## Layout

- `flake.nix` / `flake.lock` — system inputs and their pins, thin `mkNixos` / `mkDarwin` / `mkProfile` wiring for `linuxpc`, `macmini`, `macbookair`, and `bubba`
- `hosts/linuxpc/` — `default.nix` (hostname, user, locale/timezone, role module imports, `stateVersion`), `hardware-configuration.nix`, and `local-llm.nix`
- `hosts/macmini/`, `hosts/macbookair/` — per-Mac casks, services, and local LLM models
- `hosts/bubba/default.nix` — standalone Nix profile extras and remote `llama-swap` endpoint
- `manifests/` — normalized JSON release manifests (`rex.json`, `t3code.json`) refreshed by `nix/scripts/bump-manifest.py` so builds don't hash-check moving URLs
- `pkgs/` — custom derivations (`nix-sync`, `rex-server`, `root-drift`, `t3-cli`, `t3-server-setup`, `t3code-desktop`) and `default.nix` helper
- `lib/` — shared builders and package sets (`cli-packages.nix`, `crew.nix`, `pi-llama-swap.nix`)
- `modules/cli.nix`, `modules/fonts.nix`, `modules/llama-swap.nix` — cross-OS CLI baseline, fonts, and shared `localLlm` option schema
- `modules/linux/` — `base.nix`, `crew.nix`, `desktop.nix`, `gaming.nix`, `llama-swap.nix`, `rex-server.nix`, `t3-server.nix`
- `modules/darwin/` — `base.nix`, `personal.nix`, `llama-swap.nix`, `t3-server.nix`

## Common Commands

Run from the dotfiles repo root:

```bash
# Refresh vendored release manifests (rex, t3code) + update nix/flake.lock; review before switching.
make nix-bump-all
# Or bump individual vendored manifests / the system lockfile on their own:
make nix-bump-rex
make nix-bump-t3code
make nix-bump-flake
# Or update only the compositor input:
nix flake update swayward --flake ./nix

# Apply the pinned flake + post-switch hooks on ANY host (linuxpc, macmini, macbookair, bubba):
nix-sync

# Dry run on any host (skips post-switch hooks; translates --dry to --dry-run on bubba):
nix-sync --dry

# Underlying per-tier commands (what nix-sync runs; also use once to bootstrap nix-sync on existing hosts):
# - linuxpc:   nh os switch ~/dotfiles/nix  (+ systemd --user crew-init/pi-llama-swap + rex/t3 check)
# - macs:      nh darwin switch ~/dotfiles/nix + crew-init (+ postActivation pi-llama-swap)
# - bubba:     nix profile upgrade --all + crew-init + pi-llama-swap + t3-server-setup (+ rex/t3 check; replaces bubba-update)
```

`nix flake update` without `--flake ./nix` from the repo root updates the **developer shell** lockfile instead. Switching alone uses the existing system lockfile.

## Drift Audit (keeping `/` honest without Impermanence)

NixOS symlinks every managed `/etc` file through `/etc/static` → `/nix/store`,
and `/` lives on its own `@` btrfs subvolume (separate from `@home`, `@nix`,
`@log`).

On a fresh Btrfs NixOS install, take a read-only baseline once, while the
root is known clean. `linuxpc` already has one; don’t refresh it as part of an
update.

```bash
sudo btrfs subvolume snapshot -r / /.root-clean
```

After a rebuild (or anytime), run:

```bash
sudo root-drift
```

This is a dry-run comparison: it does not update either side. It skips other
filesystems, the snapshot itself, and temporary paths such as `/tmp`. It
ignores timestamp-only changes but still reports changes to contents, symlink
targets, and permissions. `*deleting` means a baseline path is now missing
from live `/`. Exit status is `0` for no differences, `1` for drift,
and `2` for an error. Expect legitimate changes in `/var/lib` and to NixOS
symlinks like `/etc/static`. Look for changes you didn’t intend, especially
under `/etc`, `/usr/local`, and `/opt`.
