{ pkgs, mode }:

let
  rexCheckBefore = bin: ''
    before_rex=""
    if [[ -x "${bin}" ]]; then
      before_rex="$("${bin}" version 2>/dev/null | head -n1 || true)"
    fi
  '';

  rexCheckAfter = bin: ''
    if [[ -x "${bin}" ]]; then
      after_rex="$("${bin}" version 2>/dev/null | head -n1 || true)"
      if [[ -n "$before_rex" && "$before_rex" != "$after_rex" ]]; then
        echo ""
        echo "note: rex upgraded ($before_rex -> $after_rex); restart when ready:"
        echo "  systemctl --user restart rex.service"
      fi
    fi
  '';

  t3CheckBefore = bin: ''
    before_t3=""
    if [[ -x "${bin}" ]]; then
      before_t3="$("${bin}" --version 2>/dev/null | head -n1 || true)"
    fi
  '';

  t3CheckAfter = bin: ''
    if [[ -x "${bin}" ]]; then
      after_t3="$("${bin}" --version 2>/dev/null | head -n1 || true)"
      if [[ -n "$before_t3" && "$before_t3" != "$after_t3" ]]; then
        echo ""
        echo "note: t3 upgraded ($before_t3 -> $after_t3); restart when ready:"
        echo "  systemctl --user restart t3code.service"
      fi
    fi
  '';

  # Build a scoped nix_config variable (never exported) so the GitHub token is
  # passed only to nh/nix, not to crew-init or pi-llama-swap. Combined with
  # NH_PRESERVE_ENV=0 on nh, the token stays in the unprivileged nix build env
  # and is never placed into `sudo env NIX_CONFIG=...` argv or sudo logs.
  ghNixInit = ''
    nix_config="''${NIX_CONFIG:-}"
    if [[ "$nix_config" != *"github.com="* ]]; then
      if tok="$(gh auth token --hostname github.com 2>/dev/null)" && [[ -n "$tok" ]]; then
        nl=$'\n'
        nix_config="''${nix_config:+''${nix_config}''${nl}}extra-access-tokens = github.com=$tok"
      else
        echo "nix-sync: warning: no github.com token from 'gh auth token'; continuing without extra-access-tokens" >&2
      fi
    fi
  '';

  detectDryRun = ''
    dry_run=0
    for arg in "$@"; do
      case "$arg" in
        -n|--dry|--dry-run) dry_run=1 ;;
      esac
    done
  '';

  variants = {
    nixos = {
      runtimeInputs = [
        pkgs.coreutils
        pkgs.gh
        pkgs.nh
        pkgs.systemd
      ];
      text = ''
        ${ghNixInit}
        ${detectDryRun}
        flake="''${NIX_FLAKE:-$HOME/dotfiles/nix}"
        ${rexCheckBefore "/run/current-system/sw/bin/rex"}
        ${t3CheckBefore "/run/current-system/sw/bin/t3"}

        echo "==> nh os switch $flake"
        switch_rc=0
        NH_PRESERVE_ENV=0 NIX_CONFIG="$nix_config" nh os switch "$flake" "$@" || switch_rc=$?

        if (( ! dry_run )); then
          for unit in crew-init.service pi-llama-swap.service; do
            if systemctl --user is-failed --quiet "$unit" 2>/dev/null; then
              echo ""
              echo "warning: $unit failed; inspect with:"
              echo "  journalctl --user -u $unit -n 20"
            fi
          done

          ${rexCheckAfter "/run/current-system/sw/bin/rex"}
          ${t3CheckAfter "/run/current-system/sw/bin/t3"}
        fi

        exit "$switch_rc"
      '';
    };

    darwin = {
      runtimeInputs = [
        pkgs.gh
        pkgs.nh
      ];
      text = ''
        ${ghNixInit}
        ${detectDryRun}
        flake="''${NIX_FLAKE:-$HOME/dotfiles/nix}"

        echo "==> nh darwin switch $flake"
        NH_PRESERVE_ENV=0 NIX_CONFIG="$nix_config" nh darwin switch "$flake" "$@"

        if (( ! dry_run )); then
          echo "==> crew-init"
          /run/current-system/sw/bin/crew-init
        fi
      '';
    };

    profile = {
      runtimeInputs = [
        pkgs.coreutils
        pkgs.gh
      ];
      text = ''
        ${ghNixInit}
        profile_dir="$HOME/.nix-profile"
        dry_run=0
        upgrade_args=()

        while (( $# > 0 )); do
          case "$1" in
            -n|--dry|--dry-run)
              dry_run=1
              upgrade_args+=(--dry-run)
              ;;
            --profile)
              if (( $# < 2 )); then
                echo "nix-sync: --profile requires a path argument" >&2
                exit 2
              fi
              profile_dir="$2"
              upgrade_args+=("$1" "$2")
              shift
              ;;
            --profile=*)
              profile_dir="''${1#--profile=}"
              upgrade_args+=("$1")
              ;;
            *)
              upgrade_args+=("$1")
              ;;
          esac
          shift
        done

        profile_bin="$profile_dir/bin"
        ${rexCheckBefore "$profile_bin/rex"}
        ${t3CheckBefore "$profile_bin/t3"}

        echo "==> nix profile upgrade --all"
        NIX_CONFIG="$nix_config" nix profile upgrade --all "''${upgrade_args[@]}"

        if (( ! dry_run )); then
          echo "==> crew-init"
          "$profile_bin/crew-init"

          echo "==> pi-llama-swap"
          "$profile_bin/pi-llama-swap"

          echo "==> t3-server-setup"
          "$profile_bin/t3-server-setup"

          ${rexCheckAfter "$profile_bin/rex"}
          ${t3CheckAfter "$profile_bin/t3"}
        fi
      '';
    };
  };

  variant =
    variants.${mode}
      or (throw "nix-sync: unsupported mode '${mode}' (expected nixos, darwin, or profile)");
in
pkgs.writeShellApplication {
  name = "nix-sync";
  inherit (variant) runtimeInputs text;
}
