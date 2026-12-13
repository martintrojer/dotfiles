{
  inputs,
  pkgs,
  pkgs-unstable,
}:

let
  system = pkgs.stdenv.hostPlatform.system;

  crewPackages = map (input: input.packages.${system}.default) (
    with inputs;
    [
      mu3
      mule
      murmur
      museum
      muster
      muzzle
    ]
  );

  crewInit = pkgs.writeShellApplication {
    name = "crew-init";
    runtimeInputs =
      crewPackages
      ++ [
        pkgs-unstable.pi-coding-agent
        pkgs.coreutils
      ]
      ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [ pkgs.systemd ];
    text = ''
      failed=0
      step() { "$@" || { echo "crew-init: warning: $* failed ($?)" >&2; failed=1; }; }

      step murmur init
      step mu3 init
      step muzzle init
      [ -f "$HOME/.config/museum/config.toml" ] && step museum init --no-sync
      step mule init

      share=/run/current-system/sw/share/pi
      [ -d "$share" ] || share="$HOME/.nix-profile/share/pi"
      if [ -d "$share" ] && command -v pi >/dev/null; then
        for tool in mule muzzle museum; do
          [ -d "$share/$tool" ] && step pi install "$share/$tool"
        done
      fi

      exit "$failed"
    '';
  };
in
{
  packages = crewPackages ++ [ crewInit ];
  inherit crewInit;
}
