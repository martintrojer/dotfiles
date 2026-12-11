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
      mu
      mule
      mural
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
        pkgs.gnugrep
      ]
      ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [ pkgs.systemd ];
    # Upstream crew-init negates the command before capturing $?, so failures
    # always log exit 0. Preserve the real exit status.
    text = builtins.replaceStrings [ ''if ! "$@"; then'' ] [ ''if "$@"; then return 0; else'' ] (
      builtins.readFile "${inputs.mu-crew-dotfiles}/scripts/crew-init"
    );
  };
in
{
  packages = crewPackages ++ [ crewInit ];
  inherit crewInit;
}
