{
  inputs,
  lib,
  pkgs,
  pkgs-unstable,
  ...
}:

let
  cliPackages = import ../lib/cli-packages.nix {
    inherit inputs pkgs pkgs-unstable;
  };

  # Linux-only desktop CLI extras (omitted from headless bubba buildEnv;
  # bubba gets t3-cli directly in nix/flake.nix).
  linuxCliPackages = lib.optionals pkgs.stdenv.hostPlatform.isLinux (
    with pkgs;
    [
      bluetui
      imagemagick
      (import ../lib/t3-cli.nix { inherit inputs pkgs; })
    ]
  );

  # macOS-only CLI extras.
  darwinCliPackages = lib.optionals pkgs.stdenv.hostPlatform.isDarwin (
    with pkgs;
    [
      nh
    ]
  );
in
{
  environment.systemPackages = cliPackages ++ linuxCliPackages ++ darwinCliPackages;
  environment.pathsToLink = [ "/share/pi" ];
}
