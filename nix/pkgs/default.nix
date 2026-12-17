{ inputs, pkgs }:

{
  nixSync = mode: import ./nix-sync.nix { inherit pkgs mode; };
  rex-server = import ./rex-server.nix { inherit inputs pkgs; };
  root-drift = import ./root-drift.nix { inherit pkgs; };
  t3-cli = import ./t3-cli.nix { inherit inputs pkgs; };
  t3-server-setup = import ./t3-server-setup.nix { inherit pkgs; };
  t3code-desktop = import ./t3code-desktop.nix { inherit inputs pkgs; };
}
