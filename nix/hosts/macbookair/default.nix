{ ... }:

{
  imports = [ ../../modules/darwin/personal.nix ];

  networking.hostName = "macbookair";

  # Machine-specific Homebrew casks (merged with base.nix + personal.nix).
  homebrew.casks = [
    "obs"
    "zoom"
  ];
}
