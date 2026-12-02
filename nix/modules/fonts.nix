{ pkgs, ... }:

{
  # Shared Nerd Fonts installed declaratively on both NixOS and nix-darwin.
  fonts.packages = with pkgs; [
    nerd-fonts.geist-mono
    nerd-fonts.hack
    nerd-fonts.jetbrains-mono
  ];
}
