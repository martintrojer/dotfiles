{ pkgs, ... }:

{
  imports = [
    ./hardware-configuration.nix
    ../../modules/base.nix
    ../../modules/cli.nix
    ../../modules/desktop.nix
    ../../modules/gaming.nix
  ];

  networking.hostName = "linuxpc";

  # TODO: confirm timezone before Phase 1 install.
  time.timeZone = "Europe/London";
  i18n.defaultLocale = "en_US.UTF-8";

  users.users.martintrojer = {
    isNormalUser = true;
    shell = pkgs.zsh;
    extraGroups = [
      "wheel"
      "networkmanager"
      "video"
      "audio"
      "gamemode"
    ];
  };

  # Set once at initial install; never bump on upgrades.
  system.stateVersion = "26.05";
}
