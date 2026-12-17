{ pkgs, ... }:

{
  imports = [
    ./hardware-configuration.nix
    ./local-llm.nix
    ../../modules/linux/desktop.nix
    ../../modules/linux/gaming.nix
    ../../modules/linux/rex-server.nix
    ../../modules/linux/t3-server.nix
  ];

  networking.hostName = "linuxpc";

  # Merged with hardware-configuration.nix's subvol=@* options.
  fileSystems."/".options = [
    "compress-force=zstd:1"
    "noatime"
  ];
  fileSystems."/nix".options = [
    "compress-force=zstd:1"
    "noatime"
  ];
  fileSystems."/var/log".options = [
    "compress-force=zstd:1"
    "noatime"
  ];
  fileSystems."/home".options = [
    "compress-force=zstd:1"
    "noatime"
  ];

  time.timeZone = "Europe/London";
  i18n.defaultLocale = "en_US.UTF-8";

  users.users.martintrojer = {
    isNormalUser = true;
    linger = true;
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
