{ pkgs, ... }:

{
  nixpkgs.config.allowUnfree = true;

  # If using Determinate Nix on a host, override `nix.enable = false;` in that
  # host's default.nix so Determinate manages /etc/nix/nix.conf.
  nix = {
    settings = {
      experimental-features = [
        "nix-command"
        "flakes"
      ];
    };
    optimise.automatic = true;
    gc = {
      automatic = true;
      options = "--delete-older-than 14d";
    };
  };

  programs.zsh.enable = true;
  programs.direnv = {
    enable = true;
    nix-direnv.enable = true;
  };

  environment.systemPackages = [
    (import ../../pkgs/nix-sync.nix {
      inherit pkgs;
      mode = "darwin";
    })
  ];

  # Declarative Homebrew casks: common baseline shared across all Macs.
  # Per-machine extras live in `hosts/<host>/default.nix` and merge here.
  homebrew = {
    enable = true;
    onActivation = {
      autoUpdate = false;
      upgrade = false;
      # Never auto-uninstall unmanaged/MDM casks; tighten per-host if desired.
      cleanup = "none";
    };
    casks = [
      "ghostty"
      "hammerspoon"
      "hyperkey"
    ];
  };

  # Keep the original state compatibility level across nix-darwin upgrades.
  system.stateVersion = 6;
  nixpkgs.hostPlatform = "aarch64-darwin";
}
