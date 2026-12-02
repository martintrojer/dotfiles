{ ... }:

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
      "caffeine"
      "ghostty"
      "google-chrome"
      "hammerspoon"
      "hyperkey"
    ];
  };

  # Ensure `darwin-rebuild` tracks nixpkgs revision cleanly.
  system.stateVersion = 6;
  nixpkgs.hostPlatform = "aarch64-darwin";
}
