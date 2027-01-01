{ pkgs, ... }:

{
  # Bootloader & kernel
  boot.loader.systemd-boot = {
    enable = true;
    configurationLimit = 10;
  };
  boot.loader.efi.canTouchEfiVariables = true;
  boot.kernelPackages = pkgs.linuxPackages_latest;

  # Hardware & firmware
  hardware.cpu.amd.updateMicrocode = true;
  hardware.bluetooth.enable = true;
  services.fwupd.enable = true;

  # Storage hygiene (btrfs + SSD; /tmp stays disk-backed for large Nix builds and clears on boot)
  boot.tmp.cleanOnBoot = true;
  services.btrfs.autoScrub = {
    enable = true;
    interval = "monthly";
  };
  services.fstrim.enable = true;
  zramSwap.enable = true;
  environment.systemPackages = [
    (import ../../pkgs/nix-sync.nix {
      inherit pkgs;
      mode = "nixos";
    })
    (import ../../pkgs/root-drift.nix { inherit pkgs; })
  ];

  # Skip package /share/doc and `doc` outputs (keeps man/info pages; avoids
  # pulling in separate doc derivations like broken python3.14-doc builds).
  documentation.doc.enable = false;

  # Flakes, store optimisation & GC
  nix.channel.enable = false;
  nix.settings.experimental-features = [
    "nix-command"
    "flakes"
  ];
  nix.optimise.automatic = true;
  nixpkgs.config.allowUnfree = true;

  programs.nh = {
    enable = true;
    clean = {
      enable = true;
      dates = "weekly";
      extraArgs = "--keep-since 14d --keep 5";
    };
  };

  # Shell, per-repo dev shells & daemonless rootless containers (for ephemeral
  # `podman run --rm` distro package builds/tests, or repo-scoped distrobox).
  programs.zsh.enable = true;
  programs.direnv = {
    enable = true;
    nix-direnv.enable = true;
  };
  virtualisation.podman.enable = true;

  # Minimal dynamic loader shim for @mu-crew native npm addons
  # (better-sqlite3), ad-hoc uvx/npx tools, and tmux-fingers-rs.
  programs.nix-ld = {
    enable = true;
    libraries = with pkgs; [
      stdenv.cc.cc.lib
      zlib
      openssl
      libffi
      sqlite
    ];
  };

  # Ensure ~/.local/bin and NixOS system binaries are on PATH for systemd --user
  # services (waybar scripts, swaybg, swayidle, museum) and graphical sessions.
  # environment.localBinInPath only affects login shells, and systemd --user
  # starts with only the bare /usr/bin PATH before environment.d is applied.
  environment.sessionVariables = {
    NIXOS_OZONE_WL = "1";
    PATH = [ "$HOME/.local/bin" ];
  };
  environment.etc."environment.d/10-local-bin.conf".text = ''
    PATH=$HOME/.local/bin:/run/wrappers/bin:/run/current-system/sw/bin:$PATH
  '';

  # Networking & remote access
  networking.networkmanager.enable = true;
  networking.firewall.enable = true;

  services.resolved = {
    enable = true;
    settings.Resolve.ResolveUnicastSingleLabel = "yes";
  };

  services.openssh = {
    enable = true;
    settings = {
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
      PermitRootLogin = "no";
    };
  };

  services.tailscale.enable = true;

  # Power button suspends on short press, powers off on long press.
  services.logind.settings.Login = {
    HandlePowerKey = "suspend";
    HandlePowerKeyLongPress = "poweroff";
  };
}
