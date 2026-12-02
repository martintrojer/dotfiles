{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:

let
  system = pkgs.stdenv.hostPlatform.system;
  swaywardPkg = inputs.swayward.packages.${system}.default;
  swaywardlockPkg = inputs.swaywardlock.packages.${system}.default;
  sessionsDir = "${config.services.displayManager.sessionData.desktops}/share/wayland-sessions";
  # NixOS systemd.user.services resets PATH to a minimal store-only path unless
  # overridden; scripts under sway/ and waybar/ need ~/.local/bin + system sw.
  userPath = lib.mkForce "%h/.local/bin:/run/wrappers/bin:/run/current-system/sw/bin";
in
{
  # Greeter: minimal tuigreet for Day 1 (Catppuccin colors + matrix backdrop
  # polish deferred to Phase 3).
  services.greetd = {
    enable = true;
    useTextGreeter = true;
    settings.default_session = {
      user = "greeter";
      command = "${pkgs.tuigreet}/bin/tuigreet --time --remember --remember-session --asterisks --sessions ${sessionsDir}";
    };
  };

  # Both compositors + both lock screens from Day 1.
  programs.sway.enable = true;
  services.displayManager.sessionPackages = [ swaywardPkg ];

  security.pam.services.swaylock = { };
  security.pam.services.swaywardlock = { };

  # Audio & desktop portals
  security.rtkit.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    pulse.enable = true;
  };

  xdg.portal = {
    enable = true;
    wlr.enable = true;
    extraPortals = with pkgs; [
      xdg-desktop-portal-gtk
      xdg-desktop-portal-gnome
    ];
  };

  fonts.packages = with pkgs; [
    font-awesome
    inter
    nerd-fonts.geist-mono
    nerd-fonts.hack
    nerd-fonts.jetbrains-mono
    noto-fonts-color-emoji
  ];

  environment.systemPackages = with pkgs; [
    # Compositor / session stack
    swaywardPkg
    swaywardlockPkg
    swaylock
    swaybg
    swayidle
    kanshi
    waybar
    fuzzel
    mako
    wl-clipboard
    cliphist
    grim
    slurp
    wtype
    brightnessctl
    playerctl
    jq
    wiremix
    qalculate-gtk
    xwayland-satellite
    libnotify
    cava

    # Terminal, browser & music (zero Flatpaks)
    ghostty
    google-chrome
    cider-2
  ];

  # Extend programs.sway's built-in sway-session.target with our session units
  # (replaces fedora/systemd/ and eliminates hardcoded /usr/bin/* paths and
  # vendor unit masks). Portal backends are activated on demand by
  # xdg-desktop-portal according to XDG_CURRENT_DESKTOP, so don't force
  # xdg-desktop-portal-wlr under swayward.
  systemd.user.targets.sway-session.wants = [
    "sway-cliphist-watcher-image.service"
    "sway-cliphist-watcher-text.service"
    "sway-kanshi.service"
    "sway-mako.service"
    "swaybg.service"
    "swayidle.service"
    "sway-waybar.service"
  ];

  systemd.user.services = {
    sway-mako = {
      description = "Mako Notification Daemon (Sway)";
      partOf = [ "sway-session.target" ];
      bindsTo = [ "sway-session.target" ];
      after = [ "sway-session.target" ];
      wantedBy = [ "sway-session.target" ];
      serviceConfig = {
        Type = "dbus";
        BusName = "org.freedesktop.Notifications";
        ExecStart = "${pkgs.mako}/bin/mako";
        ExecReload = "${pkgs.mako}/bin/makoctl reload";
        Restart = "always";
        RestartSec = 1;
      };
    };

    sway-waybar = {
      description = "Waybar Status Bar (Sway)";
      partOf = [ "sway-session.target" ];
      bindsTo = [ "sway-session.target" ];
      after = [ "sway-session.target" ];
      wantedBy = [ "sway-session.target" ];
      environment.PATH = userPath;
      serviceConfig = {
        Type = "simple";
        ExecStart = "${pkgs.waybar}/bin/waybar --config %h/.config/waybar/config.jsonc --style %h/.config/waybar/style.css";
        Restart = "always";
        RestartSec = 1;
      };
    };

    sway-kanshi = {
      description = "Kanshi Output Profile Daemon (Sway)";
      partOf = [ "sway-session.target" ];
      bindsTo = [ "sway-session.target" ];
      after = [ "sway-session.target" ];
      wantedBy = [ "sway-session.target" ];
      serviceConfig = {
        Type = "simple";
        ExecStart = "${pkgs.kanshi}/bin/kanshi";
        ExecReload = "${pkgs.kanshi}/bin/kanshictl reload";
        Restart = "always";
        RestartSec = 1;
      };
    };

    swaybg = {
      description = "Swaybg Wallpaper Daemon (Sway)";
      partOf = [ "sway-session.target" ];
      bindsTo = [ "sway-session.target" ];
      after = [ "sway-session.target" ];
      wantedBy = [ "sway-session.target" ];
      environment.PATH = userPath;
      serviceConfig = {
        Type = "simple";
        ExecStart = "%h/.config/sway/scripts/session-wallpaper";
        Restart = "always";
        RestartSec = 1;
      };
    };

    swayidle = {
      description = "Swayidle Idle Manager (Sway)";
      partOf = [ "sway-session.target" ];
      bindsTo = [ "sway-session.target" ];
      after = [ "sway-session.target" ];
      wantedBy = [ "sway-session.target" ];
      environment.PATH = userPath;
      serviceConfig = {
        Type = "simple";
        ExecStart = "%h/.config/sway/scripts/session-swayidle";
        Restart = "always";
        RestartSec = 1;
      };
    };

    sway-cliphist-watcher-text = {
      description = "Cliphist text Clipboard Watcher (Sway)";
      partOf = [ "sway-session.target" ];
      bindsTo = [ "sway-session.target" ];
      after = [ "sway-session.target" ];
      wantedBy = [ "sway-session.target" ];
      serviceConfig = {
        Type = "simple";
        ExecStart = "${pkgs.wl-clipboard}/bin/wl-paste --type text --watch ${pkgs.cliphist}/bin/cliphist store";
        Restart = "always";
        RestartSec = 1;
      };
    };

    sway-cliphist-watcher-image = {
      description = "Cliphist image Clipboard Watcher (Sway)";
      partOf = [ "sway-session.target" ];
      bindsTo = [ "sway-session.target" ];
      after = [ "sway-session.target" ];
      wantedBy = [ "sway-session.target" ];
      serviceConfig = {
        Type = "simple";
        ExecStart = "${pkgs.wl-clipboard}/bin/wl-paste --type image --watch ${pkgs.cliphist}/bin/cliphist store";
        Restart = "always";
        RestartSec = 1;
      };
    };
  };
}
