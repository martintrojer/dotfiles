{
  config,
  inputs,
  lib,
  pkgs,
  pkgs-unstable,
  ...
}:

let
  system = pkgs.stdenv.hostPlatform.system;
  swaywardPkg = inputs.swayward.packages.${system}.default;
  swaywardlockPkg = inputs.swaywardlock.packages.${system}.default;
  sessionsDir = "${config.services.displayManager.sessionData.desktops}/share/wayland-sessions";
  tuigreetConfig = pkgs.writeText "tuigreet.toml" ''
    [display]
    show_time = true
    time_format = "%a %d %b  %H:%M"

    [layout]
    width = 64
    container_padding = 1
    prompt_padding = 1

    [remember]
    username = true
    user_session = true

    [secret]
    mode = "characters"
    characters = "*"

    [background]
    kind = "matrix"
    fps = 8

    [background.matrix]
    head_color = "bright-white"
    bright_color = "bright-green"
    dim_color = "green"
    min_length = 6
    max_length = 18
    min_speed = 0.25
    max_speed = 0.85
    mutate_chance = 0.02

    [theme]
    container = "black"
    border = "magenta"
    title = "bright-magenta"
    greet = "cyan"
    text = "bright-white"
    time = "cyan"
    prompt = "blue"
    input = "bright-white"
    action = "cyan"
    button = "magenta"
  '';
  # NixOS systemd.user.services resets PATH to a minimal store-only path unless
  # overridden; scripts under sway/ and waybar/ need ~/.local/bin + system sw.
  userPath = lib.mkForce "%h/.local/bin:/run/wrappers/bin:/run/current-system/sw/bin";

  mkSwayService =
    {
      description,
      serviceConfig,
      withUserPath ? false,
    }:
    {
      inherit description;
      partOf = [ "sway-session.target" ];
      bindsTo = [ "sway-session.target" ];
      after = [ "sway-session.target" ];
      wantedBy = [ "sway-session.target" ];
      serviceConfig = {
        Type = "simple";
        Restart = "always";
        RestartSec = 1;
      }
      // serviceConfig;
    }
    // lib.optionalAttrs withUserPath {
      environment.PATH = userPath;
    };
in
{
  # Catppuccin Mocha 16-color Linux VT palette + HiDPI Terminus font for tuigreet.
  console = {
    earlySetup = true;
    font = "${pkgs.terminus_font}/share/consolefonts/ter-v32n.psf.gz";
    packages = [ pkgs.terminus_font ];
    colors = [
      "1e1e2e"
      "f38ba8"
      "2e6f40"
      "f9e2af"
      "89b4fa"
      "cba6f7"
      "94e2d5"
      "bac2de"
      "585b70"
      "f38ba8"
      "a6e3a1"
      "f9e2af"
      "89b4fa"
      "cba6f7"
      "94e2d5"
      "cdd6f4"
    ];
  };

  services.greetd = {
    enable = true;
    useTextGreeter = true;
    settings.default_session = {
      user = "greeter";
      command = "${pkgs.tuigreet}/bin/tuigreet --config ${tuigreetConfig} --sessions ${sessionsDir}";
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

  # Linux-only fonts (shared Nerd Fonts live in modules/fonts.nix).
  fonts.packages = with pkgs; [
    font-awesome
    inter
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
    libqalculate # Provides qalc for the Fuzzel calculator.
    xwayland-satellite
    libnotify

    # Terminal, browser & music (zero Flatpaks)
    pkgs-unstable.ghostty
    google-chrome
    cider-2
  ];

  # Session units wired into programs.sway's sway-session.target via wantedBy.
  # Portal backends are activated on demand by xdg-desktop-portal according to
  # XDG_CURRENT_DESKTOP, so don't force xdg-desktop-portal-wlr under swayward.
  systemd.user.services = {
    sway-mako = mkSwayService {
      description = "Mako Notification Daemon (Sway)";
      serviceConfig = {
        Type = "dbus";
        BusName = "org.freedesktop.Notifications";
        ExecStart = "${pkgs.mako}/bin/mako";
        ExecReload = "${pkgs.mako}/bin/makoctl reload";
      };
    };

    sway-waybar = mkSwayService {
      description = "Waybar Status Bar (Sway)";
      withUserPath = true;
      serviceConfig.ExecStart = "${pkgs.waybar}/bin/waybar --config %h/.config/waybar/config.jsonc --style %h/.config/waybar/style.css";
    };

    sway-kanshi = mkSwayService {
      description = "Kanshi Output Profile Daemon (Sway)";
      serviceConfig = {
        ExecStart = "${pkgs.kanshi}/bin/kanshi";
        ExecReload = "${pkgs.kanshi}/bin/kanshictl reload";
      };
    };

    swaybg = mkSwayService {
      description = "Swaybg Wallpaper Daemon (Sway)";
      withUserPath = true;
      serviceConfig.ExecStart = "%h/.config/sway/scripts/session-wallpaper";
    };

    swayidle = mkSwayService {
      description = "Swayidle Idle Manager (Sway)";
      withUserPath = true;
      serviceConfig.ExecStart = "%h/.config/sway/scripts/session-swayidle";
    };

    sway-cliphist-watcher-text = mkSwayService {
      description = "Cliphist text Clipboard Watcher (Sway)";
      serviceConfig.ExecStart = "${pkgs.wl-clipboard}/bin/wl-paste --type text --watch ${pkgs.cliphist}/bin/cliphist store";
    };

    sway-cliphist-watcher-image = mkSwayService {
      description = "Cliphist image Clipboard Watcher (Sway)";
      serviceConfig.ExecStart = "${pkgs.wl-clipboard}/bin/wl-paste --type image --watch ${pkgs.cliphist}/bin/cliphist store";
    };
  };
}
