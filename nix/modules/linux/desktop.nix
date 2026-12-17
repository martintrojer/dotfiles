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
  localPkgs = import ../../pkgs { inherit inputs pkgs; };
  swaywardPkg = inputs.swayward.packages.${system}.default;
  swaywardlockPkg = inputs.swaywardlock.packages.${system}.default;
  swaywardgreetPkg = inputs.swaywardgreet.packages.${system}.default;
  sessionData = "${config.services.displayManager.sessionData.desktops}/share";
  greeterPath = lib.makeBinPath [
    swaywardgreetPkg
    swaywardPkg
    pkgs.util-linux
    pkgs.coreutils
  ];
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
  # Catppuccin Mocha 16-color Linux VT palette + HiDPI Terminus font for the virtual consoles.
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

  # Greeter: swaywardgreet inside a locked-down swayward session under greetd.
  # Config is mirrored into /var/cache/swaywardgreet/ by dotfiles-sync and
  # render_theme.py (same pattern as /var/cache/greeter-wallpaper/) so the
  # greeter shares shared-look.kdl with swaywardlock without reading $HOME.
  services.greetd = {
    enable = true;
    settings.default_session = {
      user = "greeter";
      command = lib.concatStringsSep " " [
        "${pkgs.coreutils}/bin/env"
        "PATH=${greeterPath}:/run/current-system/sw/bin"
        "XDG_DATA_DIRS=${sessionData}"
        "SWAYWARDGREET_CONFIG=/var/cache/swaywardgreet/swaywardgreet/config.kdl"
        "XCURSOR_THEME=Adwaita"
        "XCURSOR_SIZE=24"
        (lib.getExe swaywardPkg)
        "-c"
        "/etc/swaywardgreet/swayward.kdl"
      ];
    };
  };

  # Allow the greeter user to suspend, reboot, reboot to firmware, and power off.
  security.polkit.extraConfig = ''
    polkit.addRule(function(action, subject) {
      var ids = ["suspend", "reboot", "power-off", "set-reboot-to-firmware-setup"];
      if (subject.user == "greeter" && ids.some(function(i) {
        return action.id == "org.freedesktop.login1." + i; })) {
        return polkit.Result.YES;
      }
    });
  '';

  # Locked-down greeter compositor config.
  environment.etc."swaywardgreet/swayward.kdl".text = ''
    output "DP-1" {
        scale 1.5
    }

    input {
        keyboard {
            xkb {
            }
            numlock
        }
        disable-power-key-handling
    }

    hotkey-overlay {
        skip-at-startup
    }

    recent-windows {
        off
    }

    gestures {
        hot-corners {
            off
        }
    }

    binds {
        Ctrl+Alt+Space { switch-layout "next"; }
    }

    prefer-no-csd

    spawn-at-startup "${swaywardgreetPkg}/libexec/swaywardgreet-session"
  '';

  # Writable by martintrojer, readable by the greeter user (home is 0700).
  # - /var/cache/greeter-wallpaper: display render mirrored by `wallpaper`.
  # - /var/cache/swaywardgreet: shared-look.kdl + config.kdl mirrored by dotfiles-sync / render_theme.
  # - /var/lib/swaywardgreet: last-used user/session across reboots.
  systemd.tmpfiles.rules = [
    "d /var/cache/greeter-wallpaper 0750 martintrojer greeter -"
    "d /var/cache/swaywardgreet 0750 martintrojer greeter -"
    "d /var/cache/swaywardgreet/swayward 0750 martintrojer greeter -"
    "d /var/cache/swaywardgreet/swaywardgreet 0750 martintrojer greeter -"
    "d /var/lib/swaywardgreet 0700 greeter greeter -"
  ];

  # Both compositors + both lock screens from Day 1.
  programs.sway.enable = true;
  services.displayManager.sessionPackages = [ swaywardPkg ];

  security.pam.services.swaylock = { };
  security.pam.services.swaywardlock = { };

  # Secret Service backend for Electron safeStorage (e.g. T3 Code desktop paired
  # environments on Sway/Swayward), auto-unlocked at greetd login.
  services.gnome.gnome-keyring.enable = true;
  security.pam.services.greetd.enableGnomeKeyring = true;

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
    swaywardgreetPkg
    pkgs.adwaita-icon-theme
    swaylock
    swaybg
    mpvpaper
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
    localPkgs.t3code-desktop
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

    wallpaper-intro = {
      description = "Play Wallpaper Intro Video Once Per Session";
      partOf = [ "sway-session.target" ];
      after = [
        "sway-session.target"
        "swaybg.service"
      ];
      wantedBy = [ "sway-session.target" ];
      environment.PATH = userPath;
      serviceConfig = {
        Type = "oneshot";
        ExecStart = "%h/.local/bin/wallpaper intro play --session-once";
      };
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
