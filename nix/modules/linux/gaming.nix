{ pkgs, ... }:

let
  # Shim for Steam's `-steamos3` "Switch to Desktop" power-menu button.
  # Steam blocks until this returns, so detach teardown and exit 0 immediately
  # so gamescope exits cleanly back to tuigreet.
  steamosSessionSelect = pkgs.writeShellApplication {
    name = "steamos-session-select";
    runtimeInputs = with pkgs; [
      bash
      coreutils
      procps
      util-linux
    ];
    text = ''
      setsid --fork bash -c '
        steam -shutdown >/dev/null 2>&1 || true
        for _ in {1..10}; do
          pgrep -x steam >/dev/null 2>&1 || break
          sleep 1
        done
        if pgrep -x steam >/dev/null 2>&1; then
          pkill -f "gamescope .*-- .*steam " >/dev/null 2>&1 || true
        fi
      ' >/dev/null 2>&1 </dev/null
    '';
  };
in
{
  # AMD 64-bit + 32-bit Mesa & VAAPI (H264/HEVC/AV1) out of the box.
  hardware.graphics = {
    enable = true;
    enable32Bit = true;
  };

  programs.steam = {
    enable = true;
    remotePlay.openFirewall = true;
    extraCompatPackages = with pkgs; [
      proton-ge-bin
    ];
    gamescopeSession = {
      enable = true;
      args = [
        "--backend"
        "drm"
        "-W"
        "3840"
        "-H"
        "2160"
        "-r"
        "60"
        "-f"
        "--mangoapp"
        "--hdr-enabled"
      ];
      env = {
        DXVK_HDR = "1";
        ENABLE_GAMESCOPE_WSI = "1";
      };
      steamArgs = [
        "-steamos3"
        "-gamepadui"
        "-pipewire-dmabuf"
      ];
    };
  };

  programs.gamescope = {
    enable = true;
    capSysNice = true;
    # The default nixpkgs gamescope build omits the Vulkan WSI layer.
    # The Steam session exports ENABLE_GAMESCOPE_WSI=1; this layer is what
    # gives HDR clients the HDR swapchain on that output.
    enableWsi = true;
  };

  # Native GameMode (no tuned daemon; AMD amd_pstate is balanced when idle).
  programs.gamemode = {
    enable = true;
    settings = {
      general = {
        renice = 10;
        ioprio = 0;
        desiredgov = "performance";
        inhibit_screensaver = 1;
        disable_splitlock = 1;
      };
      custom = {
        start = "${pkgs.libnotify}/bin/notify-send -a GameMode 'GameMode started'";
        end = "${pkgs.libnotify}/bin/notify-send -a GameMode 'GameMode ended'";
      };
    };
  };

  environment.systemPackages = with pkgs; [
    mangohud
    p7zip # Provides `7z` for optiscaler-sync
    steamosSessionSelect
  ];
}
