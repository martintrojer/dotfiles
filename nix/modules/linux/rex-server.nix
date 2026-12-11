{
  inputs,
  lib,
  pkgs,
  ...
}:

let
  rexServer = import ../../lib/rex-server.nix { inherit inputs pkgs; };
in
{
  environment.systemPackages = [ rexServer ];

  systemd.user.sockets.rex = {
    description = "Rex Personal Server Socket";
    documentation = [ "https://superlogical.com" ];
    wantedBy = [ "sockets.target" ];
    socketConfig = {
      ListenStream = "%t/rex/server.sock";
      SocketMode = "0600";
      DirectoryMode = "0700";
      RemoveOnStop = true;
    };
  };

  # Intentionally omits restartTriggers and sets restartIfChanged=false:
  # upgrading rex must not drop live terminal sessions. Restart manually or
  # on reboot to pick up a new version (same idea as upstream HM X-SwitchMethod
  # = keep-old).
  systemd.user.services.rex = {
    description = "Rex Personal Server";
    documentation = [ "https://superlogical.com" ];
    # Socket activation alone only adds After=/TriggeredBy=. Without Requires,
    # a nixos-rebuild that restarts rex.socket leaves the old server running
    # (still holding login-server.sock) while a new ExecStart fails with
    # "server endpoint is already in use at login-server://…". Upstream's
    # NixOS module Requires= the socket for the same reason.
    requires = [ "rex.socket" ];
    after = [ "rex.socket" ];
    restartIfChanged = false;
    # systemd --user starts with a store-only PATH (coreutils/grep/…). Rex
    # login panes inherit that, and with __NIXOS_SET_ENVIRONMENT_DONE already
    # set, /etc/zshenv skips set-environment — so eza and systemPackages vanish
    # unless we put /run/current-system/sw/bin back here (same pattern as
    # desktop.nix userPath for sway services).
    environment.PATH = lib.mkForce "%h/.local/bin:/run/wrappers/bin:/run/current-system/sw/bin";
    serviceConfig = {
      Type = "notify";
      NotifyAccess = "main";
      Environment = [
        "GODEBUG="
        "REX_CGROUP_DELEGATED=1"
      ];
      # Personal rex always binds an extra login-server://%t/rex/login-server.sock.
      # systemd does not manage that path (only server.sock via rex.socket), so a
      # killed-or-orphaned server can leave it behind and the next start fails
      # at bind. Unlink before start / after stop; ignore if missing.
      ExecStartPre = "-${pkgs.coreutils}/bin/rm -f %t/rex/login-server.sock";
      ExecStart = "/run/current-system/sw/bin/rex server run --log-format text";
      ExecStopPost = "-${pkgs.coreutils}/bin/rm -f %t/rex/login-server.sock";
      Restart = "on-failure";
      RestartSec = "5s";
      KillMode = "mixed";
      OOMPolicy = "continue";
      OOMScoreAdjust = 0;
      Delegate = true;
      DelegateSubgroup = "server";
    };
  };
}
