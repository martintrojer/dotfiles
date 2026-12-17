{
  inputs,
  lib,
  pkgs,
  ...
}:

let
  localPkgs = import ../../pkgs { inherit inputs pkgs; };
in
{
  environment.systemPackages = [ localPkgs.t3-cli ];

  # Allow the non-root t3code user service to manage `tailscale serve`.
  # Upstream only sets wantedBy = [ "tailscaled.service" ], which doesn't run on
  # switch when tailscaled itself didn't restart; adding multi-user.target runs it on switch.
  services.tailscale.extraSetFlags = [ "--operator=martintrojer" ];
  systemd.services.tailscaled-set.wantedBy = [ "multi-user.target" ];

  # Intentionally omits restartTriggers and sets restartIfChanged=false:
  # upgrading t3 must not interrupt live agent sessions. Restart manually
  # (`systemctl --user restart t3code.service`) or on reboot to pick up a new version.
  systemd.user.services.t3code = {
    description = "T3 Code server";
    wantedBy = [ "default.target" ];
    restartIfChanged = false;
    unitConfig.ConditionUser = "martintrojer";
    environment.PATH = lib.mkForce "%h/.local/bin:/run/wrappers/bin:/run/current-system/sw/bin";
    serviceConfig = {
      Type = "simple";
      WorkingDirectory = "%h";
      Environment = [ "T3CODE_HOME=%h/.t3" ];
      EnvironmentFile = "-%h/.t3/service.env";
      ExecStart = "/run/current-system/sw/bin/t3 serve --tailscale-serve";
      KillMode = "mixed";
      OOMPolicy = "continue";
      Restart = "always";
      RestartSec = "5s";
      CPUWeight = 1000;
      IOWeight = 1000;
      MemoryLow = "1536M";
      OOMScoreAdjust = 100;
    };
  };
}
