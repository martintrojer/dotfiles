{
  inputs,
  pkgs,
  pkgs-unstable,
  ...
}:

let
  crew = import ../../lib/crew.nix {
    inherit inputs pkgs pkgs-unstable;
  };
in
{
  # Re-run mu-crew tool inits and register Nix share/pi extensions whenever a
  # crew package, pi, or crew-init changes on `nixos-rebuild switch`.
  systemd.user.services.crew-init = {
    description = "Initialize mu-crew tools and register Pi extensions";
    wantedBy = [ "default.target" ];
    restartTriggers = [ crew.crewInit ];
    unitConfig.ConditionUser = "martintrojer";
    path = [ "/run/current-system/sw" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      ExecStart = "${crew.crewInit}/bin/crew-init";
    };
  };
}
