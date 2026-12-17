{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.t3Server;
  homeDir = "/Users/${cfg.user}";
  localPkgs = import ../../pkgs { inherit inputs pkgs; };
  t3Cli = localPkgs.t3-cli;
in
{
  options.t3Server = {
    enable = lib.mkEnableOption "T3 Code headless server launchd agent";

    user = lib.mkOption {
      type = lib.types.str;
      default = "martintrojer";
      description = "User whose home directory hosts ~/.t3 and ~/Library/Logs/t3code.*.log.";
    };
  };

  config = lib.mkIf cfg.enable {
    environment.systemPackages = [ t3Cli ];

    launchd.user.agents.t3code = {
      serviceConfig = {
        ProgramArguments = [
          "${t3Cli}/bin/t3"
          "serve"
          "--tailscale-serve"
        ];
        WorkingDirectory = homeDir;
        EnvironmentVariables = {
          T3CODE_HOME = "${homeDir}/.t3";
          PATH = "${homeDir}/.local/bin:/opt/homebrew/bin:/opt/homebrew/sbin:/run/current-system/sw/bin:/nix/var/nix/profiles/default/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin";
        };
        RunAtLoad = true;
        KeepAlive = true;
        ThrottleInterval = 5;
        ExitTimeOut = 90;
        ProcessType = "Interactive";
        StandardOutPath = "${homeDir}/Library/Logs/t3code.out.log";
        StandardErrorPath = "${homeDir}/Library/Logs/t3code.err.log";
      };
    };
  };
}
