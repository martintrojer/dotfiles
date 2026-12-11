{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.localLlm;
  homeDir = "/Users/${cfg.user}";
  settingsFormat = pkgs.formats.yaml { };
  rawConfigFile = settingsFormat.generate "llama-swap-config.yaml" cfg.llamaSwapSettings;
  configFile =
    pkgs.runCommandLocal "llama-swap-validated-config.yaml"
      {
        nativeBuildInputs = [ cfg.swapPackage ];
      }
      ''
        llama-swap -validate -config ${rawConfigFile}
        cp ${rawConfigFile} $out
      '';
in
{
  imports = [ ../llama-swap.nix ];

  config = lib.mkIf cfg.enable {
    # Requires llama.cpp >= 1.1.1 (pinned via nixpkgs-llm).
    localLlm.llamaPackage =
      lib.mkDefault
        inputs.nixpkgs-llm.legacyPackages.${pkgs.stdenv.hostPlatform.system}.llama-cpp;

    # Also discover linuxpc's RX 7800 XT models dynamically over LAN/Tailscale.
    localLlm.extraEndpoints = [
      {
        provider = "llama-swap-linuxpc";
        baseUrl = "http://linuxpc:${toString cfg.port}/v1";
        uiUrl = "http://linuxpc:${toString cfg.port}/ui/";
        label = "linuxpc";
      }
    ];

    # Idle llama-swap proxy uses negligible RAM and spawns llama-server strictly on demand;
    # per-model `ttl` (default 300s) hard-kills llama-server when idle to reclaim unified memory.
    launchd.user.agents.llama-swap = {
      serviceConfig = {
        ProgramArguments = [
          "${cfg.swapPackage}/bin/llama-swap"
          "-config"
          "${configFile}"
          "-listen"
          "127.0.0.1:${toString cfg.port}"
        ];
        RunAtLoad = true;
        KeepAlive = true;
        ProcessType = "Interactive";
        StandardOutPath = "${homeDir}/Library/Logs/llama-swap.out.log";
        StandardErrorPath = "${homeDir}/Library/Logs/llama-swap.err.log";
      };
    };

    system.activationScripts.postActivation.text = ''
      /usr/bin/sudo -u ${lib.escapeShellArg cfg.user} \
        env HOME=${lib.escapeShellArg homeDir} \
        ${lib.getExe cfg.piLlamaSwapPackage}
    '';
  };
}
