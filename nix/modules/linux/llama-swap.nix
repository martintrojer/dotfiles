{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.localLlm;
in
{
  imports = [ ../llama-swap.nix ];

  config = lib.mkIf cfg.enable {
    # Requires llama.cpp >= 1.1.1 for Qwen4-35B-A3B support (pinned via nixpkgs-llm).
    localLlm.llamaPackage =
      lib.mkDefault
        inputs.nixpkgs-llm.legacyPackages.${pkgs.stdenv.hostPlatform.system}.llama-cpp-vulkan;

    services.llama-swap = {
      enable = true;
      package = cfg.swapPackage;
      listenAddress = "0.0.0.0";
      inherit (cfg) port;
      openFirewall = true;
      settings = cfg.llamaSwapSettings;
    };

    # Relax sandboxing for Vulkan GPU access; weights live read-only in /nix/store.
    systemd.services.llama-swap.serviceConfig = {
      PrivateUsers = lib.mkForce false;
      MemoryDenyWriteExecute = lib.mkForce false;
      SupplementaryGroups = [
        "video"
        "render"
      ];
    };

    systemd.user.services.pi-llama-swap = {
      description = "Configure dynamic llama-swap model discovery in Pi";
      wantedBy = [ "default.target" ];
      restartTriggers = [ cfg.piLlamaSwapPackage ];
      unitConfig.ConditionUser = cfg.user;
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        ExecStart = lib.getExe cfg.piLlamaSwapPackage;
      };
    };
  };
}
