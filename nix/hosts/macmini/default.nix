{ pkgs, ... }:

{
  imports = [ ../../modules/darwin/personal.nix ];

  networking.hostName = "macmini";

  t3Server.enable = true;

  # Grok Bot weekday blogwatcher cron.
  environment.systemPackages = [
    (pkgs.callPackage ./blogwatcher.nix { })
  ];

  # Machine-specific Homebrew casks (merged with base.nix + personal.nix).
  homebrew.casks = [
    "8bitdo-ultimate-software-v2"
    "grok-bot"
    "handbrake-app"
    "musescore"
    "qobuz"
    "raspberry-pi-imager"
    "steam"
    "vlc"
  ];

  # Local coding/agent fallback for pi via llama-swap + llama-cpp Metal on :11435.
  # M4 16 GB unified memory (~11.5 GB Metal budget).
  localLlm = {
    enable = true;
    models = [
      {
        id = "ornith-9b";
        label = "Ornith-1.5-9B";
        description = "9B agentic coder, 7.6 GB Q6_K, 100% Metal, 64K ctx";
        aliases = [ "Ornith-1.5-9B" ];
        hfRepo = "ornith-ai/Ornith-1.5-9B-GGUF";
        files = {
          "Ornith-1.5-9B-Q6_K.gguf" = "b6f76e74f86245b3caee014b797c10dca931c4dfdaabfb134eab655f81e4154a";
        };
        contextWindow = 65536;
        maxTokens = 8192;
        reasoning = true;
        extraArgs = [
          "--n-gpu-layers"
          "999"
          "--temp"
          "0.6"
          "--top-p"
          "0.95"
        ];
      }
    ];
  };
}
