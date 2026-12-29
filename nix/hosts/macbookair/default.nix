{ ... }:

{
  imports = [ ../../modules/darwin/personal.nix ];

  networking.hostName = "macbookair";

  # Machine-specific Homebrew casks (merged with base.nix + personal.nix).
  homebrew.casks = [
    "zoom"
  ];

  # Local offline/plane coding fallback for pi via llama-swap + llama-cpp Metal on :11435.
  # M1 8 GB unified memory (~4.8 GB Metal budget).
  localLlm = {
    enable = true;
    models = [
      {
        id = "qwen3.5-4b";
        label = "Qwen3.5-4B";
        description = "4B offline coding fallback, 2.9 GB UD-Q4_K_XL, 100% Metal, 32K ctx";
        aliases = [ "Qwen3.5-4B" ];
        hfRepo = "unsloth/Qwen3.5-4B-GGUF";
        hfRev = "e87f176479d0855a907a41277aca2f8ee7a09523";
        files = {
          "Qwen3.5-4B-UD-Q4_K_XL.gguf" = "b252c5610a42ca82d20fe2a12813e9d069eed89292907e26c783eeb0bc961bc7";
        };
        contextWindow = 32768;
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
