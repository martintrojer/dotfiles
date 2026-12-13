{ pkgs, ... }:

{
  imports = [
    ./hardware-configuration.nix
  ];

  networking.hostName = "linuxpc";

  # Merged with hardware-configuration.nix's subvol=@* options.
  fileSystems."/".options = [
    "compress-force=zstd:1"
    "noatime"
  ];
  fileSystems."/nix".options = [
    "compress-force=zstd:1"
    "noatime"
  ];
  fileSystems."/var/log".options = [
    "compress-force=zstd:1"
    "noatime"
  ];
  fileSystems."/home".options = [
    "compress-force=zstd:1"
    "noatime"
  ];

  time.timeZone = "Europe/London";
  i18n.defaultLocale = "en_US.UTF-8";

  users.users.martintrojer = {
    isNormalUser = true;
    linger = true;
    shell = pkgs.zsh;
    extraGroups = [
      "wheel"
      "networkmanager"
      "video"
      "audio"
      "gamemode"
    ];
  };

  # Local coding/agent models served via llama-swap + llama-cpp-vulkan on :11435.
  # RX 7800 XT (16 GiB VRAM) + 32 GiB RAM:
  # - gpt-oss-20b: 21B MoE (~3.6B active, 12.1 GB native MXFP4); 100% VRAM at 128K ctx.
  # - qwen4: 35B MoE (~3.8B active) + 20.5B PLE lazy-mmapped from NVMe + vision mmproj.
  # - ornith-35b: 35B MoE (~3B active, 21.7 GB Q4_K_M, no PLE); 16 GiB VRAM + 32 GiB RAM.
  localLlm = {
    enable = true;
    models = [
      {
        id = "gpt-oss-20b";
        label = "gpt-oss-20b";
        description = "21B MoE (3.6B active), 12.1 GB MXFP4, 100% VRAM, 128K ctx";
        hfRepo = "ggml-org/gpt-oss-20b-GGUF";
        files = {
          "gpt-oss-20b-MXFP4.gguf" = "27cd6c432c7672cb812a92f611cf3ba7bbc35928262bb1e1253ff4ee6ae35901";
        };
        contextWindow = 131072;
        maxTokens = 16384;
        reasoning = true;
        supportsReasoningEffort = true;
        extraArgs = [
          "--n-gpu-layers"
          "999"
          "--temp"
          "1.0"
          "--top-p"
          "1.0"
        ];
      }
      {
        id = "qwen4-35b";
        label = "Qwen4-35B-A3B";
        description = "57B MoE+PLE+vision (3.8B active), 37.1 GB UD-Q4_K_XL, NVMe PLE + MTP";
        aliases = [
          "qwen4"
          "Qwen4-35B-A3B"
        ];
        hfRepo = "unsloth/Qwen4-35B-A3B-GGUF";
        files = {
          "UD-Q4_K_XL/Qwen4-35B-A3B-UD-Q4_K_XL-00001-of-00002.gguf" =
            "df7f699db92f4950ec820c89925eb40d912ea6a4c3f0388610b37ffe8a9421e6";
          "UD-Q4_K_XL/Qwen4-35B-A3B-UD-Q4_K_XL-00002-of-00002.gguf" =
            "419b93856e79a6f2338160d98d3b6b75042c57786af92c3010405b7b808dc4b4";
          "mmproj-F16.gguf" = "3805de49141d2695d7d399ec67766b9f9d9b5f7b00050c1f3e78b3793be77ac6";
        };
        modelFile = "UD-Q4_K_XL/Qwen4-35B-A3B-UD-Q4_K_XL-00001-of-00002.gguf";
        mmprojFile = "mmproj-F16.gguf";
        contextWindow = 131072;
        maxTokens = 32768;
        reasoning = true;
        input = [
          "text"
          "image"
        ];
        supportsReasoningEffort = true;
        # Qwen4's chat template only accepts low, high, xhigh (rejects medium).
        thinkingLevelMap = {
          minimal = null;
          low = "low";
          medium = null;
          high = "high";
          xhigh = "xhigh";
          max = null;
        };
        # --lazy-mode on handles per_layer_token_embd on CPU automatically;
        # setting -ot makes --fit on abort and spill VRAM into GTT.
        # --no-mmproj-offload keeps the 900 MiB vision projector out of VRAM.
        extraArgs = [
          "--load-mode"
          "mmap"
          "--lazy-mode"
          "on"
          "--no-mmproj-offload"
          "--fit"
          "on"
          "--spec-type"
          "draft-mtp"
          "--spec-draft-n-max"
          "3"
          "--temp"
          "1.0"
          "--top-p"
          "0.95"
          "--top-k"
          "20"
          "--min-p"
          "0.0"
        ];
      }
      {
        id = "ornith-35b";
        label = "Ornith-1.5-35B-A3B";
        description = "35B MoE agentic coder (3B active, no PLE), 21.7 GB Q4_K_M";
        aliases = [ "Ornith-1.5-35B-A3B" ];
        hfRepo = "ornith-ai/Ornith-1.5-35B-A3B-GGUF";
        files = {
          "Ornith-1.5-35B-Q4_K_M.gguf" = "42739874cc2ccfdb8523b23fbe52e29b2a7555c8176737ca9ca0b5d59859d41f";
        };
        contextWindow = 131072;
        maxTokens = 16384;
        reasoning = true;
        extraArgs = [
          "--load-mode"
          "none"
          "--fit"
          "on"
          "--temp"
          "0.6"
          "--top-p"
          "0.95"
        ];
      }
    ];
  };

  # Set once at initial install; never bump on upgrades.
  system.stateVersion = "26.05";
}
