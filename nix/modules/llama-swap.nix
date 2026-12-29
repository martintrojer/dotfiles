{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.localLlm;
  localBaseUrl = "http://127.0.0.1:${toString cfg.port}/v1";
  localUiUrl = "http://127.0.0.1:${toString cfg.port}/ui/";

  modelSubmodule = lib.types.submodule (
    { config, ... }:
    {
      options = {
        id = lib.mkOption {
          type = lib.types.str;
          description = "Model ID exposed by llama-swap and discovered by pi-coding-agent.";
        };

        label = lib.mkOption {
          type = lib.types.str;
          default = config.id;
          description = "Short model name shown in llama-swap UI and pi's /model picker.";
        };

        description = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          description = "Concise model description (architecture, quant/size, hardware fit) shown in llama-swap UI and pi's /model picker.";
        };

        hfRepo = lib.mkOption {
          type = lib.types.str;
          description = "Hugging Face repository containing the GGUF file(s) (e.g. unsloth/Qwen4-35B-A3B-GGUF).";
        };

        hfRev = lib.mkOption {
          type = lib.types.str;
          default = "main";
          description = "Hugging Face commit SHA (or ref) in hfRepo; pin a commit SHA so re-uploads on main cannot break fresh fetches.";
        };

        files = lib.mkOption {
          type = lib.types.attrsOf lib.types.str;
          description = "Map of relative file paths within hfRepo to their SHA-256 hashes (all split shards + optional mmproj), fetched into the Nix store.";
        };

        modelFile = lib.mkOption {
          type = lib.types.str;
          default = builtins.head (builtins.attrNames config.files);
          description = "Primary GGUF path (relative to hfRepo) passed to llama-server --model.";
        };

        mmprojFile = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          description = "Optional multimodal projector GGUF path (relative to hfRepo) passed to llama-server --mmproj.";
        };

        draftFile = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          description = "Optional speculative-decoding drafter GGUF path (relative to hfRepo) passed to llama-server --spec-draft-model; pick the drafter kind with --spec-type in extraArgs.";
        };

        aliases = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ ];
          description = "Optional llama-swap aliases for this model.";
        };

        contextWindow = lib.mkOption {
          type = lib.types.int;
          default = 32768;
          description = "Context window configured on llama-server and advertised via llama-swap metadata.";
        };

        maxTokens = lib.mkOption {
          type = lib.types.int;
          default = 8192;
          description = "Max output tokens advertised via llama-swap metadata.";
        };

        reasoning = lib.mkOption {
          type = lib.types.bool;
          default = true;
          description = "Whether the model emits reasoning/thinking tokens.";
        };

        input = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ "text" ];
          description = "Input modalities advertised via llama-swap metadata (e.g. [ \"text\" ] or [ \"text\" \"image\" ]).";
        };

        supportsReasoningEffort = lib.mkOption {
          type = lib.types.bool;
          default = false;
          description = "Whether the model accepts OpenAI reasoning_effort levels.";
        };

        thinkingLevelMap = lib.mkOption {
          type = lib.types.nullOr (lib.types.attrsOf (lib.types.nullOr lib.types.str));
          default = null;
          description = "Optional Pi thinkingLevelMap advertised via llama-swap metadata (maps Pi thinking levels to provider reasoning_effort values, or null to disable unsupported levels).";
        };

        extraArgs = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ ];
          description = "Additional CLI flags passed to llama-server for this model.";
        };
      };
    }
  );

  endpointSubmodule = lib.types.submodule {
    options = {
      provider = lib.mkOption {
        type = lib.types.str;
        description = "Pi provider name registered for this llama-swap endpoint.";
      };

      baseUrl = lib.mkOption {
        type = lib.types.str;
        description = "OpenAI-compatible /v1 base URL for llama-swap.";
      };

      uiUrl = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = "Optional llama-swap web UI URL shown in Pi's model picker.";
      };

      label = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = "Optional short host label shown in Pi's model picker.";
      };
    };
  };

  llamaServerBin = lib.getExe' cfg.llamaPackage "llama-server";

  mkModelDir =
    model:
    pkgs.linkFarm "llama-model-${model.id}" (
      lib.mapAttrsToList (relPath: sha256: {
        name = relPath;
        path = pkgs.fetchurl {
          url = "https://huggingface.co/${model.hfRepo}/resolve/${model.hfRev}/${relPath}";
          inherit sha256;
        };
      }) model.files
    );

  mkModelCmd =
    model:
    let
      modelDir = mkModelDir model;
      modelPath = "${modelDir}/${model.modelFile}";
      mmprojArgs = lib.optionals (model.mmprojFile != null) [
        "--mmproj"
        "${modelDir}/${model.mmprojFile}"
      ];
      draftArgs = lib.optionals (model.draftFile != null) [
        "--spec-draft-model"
        "${modelDir}/${model.draftFile}"
      ];
      baseArgs = [
        llamaServerBin
        "--host"
        "127.0.0.1"
        "--port"
        "\${PORT}"
        "--flash-attn"
        "on"
        "--jinja"
        "--metrics"
        "--cache-type-k"
        "q8_0"
        "--cache-type-v"
        "q8_0"
        "--parallel"
        "1"
        "--ctx-size"
        (toString model.contextWindow)
        "--model"
        modelPath
      ]
      ++ mmprojArgs
      ++ draftArgs
      ++ model.extraArgs;
    in
    lib.concatStringsSep " " (map (a: if a == "\${PORT}" then a else lib.escapeShellArg a) baseArgs);

  llamaSwapSettings = {
    healthCheckTimeout = 300;
    logLevel = "info";
    logToStdout = "proxy";
    models = builtins.listToAttrs (
      map (model: {
        name = model.id;
        value = {
          name = model.label;
          cmd = mkModelCmd model;
          inherit (cfg) ttl;
          metadata = {
            inherit (model)
              contextWindow
              maxTokens
              reasoning
              input
              supportsReasoningEffort
              ;
          }
          // lib.optionalAttrs (model.thinkingLevelMap != null) {
            inherit (model) thinkingLevelMap;
          };
        }
        // lib.optionalAttrs (model.description != null) {
          inherit (model) description;
        }
        // lib.optionalAttrs (model.aliases != [ ]) {
          inherit (model) aliases;
        };
      }) cfg.models
    );
  };

  piLlamaSwap = (import ../lib/pi-llama-swap.nix).mkPiLlamaSwap {
    inherit pkgs;
    endpoints = [
      {
        provider = "llama-swap";
        baseUrl = localBaseUrl;
        uiUrl = localUiUrl;
        label = "local";
      }
    ]
    ++ cfg.extraEndpoints;
  };
in
{
  options.localLlm = {
    enable = lib.mkEnableOption "local llama-swap + llama.cpp server + Pi dynamic model discovery";

    user = lib.mkOption {
      type = lib.types.str;
      default = "martintrojer";
      description = "User whose ~/.pi/agent/extensions/llama-swap.ts is configured.";
    };

    port = lib.mkOption {
      type = lib.types.port;
      default = 11435;
      description = "Port that llama-swap listens on (API at /v1, web UI at /ui/).";
    };

    ttl = lib.mkOption {
      type = lib.types.int;
      default = 300;
      description = "Idle timeout in seconds before llama-swap terminates llama-server to reclaim VRAM/RAM.";
    };

    llamaPackage = lib.mkOption {
      type = lib.types.package;
      default = pkgs.llama-cpp;
      description = "llama.cpp package providing llama-server (overridden per platform).";
    };

    swapPackage = lib.mkOption {
      type = lib.types.package;
      default = pkgs.llama-swap;
      description = "llama-swap package (includes embedded /ui/ dashboard).";
    };

    models = lib.mkOption {
      type = lib.types.nonEmptyListOf modelSubmodule;
      description = "GGUF models declared for this host and tracked in the Nix store.";
    };

    extraEndpoints = lib.mkOption {
      type = lib.types.listOf endpointSubmodule;
      default = [ ];
      description = "Additional remote llama-swap endpoints discovered dynamically by Pi.";
    };

    # Internal shared values consumed by modules/{linux,darwin}/llama-swap.nix.
    llamaSwapSettings = lib.mkOption {
      type = lib.types.attrs;
      internal = true;
      readOnly = true;
      default = llamaSwapSettings;
    };

    piLlamaSwapPackage = lib.mkOption {
      type = lib.types.package;
      internal = true;
      readOnly = true;
      default = piLlamaSwap.configureScript;
    };
  };

  config = lib.mkIf cfg.enable {
    environment.systemPackages = [
      cfg.llamaPackage
      cfg.swapPackage
      piLlamaSwap.configureScript
    ];
  };
}
