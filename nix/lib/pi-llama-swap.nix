{
  # Shared remote endpoint for linuxpc's llama-swap server (default localLlm.port = 11435).
  # Strictly matches endpointSubmodule ({ provider, baseUrl, uiUrl, label }).
  linuxpcEndpoint = {
    provider = "llama-swap-linuxpc";
    baseUrl = "http://linuxpc:11435/v1";
    uiUrl = "http://linuxpc:11435/ui/";
    label = "linuxpc";
  };

  mkPiLlamaSwap =
    {
      pkgs,
      endpoints,
    }:

    let
      extension = pkgs.writeText "llama-swap.ts" ''
        const endpoints = ${builtins.toJSON endpoints};

        async function discover(endpoint, { signal } = {}) {
          const timeout = AbortSignal.timeout(2000);
          let response;
          try {
            response = await fetch(endpoint.baseUrl + "/models", {
              signal: signal ? AbortSignal.any([signal, timeout]) : timeout,
            });
          } catch {
            // Host offline, unreachable, or timed out — return empty silently.
            return [];
          }

          if (!response.ok) {
            return [];
          }

          let payload;
          try {
            payload = await response.json();
          } catch {
            return [];
          }

          const items = Array.isArray(payload?.data) ? payload.data : [];
          return items.flatMap(({ id, name, description, meta }) => {
            const model = meta?.llamaswap;
            if (
              !Number.isSafeInteger(model?.contextWindow) ||
              model.contextWindow <= 0 ||
              !Number.isSafeInteger(model?.maxTokens) ||
              model.maxTokens <= 0 ||
              typeof id !== "string" ||
              !id
            ) {
              return [];
            }

            const title = typeof name === "string" && name ? name : id;
            const headline =
              typeof description === "string" && description
                ? title + " — " + description
                : title;
            const displayName = [headline, endpoint.label, endpoint.uiUrl]
              .filter((part) => typeof part === "string" && part)
              .join(" · ");
            const supportsReasoningEffort = model.supportsReasoningEffort === true;
            const thinkingLevelMap =
              model.thinkingLevelMap &&
              typeof model.thinkingLevelMap === "object" &&
              !Array.isArray(model.thinkingLevelMap)
                ? model.thinkingLevelMap
                : undefined;

            return [
              {
                id,
                name: displayName,
                contextWindow: model.contextWindow,
                maxTokens: model.maxTokens,
                reasoning: model.reasoning === true,
                ...(thinkingLevelMap ? { thinkingLevelMap } : {}),
                input: Array.isArray(model.input) && model.input.includes("image")
                  ? ["text", "image"]
                  : ["text"],
                compat: {
                  supportsUsageInStreaming: true,
                  supportsReasoningEffort,
                  ...(supportsReasoningEffort ? { thinkingFormat: "openai" } : {}),
                },
                cost: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0 },
              },
            ];
          });
        }

        export default async function (pi) {
          // Pi resolves explicit CLI model selections before the first refresh.
          const discovered = await Promise.all(
            endpoints.map(async (endpoint) => [
              endpoint,
              await discover(endpoint).catch(() => []),
            ]),
          );

          for (const [endpoint, models] of discovered) {
            pi.registerProvider(endpoint.provider, {
              baseUrl: endpoint.baseUrl,
              apiKey: "llama-swap",
              api: "openai-completions",
              models,
              refreshModels: (opts) => discover(endpoint, opts),
            });
          }
        }
      '';

      configureScript = pkgs.writeShellApplication {
        name = "pi-llama-swap";
        runtimeInputs = [ pkgs.coreutils ];
        text = ''
          umask 077
          agent_dir="''${PI_CODING_AGENT_DIR:-$HOME/.pi/agent}"
          mkdir -p "$agent_dir/extensions"
          ln -sfnT ${extension} "$agent_dir/extensions/llama-swap.ts"
        '';
      };
    in
    {
      inherit extension configureScript;
    };
}
