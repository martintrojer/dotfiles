{
  description = "Declarative NixOS + nix-darwin configurations (linuxpc, macmini, macbookair)";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixos-unstable";
    # Temporary pin for llama-cpp / llama-cpp-vulkan 1.1.1 (Qwen4-35B-A3B support);
    # drop once nixos-26.11 or nixos-unstable carries >= 1.1.1.
    nixpkgs-llm.url = "github:NixOS/nixpkgs/fcc9b69fa9f9cbe61b74e8ae67d93268b1b74efe";

    nix-darwin = {
      url = "github:nix-darwin/nix-darwin/nix-darwin-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Compositors / lockscreen (follow host nixpkgs so glibc/Mesa match /run/opengl-driver)
    swayward = {
      url = "github:swayward-wm/swayward";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    swaywardlock = {
      url = "github:swayward-wm/swaywardlock";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    swaywardgreet = {
      url = "github:swayward-wm/swaywardgreet";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Personal CLI flakes (cross-platform: x86_64-linux + aarch64-linux + aarch64-darwin)
    vtmux = {
      url = "github:martintrojer/vtmux";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    debrief = {
      url = "github:martintrojer/debrief";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    mdroots = {
      url = "github:martintrojer/mdroots";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    ramble = {
      url = "github:martintrojer/ramble";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # mu-crew CLI flakes (cross-platform: x86_64-linux + aarch64-linux + aarch64-darwin)
    mu = {
      url = "github:mu-crew/mu";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    mule = {
      url = "github:mu-crew/mule";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    mural = {
      url = "github:mu-crew/mural";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    murmur = {
      url = "github:mu-crew/murmur";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    museum = {
      url = "github:mu-crew/museum";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    muster = {
      url = "github:mu-crew/muster";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    muzzle = {
      url = "github:mu-crew/muzzle";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    mu-crew-dotfiles = {
      url = "github:mu-crew/dotfiles";
      flake = false;
    };

    # Upstream Rex stable release manifest (version + downloadUrl + sha256).
    # `nh os switch -u` / `nix flake update` bumps rex-server automatically.
    rex-release = {
      url = "file+https://blob.superlogical.com/api/releases/rex/stable";
      flake = false;
    };

    # Upstream T3 Code release manifests (version + hashes).
    # `nh os switch -u` / `nix flake update --flake ./nix` bumps both automatically.
    t3code-sums = {
      url = "file+https://github.com/martintrojer/t3code/releases/latest/download/SHA256SUMS";
      flake = false;
    };
    t3code-release-linux = {
      url = "file+https://github.com/martintrojer/t3code/releases/latest/download/latest-linux.yml";
      flake = false;
    };
  };

  outputs =
    {
      nixpkgs,
      nixpkgs-unstable,
      nix-darwin,
      ...
    }@inputs:
    let
      mkUnstable =
        system:
        import nixpkgs-unstable {
          inherit system;
          config.allowUnfree = true;
        };

      mkDarwin =
        host:
        nix-darwin.lib.darwinSystem {
          system = "aarch64-darwin";
          specialArgs = {
            inherit inputs;
            pkgs-unstable = mkUnstable "aarch64-darwin";
          };
          modules = [
            ./modules/cli.nix
            ./modules/fonts.nix
            ./modules/darwin/base.nix
            ./modules/darwin/llama-swap.nix
            ./hosts/${host}
          ];
        };

      mkCli =
        {
          name,
          system,
          extraPackages ? (_pkgs: [ ]),
        }:
        let
          pkgs = import nixpkgs {
            inherit system;
            config.allowUnfree = true;
          };
          pkgs-unstable = mkUnstable system;
        in
        pkgs.buildEnv {
          name = "${name}-cli";
          paths =
            import ./lib/cli-packages.nix {
              inherit inputs pkgs pkgs-unstable;
            }
            ++ extraPackages pkgs;
          pathsToLink = [
            "/bin"
            "/share"
            "/lib"
          ];
          ignoreCollisions = true;
        };
    in
    {
      nixosConfigurations.linuxpc = nixpkgs.lib.nixosSystem {
        system = "x86_64-linux";
        specialArgs = {
          inherit inputs;
          pkgs-unstable = mkUnstable "x86_64-linux";
        };
        modules = [
          ./modules/cli.nix
          ./modules/fonts.nix
          ./modules/linux/base.nix
          ./modules/linux/crew.nix
          ./modules/linux/desktop.nix
          ./modules/linux/gaming.nix
          ./modules/linux/llama-swap.nix
          ./modules/linux/rex-server.nix
          ./hosts/linuxpc
        ];
      };

      darwinConfigurations = {
        macmini = mkDarwin "macmini";
        macbookair = mkDarwin "macbookair";
      };

      # Standalone CLI environments for non-NixOS hosts.
      packages.aarch64-linux.bubba = mkCli {
        name = "bubba";
        system = "aarch64-linux";
        extraPackages =
          pkgs:
          let
            piLlamaSwap = import ./lib/pi-llama-swap.nix {
              inherit pkgs;
              endpoints = [
                {
                  provider = "llama-swap-linuxpc";
                  baseUrl = "http://linuxpc:11435/v1";
                  uiUrl = "http://linuxpc:11435/ui/";
                  label = "linuxpc";
                }
              ];
            };
            nixSync = import ./lib/nix-sync.nix {
              inherit pkgs;
              mode = "profile";
            };
          in
          [
            pkgs.direnv
            pkgs.nix-direnv
            piLlamaSwap.configureScript
            (import ./lib/rex-server.nix { inherit inputs pkgs; })
            (import ./lib/t3-cli.nix { inherit inputs pkgs; })
            nixSync
          ];
      };
    };
}
