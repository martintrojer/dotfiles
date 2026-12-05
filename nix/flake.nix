{
  description = "Declarative NixOS + nix-darwin configurations (linuxpc, macmini, macbookair)";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixos-unstable";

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

    # Personal CLI flakes (cross-platform: x86_64-linux + aarch64-darwin)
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
            ./hosts/${host}
          ];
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
          ./modules/linux/desktop.nix
          ./modules/linux/gaming.nix
          ./hosts/linuxpc
        ];
      };

      darwinConfigurations = {
        macmini = mkDarwin "macmini";
        macbookair = mkDarwin "macbookair";
      };
    };
}
