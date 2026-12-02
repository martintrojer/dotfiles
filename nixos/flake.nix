{
  description = "NixOS configuration for linuxpc";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    swayward = {
      url = "github:swayward-wm/swayward";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    swaywardlock = {
      url = "github:swayward-wm/swaywardlock";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    vtmux = {
      url = "github:martintrojer/vtmux";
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
    debrief = {
      url = "github:martintrojer/debrief";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # vecgrep.url = "github:martintrojer/vecgrep";
  };

  outputs =
    { nixpkgs, ... }@inputs:
    {
      nixosConfigurations.linuxpc = nixpkgs.lib.nixosSystem {
        system = "x86_64-linux";
        specialArgs = { inherit inputs; };
        modules = [
          ./hosts/linuxpc
        ];
      };
    };
}
