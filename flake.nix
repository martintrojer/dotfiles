{
  description = "Dotfiles development and validation tools";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    vtmux = {
      url = "github:martintrojer/vtmux/436f95fee35f37be0f796f6ab9fe88c51617bf26";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      nixpkgs,
      vtmux,
      ...
    }:
    {
      devShells = nixpkgs.lib.genAttrs [ "x86_64-linux" "aarch64-darwin" ] (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        {
          default = pkgs.mkShell {
            packages =
              (with pkgs; [
                # Core gate & test dependencies
                bash
                fd
                git
                gnumake
                nodejs
                python3
                ripgrep
                zsh

                # Repo linters & formatters
                deadnix
                lua54Packages.luacheck
                nixfmt
                prettier
                shellcheck
                statix
                stylua

                # Language servers for every language in this repo
                bash-language-server
                lua-language-server
                ruff
                taplo
                ty
                typescript
                vscode-langservers-extracted
              ])
              ++ [ vtmux.packages.${system}.vtmux-as-tmux ];

            # Do not let an old user-local Lua rock override the shell's linter.
            env.LUACHECK = "${pkgs.lua54Packages.luacheck}/bin/luacheck";
          };
        }
      );
    };
}
