{
  inputs,
  pkgs,
  pkgs-unstable,
}:

let
  system = pkgs.stdenv.hostPlatform.system;

  crew = import ./crew.nix {
    inherit inputs pkgs pkgs-unstable;
  };

  personalPackages = crew.packages ++ [
    inputs.vtmux.packages.${system}.vtmux-as-tmux
    inputs.debrief.packages.${system}.default
    inputs.mdroots.packages.${system}.default
    inputs.ramble.packages.${system}.default
  ];

  # Fast-moving dev tools & AI agents pulled selectively from nixpkgs-unstable.
  # grok stays out: nixpkgs only has legacy 1.x; unified 2.x is installed by
  # dotfiles-sync (see grok/README.md).
  unstablePackages = with pkgs-unstable; [
    jujutsu
    neovim
    opencode
    pi-coding-agent
    uv
    yazi
  ];
in
# Shared cross-OS CLI baseline (NixOS, nix-darwin, and standalone Nix on bubba).
# Compilers/toolchains and project-heavy LSPs live in per-repo direnv devShells.
personalPackages
++ unstablePackages
++ (with pkgs; [
  # VCS & core
  gh
  git
  git-lfs

  # Editor & shell utilities
  bat
  btop
  eza
  fastfetch
  fd
  fzf
  gdu
  ripgrep
  tree-sitter
  zoxide

  # Host runtimes and utilities
  python3
  rsync
  sqlite

  # Shared editor language servers
  lua-language-server
  typos-lsp
])
