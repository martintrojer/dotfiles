{
  inputs,
  lib,
  pkgs,
  pkgs-unstable,
  ...
}:

let
  system = pkgs.stdenv.hostPlatform.system;

  personalPackages = [
    inputs.vtmux.packages.${system}.vtmux-as-tmux
    inputs.debrief.packages.${system}.default
    inputs.mdroots.packages.${system}.default
    inputs.ramble.packages.${system}.default
  ];

  # Fast-moving dev tools & AI agents pulled selectively from nixpkgs-unstable.
  unstablePackages = with pkgs-unstable; [
    codex
    cursor-cli
    jujutsu
    neovim
    opencode
    uv
    yazi
  ];

  # Shared cross-OS CLI baseline (NixOS + nix-darwin).
  # Compilers/toolchains and project-heavy LSPs live in per-repo direnv devShells.
  cliPackages =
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
      tokei
      tree-sitter
      zoxide

      # Host runtimes and utilities
      nodejs
      python3
      rsync
      sqlite

      # Shared editor language servers
      lua-language-server
      typos-lsp
    ]);

  # Linux-only CLI extras.
  linuxCliPackages = lib.optionals pkgs.stdenv.hostPlatform.isLinux (
    with pkgs;
    [
      bluetui
      imagemagick
    ]
  );

  # macOS-only CLI extras.
  darwinCliPackages = lib.optionals pkgs.stdenv.hostPlatform.isDarwin (
    with pkgs;
    [
      nh
    ]
  );
in
{
  environment.systemPackages = cliPackages ++ linuxCliPackages ++ darwinCliPackages;
}
