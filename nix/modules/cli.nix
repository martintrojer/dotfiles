{
  inputs,
  lib,
  pkgs,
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

  # Shared cross-OS CLI baseline (NixOS + nix-darwin).
  # Compilers/toolchains and project-heavy LSPs live in per-repo direnv devShells.
  cliPackages =
    personalPackages
    ++ (with pkgs; [
      # VCS & core
      gh
      git
      git-lfs
      gnumake
      jujutsu

      # Editor & shell utilities
      bat
      btop
      eza
      fastfetch
      fd
      fzf
      gdu
      neovim
      ripgrep
      tokei
      tree-sitter
      vale
      yazi
      zoxide

      # Host runtimes & agents
      codex
      cursor-cli
      lua54Packages.luacheck
      nodejs
      opencode
      pi-coding-agent
      python3
      rsync
      sqlite
      uv

      # Universal lightweight LSPs + Nix hygiene
      bash-language-server
      deadnix
      lua-language-server
      nixfmt
      statix
      taplo
      typos-lsp
    ]);

  # Linux-only CLI extras.
  linuxCliPackages = lib.optionals pkgs.stdenv.hostPlatform.isLinux (
    with pkgs;
    [
      bluetui
      imagemagick
      rclone
      systemctl-tui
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
