{ inputs, pkgs, ... }:

let
  system = pkgs.stdenv.hostPlatform.system;

  personalPackages = [
    inputs.vtmux.packages.${system}.vtmux-as-tmux
    inputs.debrief.packages.${system}.default
    inputs.mdroots.packages.${system}.default
    inputs.ramble.packages.${system}.default
  ];

  # Cross-OS CLI baseline (factored cleanly for potential Phase 4 macOS reuse).
  # Keep only tools needed globally; compilers/toolchains (gcc, rustup, go, lua),
  # heavy language LSPs (rust-analyzer, gopls, tsgo, html/css), and project
  # linters live in per-repo direnv/flake devShells or `nix run`.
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

  # Linux-only CLI extras (mirrors mise-linux/.config/mise/conf.d/linux.toml).
  linuxCliPackages = with pkgs; [
    bluetui
    btop
    imagemagick
    rclone
    systemctl-tui
  ];
in
{
  environment.systemPackages = cliPackages ++ linuxCliPackages;
}
