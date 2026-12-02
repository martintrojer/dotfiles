{ ... }:

{
  imports = [ ../../modules/darwin/personal.nix ];

  networking.hostName = "macmini";

  # Machine-specific Homebrew casks (merged with base.nix + personal.nix).
  homebrew.casks = [
    "8bitdo-ultimate-software-v2"
    "grok-bot"
    "handbrake-app"
    "musescore"
    "qobuz"
    "raspberry-pi-imager"
    "steam"
    "vlc"
  ];
}
