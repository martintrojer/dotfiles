{ ... }:

{
  system.primaryUser = "martintrojer";
  users.users.martintrojer.home = "/Users/martintrojer";

  # Shared across personal Macs (macmini + macbookair); merged with base.nix.
  homebrew.casks = [
    "google-chrome"
    "localsend"
    "puremac"
    "rex-app"
    "tailscale-app"
  ];
}
