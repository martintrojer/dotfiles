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
    "t3-code"
    "tailscale-app"
  ];

  # Discover linuxpc's RX 7800 XT models dynamically over LAN/Tailscale.
  localLlm.extraEndpoints = [
    (import ../../lib/pi-llama-swap.nix).linuxpcEndpoint
  ];
}
