{
  inputs,
  pkgs,
  ...
}:

let
  localPkgs = import ../../pkgs { inherit inputs pkgs; };
  piLlamaSwapLib = import ../../lib/pi-llama-swap.nix;
  piLlamaSwap = piLlamaSwapLib.mkPiLlamaSwap {
    inherit pkgs;
    endpoints = [ piLlamaSwapLib.linuxpcEndpoint ];
  };
in
[
  pkgs.direnv
  pkgs.nix-direnv
  pkgs.tailscale
  piLlamaSwap.configureScript
  localPkgs.rex-server
  localPkgs.t3-cli
  localPkgs.t3-server-setup
  (localPkgs.nixSync "profile")
]
