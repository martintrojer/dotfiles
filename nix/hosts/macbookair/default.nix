{ ... }:

{
  networking.hostName = "macbookair";
  system.primaryUser = "martintrojer";
  users.users.martintrojer.home = "/Users/martintrojer";

  # Machine-specific Homebrew casks (merged with modules/darwin/base.nix).
  homebrew.casks = [ ];
}
