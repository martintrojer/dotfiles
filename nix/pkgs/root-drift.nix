{ pkgs }:

pkgs.writeShellApplication {
  name = "root-drift";
  runtimeInputs = with pkgs; [
    btrfs-progs
    rsync
    util-linux
  ];
  text = builtins.readFile ../scripts/root-drift.sh;
}
