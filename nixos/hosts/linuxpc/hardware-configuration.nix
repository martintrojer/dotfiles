# Placeholder — overwrite with `nixos-generate-config --show-hardware-config`
# during Phase 1 install on linuxpc.
#
# Expected btrfs mount options on the generated fileSystems entries:
#   - `/`, `/nix`, `/var/log`: [ "subvol=@..." "compress-force=zstd:1" "noatime" ]
#   - `/home`:                 [ "subvol=@home" "compress=zstd:1" "noatime" ]
{ ... }:

{
  # Populated by nixos-generate-config on the live ISO.
}
