#!/usr/bin/env bash
set -euo pipefail

root=/
baseline=/.root-clean

fail() {
  printf 'root-drift: %s\n' "$*" >&2
  exit 2
}

(( EUID == 0 )) || fail 'run with sudo to read protected files'
[[ $(findmnt --noheadings --mountpoint "$root" --output FSTYPE) == btrfs ]] ||
  fail 'the root filesystem is not Btrfs'
[[ ! -L $baseline && $(btrfs property get -ts "$baseline" ro 2>/dev/null) == ro=true ]] ||
  fail "$baseline must be a read-only Btrfs snapshot (see nix/README.md)"

# Live root is the source: *deleting means a baseline path is missing live.
# Skip timestamp-only churn; checksums still detect same-size content changes.
if ! changes=$(rsync --archive --acls --xattrs --checksum --no-times \
  --dry-run --itemize-changes --delete --one-file-system \
  --exclude='/.root-clean' --exclude='/boot/' --exclude='/dev/' \
  --exclude='/home/' --exclude='/nix/' --exclude='/proc/' --exclude='/run/' \
  --exclude='/sys/' --exclude='/tmp/' --exclude='/var/log/' --exclude='/var/tmp/' \
  -- "${root%/}/" "$baseline/"); then
  fail 'comparison failed; no clean result reported'
fi

if [[ -n $changes ]]; then
  printf '%s\n' "$changes"
  exit 1
fi
printf 'No root filesystem drift from %s.\n' "$baseline"
