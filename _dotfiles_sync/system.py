from __future__ import annotations

import os
import platform
from pathlib import Path

from .model import PackageScope, SystemInfo


def _has_darwin_system() -> bool:
    # The profile survives when the runtime link is missing.
    for generation in ("/run/current-system", "/nix/var/nix/profiles/system"):
        rebuild = Path(generation) / "sw/bin/darwin-rebuild"
        if rebuild.is_file() and os.access(rebuild, os.X_OK):
            return True
    return False


def detect_system() -> SystemInfo:
    os_name = platform.system()
    is_nixos = os_name == "Linux" and Path("/etc/NIXOS").is_file()
    has_nix = is_nixos or (os_name == "Darwin" and _has_darwin_system())
    return SystemInfo(os_name=os_name, is_nixos=is_nixos, has_nix=has_nix)


def active_scopes(
    system: SystemInfo, *, skip_gaming: bool = False
) -> set[PackageScope]:
    """Canonical scope selection — all activation rules live here.

    NixOS hosts get the Linux desktop stack (`linux` + opt-out `gaming`).
    Headless non-Nix Linux hosts (e.g. Raspberry Pi) get `common` + `mise`
    without pulling in Wayland/Sway desktop packages. NixOS and nix-darwin
    hosts omit `mise`.
    """
    scopes: set[PackageScope] = {"common"}
    if not system.has_nix:
        scopes.add("mise")
    if system.os_name == "Darwin":
        scopes.add("darwin")
    elif system.is_nixos:
        scopes.add("linux")
        if not skip_gaming:
            scopes.add("gaming")
    return scopes
