from __future__ import annotations

import platform
from pathlib import Path

from .model import PackageScope, SystemInfo


def detect_system() -> SystemInfo:
    os_name = platform.system()
    is_nixos = os_name == "Linux" and Path("/etc/NIXOS").exists()
    has_nix = Path("/run/current-system").exists()
    return SystemInfo(os_name=os_name, is_nixos=is_nixos, has_nix=has_nix)


def active_scopes(
    system: SystemInfo, *, skip_gaming: bool = False
) -> set[PackageScope]:
    """Canonical scope selection — all activation rules live here.

    NixOS hosts get the Linux desktop stack (`linux` + opt-out `gaming`).
    Headless non-Nix Linux hosts (e.g. Raspberry Pi) get `common` + `mise`
    without pulling in Wayland/Sway desktop packages. NixOS and nix-darwin
    hosts (`/run/current-system` present) omit `mise`.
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
