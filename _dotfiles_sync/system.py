from __future__ import annotations

import platform
from pathlib import Path

from .model import PackageScope, SystemInfo


def detect_system() -> SystemInfo:
    os_name = platform.system()
    is_nixos = os_name == "Linux" and Path("/etc/NIXOS").is_file()
    return SystemInfo(os_name=os_name, is_nixos=is_nixos)


def active_scopes(
    system: SystemInfo, *, skip_gaming: bool = False
) -> set[PackageScope]:
    """Canonical scope selection — all activation rules live here.

    NixOS hosts get the Linux desktop stack (`linux` + opt-out `gaming`).
    Headless Linux hosts (e.g. Raspberry Pi) get `common` without pulling in
    Wayland/Sway desktop packages.
    """
    scopes: set[PackageScope] = {"common"}
    if system.os_name == "Darwin":
        scopes.add("darwin")
    elif system.is_nixos:
        scopes.add("linux")
        if not skip_gaming:
            scopes.add("gaming")
    return scopes
