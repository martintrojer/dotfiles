from __future__ import annotations

import platform

from .model import PackageScope, SystemInfo


def detect_system() -> SystemInfo:
    return SystemInfo(os_name=platform.system())


def active_scopes(
    system: SystemInfo, *, skip_gaming: bool = False
) -> set[PackageScope]:
    """Canonical scope selection — all activation rules live here.

    The gaming scope is active by default on Linux and suppressed with
    `--skip-gaming` for work/laptop hosts that want a pure Sway baseline.
    """
    scopes: set[PackageScope] = {"common"}
    if system.os_name == "Darwin":
        scopes.add("darwin")
    elif system.os_name == "Linux":
        scopes.add("linux")
        if not skip_gaming:
            scopes.add("gaming")
    return scopes
