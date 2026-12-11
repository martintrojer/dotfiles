"""Ensure the unified Grok Build CLI is installed under ~/.local.

Nixpkgs only ships legacy 1.x. Unified 2.x (Cursor login) comes from the
vendor feed and self-updates; this module only installs when missing.
"""

from __future__ import annotations

import logging
import os
import subprocess
from pathlib import Path
from typing import Final

from .config import lazy_header

LOGGER: Final[logging.Logger] = logging.getLogger("dotfiles-sync")

ISSUE_ID: Final[str] = "grok-cli"
INSTALL_SCRIPT_URL: Final[str] = "https://x.ai/cli/unified/install.sh"


def unified_cli_present(target: Path) -> bool:
    """True when the vendor unified layout is already linked in."""
    agent = target / ".grok" / "bin" / "agent-host"
    local = target / ".local" / "bin" / "grok"
    return (agent.exists() or agent.is_symlink()) and (
        local.exists() or local.is_symlink()
    )


def check_grok_cli(target: Path, *, verbose: bool, ignore: set[str]) -> bool:
    if ISSUE_ID in ignore:
        return False
    if unified_cli_present(target):
        if verbose:
            LOGGER.debug("OK: grok unified CLI")
        return False
    lazy_header(ISSUE_ID)()
    LOGGER.warning(
        f"MISSING: grok unified CLI "
        f"(~/.grok/bin/agent-host + ~/.local/bin/grok; --ignore {ISSUE_ID})"
    )
    return True


def apply_grok_cli(target: Path, *, verbose: bool) -> None:
    if unified_cli_present(target):
        if verbose:
            LOGGER.debug("OK: grok unified CLI")
        return

    print_header = lazy_header(ISSUE_ID)
    print_header()
    LOGGER.warning(f"INSTALLING: grok unified CLI from {INSTALL_SCRIPT_URL}")
    env = {**os.environ, "HOME": str(target)}
    try:
        subprocess.run(
            [
                "bash",
                "-c",
                f"curl -fsSL {INSTALL_SCRIPT_URL} | bash",
            ],
            check=True,
            env=env,
        )
    except (OSError, subprocess.CalledProcessError) as exc:
        print_header()
        LOGGER.warning(f"FAILED: grok unified CLI install ({exc})")
        return

    if unified_cli_present(target):
        print_header()
        LOGGER.warning("INSTALLED: grok unified CLI")
    else:
        print_header()
        LOGGER.warning(
            "FAILED: grok unified CLI install finished but layout still missing"
        )
