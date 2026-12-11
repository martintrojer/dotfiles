"""Non-interactive zsh must export MU_SYNC_DIR.

mu treats an unset MU_SYNC_DIR as sync off. SSH and `zsh -c` load .zshenv
and skip .zshrc, so the export has to live in .zshenv.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory

REPO = Path(__file__).resolve().parents[2]
ZSH = shutil.which("zsh")
NIXOS_SW_BIN = Path("/run/current-system/sw/bin")


class ZshenvTests(unittest.TestCase):
    @unittest.skipUnless(ZSH, "requires zsh")
    def test_noninteractive_zsh_exports_mu_sync_dir(self) -> None:
        assert ZSH is not None
        with TemporaryDirectory() as tmp:
            home = Path(tmp)
            (home / ".zshenv").write_text((REPO / "zsh/.zshenv").read_text())
            result = subprocess.run(
                [ZSH, "-c", 'print -r -- "$MU_SYNC_DIR"'],
                env={
                    "HOME": str(home),
                    "ZDOTDIR": str(home),
                    "PATH": "/usr/bin:/bin",
                },
                check=True,
                capture_output=True,
                text=True,
            )
        self.assertEqual(result.stdout.strip(), str(home / ".local/share/mu-sync"))

    @unittest.skipUnless(ZSH, "requires zsh")
    @unittest.skipUnless(
        NIXOS_SW_BIN.is_dir(),
        "requires NixOS /run/current-system/sw/bin",
    )
    def test_restores_nixos_sw_bin_when_set_environment_skipped(self) -> None:
        """Agent hosts inherit __NIXOS_SET_ENVIRONMENT_DONE=1 with a stripped PATH.

        /etc/zshenv then skips set-environment, so systemPackages (eza, …)
        vanish unless .zshenv puts /run/current-system/sw/bin back.
        """
        assert ZSH is not None
        eza = NIXOS_SW_BIN / "eza"
        if not eza.is_file():
            self.skipTest("eza not in /run/current-system/sw/bin")
        with TemporaryDirectory() as tmp:
            home = Path(tmp)
            (home / ".zshenv").write_text((REPO / "zsh/.zshenv").read_text())
            result = subprocess.run(
                [ZSH, "-c", "command -v eza"],
                env={
                    "HOME": str(home),
                    "USER": os.environ.get("USER", "test"),
                    "ZDOTDIR": str(home),
                    "PATH": str(home / "empty"),
                    "__NIXOS_SET_ENVIRONMENT_DONE": "1",
                },
                check=False,
                capture_output=True,
                text=True,
            )
        self.assertEqual(result.returncode, 0, msg=result.stderr)
        self.assertEqual(result.stdout.strip(), str(eza))
