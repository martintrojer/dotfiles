"""mu-sync-linuxpc must name a missing MU_SYNC_DIR instead of a generic error."""

from __future__ import annotations

import os
import subprocess
import sys
import unittest
from pathlib import Path

SCRIPT = Path(__file__).parents[1] / "mu-sync-linuxpc"


class MuSyncLinuxpcTests(unittest.TestCase):
    def run_script(self, env: dict[str, str]) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [sys.executable, str(SCRIPT)],
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )

    def test_unset_sync_dir(self) -> None:
        env = os.environ.copy()
        env.pop("MU_SYNC_DIR", None)
        result = self.run_script(env)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("MU_SYNC_DIR is unset", result.stderr)

    def test_missing_sync_dir_names_the_path(self) -> None:
        missing = "/no/such/mu-sync-dir"
        env = os.environ.copy()
        env["MU_SYNC_DIR"] = missing
        result = self.run_script(env)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn(f"MU_SYNC_DIR is missing: {missing}", result.stderr)
