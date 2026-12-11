"""Behavior tests for pinned git clone apply helpers."""

from __future__ import annotations

import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest import mock

from _dotfiles_sync import config, external


class ApplyPinnedCloneTests(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)

    def test_dangling_symlink_warns_and_does_not_crash(self) -> None:
        dest = self.root / "plugin"
        dest.symlink_to(self.root / "missing-target")
        with (
            mock.patch.object(external.subprocess, "run") as run_mock,
            self.assertLogs("dotfiles-sync", level="WARNING") as caught,
        ):
            external._apply_pinned_clone(
                name="demo",
                url="https://example.invalid/demo.git",
                ref="deadbeef",
                dest=dest,
                verbose=False,
                print_header=config.lazy_header("external-test"),
            )
        run_mock.assert_not_called()
        self.assertTrue(any("BLOCKED:" in line for line in caught.output))

    def test_git_failure_logs_warning_and_returns_cleanly(self) -> None:
        dest = self.root / "plugin"
        with (
            mock.patch.object(
                external.subprocess,
                "run",
                side_effect=subprocess.CalledProcessError(128, ["git", "clone"]),
            ),
            self.assertLogs("dotfiles-sync", level="WARNING") as caught,
        ):
            external._apply_pinned_clone(
                name="demo",
                url="https://example.invalid/demo.git",
                ref="deadbeef",
                dest=dest,
                verbose=False,
                print_header=config.lazy_header("external-test"),
            )
        self.assertTrue(
            any("FAILED: demo @ deadbeef" in line for line in caught.output)
        )


if __name__ == "__main__":
    unittest.main()
