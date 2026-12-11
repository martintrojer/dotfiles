"""Behavior tests for the unified Grok CLI ensure step."""

from __future__ import annotations

import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest import mock

from _dotfiles_sync import grok_cli


class GrokCliTests(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.target = Path(self.tmp.name)

    def _plant_unified(self) -> None:
        agent = self.target / ".grok" / "bin" / "agent-host"
        local = self.target / ".local" / "bin" / "grok"
        agent.parent.mkdir(parents=True)
        local.parent.mkdir(parents=True)
        agent.write_text("fake\n", encoding="utf-8")
        local.symlink_to(agent)

    def test_check_reports_missing(self) -> None:
        with self.assertLogs(grok_cli.LOGGER, level="WARNING") as caught:
            self.assertTrue(
                grok_cli.check_grok_cli(self.target, verbose=False, ignore=set())
            )
        self.assertTrue(any("MISSING:" in line for line in caught.output))

    def test_check_ok_when_layout_present(self) -> None:
        self._plant_unified()
        self.assertFalse(
            grok_cli.check_grok_cli(self.target, verbose=False, ignore=set())
        )

    def test_check_respects_ignore(self) -> None:
        self.assertFalse(
            grok_cli.check_grok_cli(
                self.target, verbose=False, ignore={grok_cli.ISSUE_ID}
            )
        )

    def test_apply_is_noop_when_present(self) -> None:
        self._plant_unified()
        with mock.patch.object(grok_cli.subprocess, "run") as run_mock:
            grok_cli.apply_grok_cli(self.target, verbose=False)
        run_mock.assert_not_called()

    def test_apply_runs_installer_when_missing(self) -> None:
        def fake_run(cmd, **kwargs):
            self._plant_unified()
            return subprocess.CompletedProcess(cmd, 0)

        with (
            mock.patch.object(
                grok_cli.subprocess, "run", side_effect=fake_run
            ) as run_mock,
            self.assertLogs(grok_cli.LOGGER, level="WARNING") as caught,
        ):
            grok_cli.apply_grok_cli(self.target, verbose=False)
        run_mock.assert_called_once()
        self.assertTrue(any("INSTALLING:" in line for line in caught.output))
        self.assertTrue(any("INSTALLED:" in line for line in caught.output))
        self.assertEqual(run_mock.call_args.kwargs["env"]["HOME"], str(self.target))


if __name__ == "__main__":
    unittest.main()
