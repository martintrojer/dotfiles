from __future__ import annotations

import os
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory
from unittest.mock import patch

from _dotfiles_sync.cli import run_check_tasks
from _dotfiles_sync.inventory import build_specs


class MiseToolsTests(unittest.TestCase):
    def test_mise_status_controls_the_check_result(self) -> None:
        cases = (
            ("all installed", "", False, ""),
            ("missing version", "echo 'node 26 (missing)'\n", True, "mise install"),
            (
                "unresolved version",
                """[ "$MISE_QUIET" = false ] && echo 'mise WARN Failed to resolve cursor-cli' >&2
exit 0
""",
                True,
                "Failed to resolve cursor-cli",
            ),
            ("no executable", None, True, "mise is not installed"),
        )
        for name, output, expected, detail in cases:
            with self.subTest(case=name), TemporaryDirectory() as tmp:
                target = Path(tmp)
                bin_dir = target / ".local/bin"
                bin_dir.mkdir(parents=True)
                if output is not None:
                    mise = bin_dir / "mise"
                    mise.write_text(
                        "#!/bin/sh\n"
                        '[ "$*" = "ls --global --missing --no-header" ] || exit 2\n'
                        + output
                    )
                    mise.chmod(0o755)
                with (
                    patch(
                        "_dotfiles_sync.cli.check_private_env_mistakes",
                        return_value=False,
                    ),
                    patch.object(Path, "home", return_value=target),
                    patch.dict(os.environ, {"PATH": str(bin_dir), "MISE_QUIET": "1"}),
                ):
                    check_args = (target, build_specs(), {"mise"})
                    if expected:
                        with self.assertLogs("dotfiles-sync", level="WARNING") as logs:
                            self.assertTrue(
                                run_check_tasks(
                                    *check_args,
                                    full_run=False,
                                    verbose=False,
                                    ignore=set(),
                                )
                            )
                        self.assertIn(detail, "\n".join(logs.output))
                    else:
                        self.assertFalse(
                            run_check_tasks(
                                *check_args, full_run=False, verbose=False, ignore=set()
                            )
                        )
