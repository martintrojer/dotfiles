"""Behavior tests for merging osc7577-hook entries into ~/.grok/hooks/hooks.json.

The silent failure: --apply overwriting ~/.grok/hooks/hooks.json and dropping
muzzle/museum hooks, or duplicating entries on re-run.
"""

from __future__ import annotations

import json
import tempfile
import unittest
from pathlib import Path

from _dotfiles_sync import osc7577_hooks


class Osc7577HooksTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.target = Path(self.tmp.name)
        self.grok_path = self.target / osc7577_hooks.GROK_HOOKS_PATH

    def test_apply_preserves_existing_hooks_and_is_idempotent(self) -> None:
        self.grok_path.parent.mkdir(parents=True)
        self.grok_path.write_text(
            json.dumps(
                {
                    "hooks": {
                        "PreToolUse": [
                            {
                                "matcher": "Bash",
                                "hooks": [
                                    {
                                        "type": "command",
                                        "command": "muzzle hook grok",
                                    }
                                ],
                            }
                        ],
                        "SessionStart": [
                            {
                                "hooks": [
                                    {
                                        "type": "command",
                                        "command": "museum hook grok",
                                    }
                                ]
                            }
                        ],
                    }
                }
            ),
            encoding="utf-8",
        )
        with self.assertLogs(osc7577_hooks.LOGGER):
            self.assertTrue(
                osc7577_hooks.check_osc7577_hooks(
                    self.target, verbose=False, ignore=set()
                )
            )
        with self.assertLogs(osc7577_hooks.LOGGER):
            osc7577_hooks.apply_osc7577_hooks(self.target, verbose=False)

        data = json.loads(self.grok_path.read_text(encoding="utf-8"))
        self.assertEqual(
            data["hooks"]["PreToolUse"],
            [
                {
                    "matcher": "Bash",
                    "hooks": [
                        {
                            "type": "command",
                            "command": "muzzle hook grok",
                        }
                    ],
                }
            ],
        )
        self.assertEqual(
            data["hooks"]["SessionStart"],
            [
                {"hooks": [{"type": "command", "command": "museum hook grok"}]},
                {"hooks": [{"type": "command", "command": osc7577_hooks.GROK_COMMAND}]},
            ],
        )
        self.assertFalse(
            osc7577_hooks.check_osc7577_hooks(self.target, verbose=False, ignore=set())
        )
        osc7577_hooks.apply_osc7577_hooks(self.target, verbose=False)
        after = json.loads(self.grok_path.read_text(encoding="utf-8"))
        self.assertEqual(len(after["hooks"]["SessionStart"]), 2)

    def test_apply_creates_missing_file(self) -> None:
        with self.assertLogs(osc7577_hooks.LOGGER):
            osc7577_hooks.apply_osc7577_hooks(self.target, verbose=False)
        data = json.loads(self.grok_path.read_text(encoding="utf-8"))
        for event in osc7577_hooks.GROK_EVENTS:
            self.assertEqual(
                data["hooks"][event],
                [
                    {
                        "hooks": [
                            {"type": "command", "command": osc7577_hooks.GROK_COMMAND}
                        ]
                    }
                ],
            )
        self.assertFalse(
            osc7577_hooks.check_osc7577_hooks(self.target, verbose=False, ignore=set())
        )

    def test_apply_leaves_unparseable_file_alone(self) -> None:
        self.grok_path.parent.mkdir(parents=True)
        self.grok_path.write_text("{not json", encoding="utf-8")
        with self.assertLogs(osc7577_hooks.LOGGER):
            osc7577_hooks.apply_osc7577_hooks(self.target, verbose=False)
        self.assertEqual(self.grok_path.read_text(encoding="utf-8"), "{not json")

    def test_check_respects_ignore(self) -> None:
        self.assertFalse(
            osc7577_hooks.check_osc7577_hooks(
                self.target, verbose=False, ignore={osc7577_hooks.ISSUE_ID}
            )
        )


if __name__ == "__main__":
    unittest.main()
