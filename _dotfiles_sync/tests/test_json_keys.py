"""Behavior tests for JsonKeys merges (Cursor CLI and Pi settings).

The silent failure: --apply rewriting a CLI's JSON config and dropping keys the
tool owns (auth, model, thinking level). Nothing would say so; the next launch
would start logged out or on a different model.
"""

from __future__ import annotations

import json
import tempfile
import unittest
from pathlib import Path

from _dotfiles_sync.json_keys import CURSOR_SETTINGS, LOGGER, PI_SETTINGS


class JsonKeysTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.target = Path(self.tmp.name)

    def test_cursor_apply_merges_and_keeps_cli_owned_keys(self) -> None:
        path = self.target / CURSOR_SETTINGS.path
        path.parent.mkdir(parents=True)
        path.write_text(
            json.dumps(
                {
                    "approvalMode": "allowlist",
                    "authInfo": {"email": "kept@example.com"},
                    "permissions": {"allow": ["Shell(ls)"], "deny": []},
                }
            ),
            encoding="utf-8",
        )
        with self.assertLogs(LOGGER):
            self.assertTrue(
                CURSOR_SETTINGS.check(self.target, verbose=False, ignore=set())
            )
        with self.assertLogs(LOGGER):
            CURSOR_SETTINGS.apply(self.target, verbose=False)
        data = json.loads(path.read_text(encoding="utf-8"))
        self.assertEqual(data["authInfo"], {"email": "kept@example.com"})
        self.assertEqual(data["permissions"], {"allow": ["Shell(ls)"], "deny": []})
        self.assertEqual(data["approvalMode"], CURSOR_SETTINGS.owned["approvalMode"])
        self.assertEqual(data["attribution"], CURSOR_SETTINGS.owned["attribution"])
        self.assertFalse(
            CURSOR_SETTINGS.check(self.target, verbose=False, ignore=set())
        )

    def test_pi_apply_merges_one_level_deep_and_keeps_pi_owned_keys(self) -> None:
        path = self.target / PI_SETTINGS.path
        path.parent.mkdir(parents=True)
        path.write_text(
            json.dumps(
                {
                    "defaultModel": "m",
                    "defaultTools": ["-bash"],
                    "terminal": {"showImages": False},
                }
            ),
            encoding="utf-8",
        )
        with self.assertLogs(LOGGER):
            self.assertTrue(PI_SETTINGS.check(self.target, verbose=False, ignore=set()))
        with self.assertLogs(LOGGER):
            PI_SETTINGS.apply(self.target, verbose=False)
        data = json.loads(path.read_text(encoding="utf-8"))
        self.assertEqual(data["defaultModel"], "m")
        self.assertEqual(data["defaultTools"], PI_SETTINGS.owned["defaultTools"])
        self.assertEqual(
            data["terminal"],
            {"showImages": False, "showTerminalProgress": False, "images": "kitty"},
        )
        self.assertFalse(PI_SETTINGS.check(self.target, verbose=False, ignore=set()))

    def test_apply_leaves_unparseable_files_alone(self) -> None:
        for spec in (CURSOR_SETTINGS, PI_SETTINGS):
            path = self.target / spec.path
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text("{not json", encoding="utf-8")
            with self.assertLogs(LOGGER):
                spec.apply(self.target, verbose=False)
            self.assertEqual(path.read_text(encoding="utf-8"), "{not json")


if __name__ == "__main__":
    unittest.main()
