"""Behavior tests for the Cursor CLI settings merge.

The silent failure: --apply rewriting cli-config.json and dropping keys the
CLI owns (auth, model, caches). Nothing would say so; the next agent launch
would start logged out or on a different model.
"""

from __future__ import annotations

import json
import tempfile
import unittest
from pathlib import Path

from _dotfiles_sync.json_keys import CURSOR_SETTINGS, LOGGER


class CursorSettingsTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.target = Path(self.tmp.name)
        self.path = self.target / CURSOR_SETTINGS.path

    def tearDown(self) -> None:
        self.tmp.cleanup()

    def test_apply_merges_and_keeps_cli_owned_keys(self) -> None:
        self.path.parent.mkdir(parents=True)
        self.path.write_text(
            json.dumps(
                {
                    "approvalMode": "allowlist",
                    "authInfo": {"email": "kept@example.com"},
                    "permissions": {"allow": ["Shell(ls)"], "deny": []},
                }
            )
        )
        with self.assertLogs(LOGGER):
            self.assertTrue(
                CURSOR_SETTINGS.check(self.target, verbose=False, ignore=set())
            )
        with self.assertLogs(LOGGER):
            CURSOR_SETTINGS.apply(self.target, verbose=False)
        data = json.loads(self.path.read_text())
        self.assertEqual(data["authInfo"], {"email": "kept@example.com"})
        self.assertEqual(data["permissions"], {"allow": ["Shell(ls)"], "deny": []})
        self.assertEqual(data["approvalMode"], CURSOR_SETTINGS.owned["approvalMode"])
        self.assertEqual(data["attribution"], CURSOR_SETTINGS.owned["attribution"])
        self.assertFalse(
            CURSOR_SETTINGS.check(self.target, verbose=False, ignore=set())
        )

    def test_apply_leaves_unparseable_file_alone(self) -> None:
        self.path.parent.mkdir(parents=True)
        self.path.write_text("{not json")
        with self.assertLogs(LOGGER):
            CURSOR_SETTINGS.apply(self.target, verbose=False)
        self.assertEqual(self.path.read_text(), "{not json")


if __name__ == "__main__":
    unittest.main()
