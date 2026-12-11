"""Behavior tests for TomlKeys merges (~/.grok/config.toml).

The silent failure: --apply rewriting ~/.grok/config.toml and dropping keys
Grok owns (like [models]) or producing invalid TOML.
"""

from __future__ import annotations

import tempfile
import tomllib
import unittest
from pathlib import Path

from _dotfiles_sync.grok_config import GROK_CONFIG, LOGGER


class GrokConfigTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.target = Path(self.tmp.name)

    def test_apply_merges_and_keeps_cli_owned_tables(self) -> None:
        path = self.target / GROK_CONFIG.path
        path.parent.mkdir(parents=True)
        path.write_text(
            '[models]\ndefault = "grok-4"\n\n[ui]\ntheme = "dark"\n',
            encoding="utf-8",
        )
        with self.assertLogs(LOGGER):
            self.assertTrue(GROK_CONFIG.check(self.target, verbose=False, ignore=set()))
        with self.assertLogs(LOGGER):
            GROK_CONFIG.apply(self.target, verbose=False)
        data = tomllib.loads(path.read_text(encoding="utf-8"))
        self.assertEqual(data["models"], {"default": "default"})
        self.assertEqual(data["ui"]["theme"], "terminal")
        self.assertEqual(data["ui"]["multiline_default"], False)
        self.assertEqual(data["ui"]["page_flip_on_send"], False)
        self.assertEqual(data["ui"]["permission_mode"], "always-approve")
        self.assertEqual(data["ui"]["turn_token_count"], True)
        self.assertEqual(data["ui"]["notifications"]["program_status"], "on")
        self.assertEqual(data["keys"]["vim"], "all")
        self.assertEqual(data["cli"]["channel"], "unified")
        self.assertEqual(data["cli"]["installer"], "internal")
        self.assertEqual(data["cli"]["channels"]["unified"]["binary"], "agent-host")
        self.assertEqual(
            data["cli"]["channels"]["unified"]["sources"],
            GROK_CONFIG.owned["cli"]["channels"]["unified"]["sources"],
        )
        self.assertFalse(GROK_CONFIG.check(self.target, verbose=False, ignore=set()))

    def test_apply_creates_missing_file_and_is_idempotent(self) -> None:
        with self.assertLogs(LOGGER):
            GROK_CONFIG.apply(self.target, verbose=False)
        path = self.target / GROK_CONFIG.path
        first = path.read_text(encoding="utf-8")
        self.assertFalse(GROK_CONFIG.check(self.target, verbose=False, ignore=set()))
        GROK_CONFIG.apply(self.target, verbose=False)
        self.assertEqual(path.read_text(encoding="utf-8"), first)

    def test_apply_leaves_unparseable_file_alone(self) -> None:
        path = self.target / GROK_CONFIG.path
        path.parent.mkdir(parents=True)
        path.write_text("[broken\n", encoding="utf-8")
        with self.assertLogs(LOGGER):
            GROK_CONFIG.apply(self.target, verbose=False)
        self.assertEqual(path.read_text(encoding="utf-8"), "[broken\n")

    def test_check_respects_ignore(self) -> None:
        self.assertFalse(
            GROK_CONFIG.check(self.target, verbose=False, ignore={GROK_CONFIG.issue_id})
        )


if __name__ == "__main__":
    unittest.main()
