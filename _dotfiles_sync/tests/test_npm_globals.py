from __future__ import annotations

import tempfile
import unittest
from pathlib import Path

from _dotfiles_sync.npm_globals import (
    check_npm_globals,
    installed_npm_globals,
    package_name,
    parse_npm_globals,
)


def _touch_pkg(prefix: Path, name: str) -> None:
    pkg_dir = prefix / "lib" / "node_modules" / name
    pkg_dir.mkdir(parents=True, exist_ok=True)
    (pkg_dir / "package.json").write_text(
        '{"name": "' + name + '"}\n', encoding="utf-8"
    )


class NpmGlobalsTests(unittest.TestCase):
    def test_package_name_strips_optional_version(self) -> None:
        self.assertEqual(package_name("typescript"), "typescript")
        self.assertEqual(package_name("typescript@7.0.2"), "typescript")
        self.assertEqual(package_name("@mu-crew/museum"), "@mu-crew/museum")
        self.assertEqual(package_name("@mu-crew/museum@0.6.1"), "@mu-crew/museum")

    def test_parse_npm_globals_ignores_comments_and_blanks(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            manifest = Path(tmp) / "globals.txt"
            manifest.write_text(
                "# header\n\n@mu-crew/mu  # inline\ntypescript@7.0.2\n",
                encoding="utf-8",
            )
            self.assertEqual(
                parse_npm_globals(manifest),
                ["@mu-crew/mu", "typescript@7.0.2"],
            )

    def test_installed_npm_globals_reads_scoped_and_unscoped(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            prefix = Path(tmp)
            _touch_pkg(prefix, "typescript")
            _touch_pkg(prefix, "@mu-crew/museum")
            (prefix / "lib" / "node_modules" / ".bin").mkdir(parents=True)
            self.assertEqual(
                installed_npm_globals(prefix),
                {"typescript", "@mu-crew/museum"},
            )

    def test_check_npm_globals_detects_missing_and_honors_ignore(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp)
            manifest = target / "globals.txt"
            manifest.write_text("@mu-crew/museum\ntypescript\n", encoding="utf-8")
            _touch_pkg(target / ".local", "typescript")

            self.assertTrue(
                check_npm_globals(
                    target,
                    verbose=False,
                    ignore=set(),
                    manifest=manifest,
                    has_npm=True,
                )
            )
            self.assertFalse(
                check_npm_globals(
                    target,
                    verbose=False,
                    ignore={"npm-global:@mu-crew/museum"},
                    manifest=manifest,
                    has_npm=True,
                )
            )
            _touch_pkg(target / ".local", "@mu-crew/museum")
            self.assertFalse(
                check_npm_globals(
                    target,
                    verbose=False,
                    ignore=set(),
                    manifest=manifest,
                    has_npm=True,
                )
            )

    def test_check_npm_globals_skips_when_npm_unavailable(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp)
            manifest = target / "globals.txt"
            manifest.write_text("@mu-crew/museum\n", encoding="utf-8")
            self.assertFalse(
                check_npm_globals(
                    target,
                    verbose=False,
                    ignore=set(),
                    manifest=manifest,
                    has_npm=False,
                )
            )


if __name__ == "__main__":
    unittest.main()
