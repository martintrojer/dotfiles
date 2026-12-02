#!/usr/bin/env python3
"""Host scope selection across NixOS, nix-darwin, and headless non-Nix Linux.

Run: python3 -m unittest discover -s _dotfiles_sync/tests -p 'test_*.py'
"""

from __future__ import annotations

import sys
import unittest
from pathlib import Path
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

from _dotfiles_sync.model import SystemInfo
from _dotfiles_sync.system import active_scopes, detect_system


class NixosScopeTests(unittest.TestCase):
    def test_nixos_gets_linux_and_gaming_without_mise(self) -> None:
        system = SystemInfo(os_name="Linux", is_nixos=True, has_nix=True)
        self.assertEqual(active_scopes(system), {"common", "linux", "gaming"})
        self.assertEqual(active_scopes(system, skip_gaming=True), {"common", "linux"})

    def test_nix_darwin_gets_common_and_darwin_without_mise(self) -> None:
        system = SystemInfo(os_name="Darwin", has_nix=True)
        self.assertEqual(active_scopes(system), {"common", "darwin"})

    def test_darwin_profile_without_runtime_link_keeps_mise_off(self) -> None:
        with (
            patch("_dotfiles_sync.system.platform.system", return_value="Darwin"),
            patch.object(
                Path,
                "exists",
                lambda path: path == Path("/nix/var/nix/profiles/system"),
            ),
        ):
            self.assertEqual(active_scopes(detect_system()), {"common", "darwin"})

    def test_headless_linux_gets_common_and_mise_without_desktop(self) -> None:
        system = SystemInfo(os_name="Linux", is_nixos=False, has_nix=False)
        self.assertEqual(active_scopes(system), {"common", "mise"})

    def test_non_nix_darwin_gets_mise(self) -> None:
        system = SystemInfo(os_name="Darwin", has_nix=False)
        self.assertEqual(active_scopes(system), {"common", "darwin", "mise"})


if __name__ == "__main__":
    unittest.main()
