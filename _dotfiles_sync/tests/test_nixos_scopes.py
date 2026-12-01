#!/usr/bin/env python3
"""NixOS scope selection: linux + gaming without Fedora-only systemd masks.

Run: python3 -m unittest discover -s _dotfiles_sync/tests -p 'test_*.py'
"""

from __future__ import annotations

import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

from _dotfiles_sync.model import SystemInfo
from _dotfiles_sync.system import active_scopes


class NixosScopeTests(unittest.TestCase):
    def test_nixos_gets_linux_and_gaming_without_fedora(self) -> None:
        system = SystemInfo(os_name="Linux", is_fedora=False, is_nixos=True)
        self.assertEqual(active_scopes(system), {"common", "linux", "gaming"})
        self.assertEqual(active_scopes(system, skip_gaming=True), {"common", "linux"})

    def test_fedora_keeps_fedora_scope(self) -> None:
        system = SystemInfo(os_name="Linux", is_fedora=True)
        self.assertEqual(active_scopes(system), {"common", "linux", "fedora", "gaming"})


if __name__ == "__main__":
    unittest.main()
