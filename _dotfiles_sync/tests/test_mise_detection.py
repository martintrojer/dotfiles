"""Exercise the same host fixtures through dotfiles-sync and zsh."""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory
from unittest.mock import patch

from _dotfiles_sync.system import active_scopes, detect_system

REPO = Path(__file__).resolve().parents[2]
NIXOS = "/etc/NIXOS"
RUNTIME = "/run/current-system"
PROFILE = "/nix/var/nix/profiles/system"
DEFAULT = "/nix/var/nix/profiles/default"
DARWIN = "/sw/bin/darwin-rebuild"
ZSH = shutil.which("zsh")

# A trailing slash creates a directory, "!" leaves a file non-executable,
# and "missing" makes a dangling link.
CASES = (
    ("linuxpc", "Linux", (NIXOS,), False),
    ("bubba", "Linux", (), True),
    ("Linux standalone Nix", "Linux", (DEFAULT + "/bin/nix",), True),
    ("Linux foreign runtime link", "Linux", (RUNTIME + DARWIN,), True),
    ("NixOS marker directory", "Linux", (NIXOS + "/",), True),
    ("Darwin runtime generation", "Darwin", (RUNTIME + DARWIN,), False),
    ("Darwin fallback profile", "Darwin", (PROFILE + DARWIN,), False),
    ("Darwin both generations", "Darwin", (RUNTIME + DARWIN, PROFILE + DARWIN), False),
    ("Darwin empty markers", "Darwin", (RUNTIME + "/", PROFILE + "/"), True),
    ("Darwin non-executable rebuild", "Darwin", (PROFILE + DARWIN + "!",), True),
    ("Darwin dangling generation", "Darwin", ("missing",), True),
    ("Darwin standalone Nix", "Darwin", (DEFAULT + "/bin/nix",), True),
    ("work Mac", "Darwin", (), True),
)


def make_markers(root: Path, markers: tuple[str, ...]) -> None:
    for marker in markers:
        if marker == "missing":
            link = root / PROFILE.lstrip("/")
            link.parent.mkdir(parents=True)
            link.symlink_to(root / "absent")
        elif marker.endswith("/"):
            (root / marker.lstrip("/")).mkdir(parents=True)
        else:
            path = root / marker.lstrip("/").removesuffix("!")
            path.parent.mkdir(parents=True, exist_ok=True)
            path.touch()
            if marker.endswith((DARWIN, "/bin/nix")):
                path.chmod(0o755)


class MiseDetectionTests(unittest.TestCase):
    def test_dotfiles_sync_selects_mise(self) -> None:
        for name, os_name, markers, use_mise in CASES:
            with self.subTest(host=name), TemporaryDirectory() as tmp:
                root = Path(tmp)
                make_markers(root, markers)
                with (
                    patch.dict(
                        os.environ, {"PATH": f"{root}{DEFAULT}/bin:/usr/bin:/bin"}
                    ),
                    patch(
                        "_dotfiles_sync.system.platform.system", return_value=os_name
                    ),
                    patch(
                        "_dotfiles_sync.system.Path",
                        side_effect=lambda p, root=root: root / p.lstrip("/"),
                    ),
                ):
                    system = detect_system()
                    self.assertEqual(system.has_nix, not use_mise)
                    self.assertEqual("mise" in active_scopes(system), use_mise)

    @unittest.skipUnless(ZSH, "requires zsh")
    def test_zsh_shims_and_activation_follow_host(self) -> None:
        assert ZSH is not None
        zsh = str(Path(ZSH).absolute())  # Resolve it before replacing PATH below.
        for name, os_name, markers, use_mise in CASES:
            with self.subTest(host=name), TemporaryDirectory() as tmp:
                root = Path(tmp)
                make_markers(root, markers)
                home = root / "home"
                shims = home / ".local/share/mise/shims"
                shims.mkdir(parents=True)
                local_bin = home / ".local/bin"
                local_bin.mkdir()
                mise = local_bin / "mise"
                mise.write_text('#!/bin/sh\nprintf "%s\\n" "mise_activated=1"\n')
                mise.chmod(0o755)
                # Redirect fixed system paths into the fixture without changing
                # the startup logic or depending on the machine running the test.
                zshenv = (REPO / "zsh/.zshenv").read_text()
                for path in (NIXOS, RUNTIME, PROFILE):
                    zshenv = zshenv.replace(path, f"{root}{path}")
                injected = f"{shims}:" if not use_mise else ""
                check = (
                    'print -rl -- "$path[@]"\n'
                    'print -r -- "activated-before=${mise_activated:-0}"\n'
                    'source "$1"\n'
                    'print -r -- "activated-after=${mise_activated:-0}"\n'
                )
                result = subprocess.run(
                    [
                        zsh,
                        "-f",
                        "-c",
                        'OSTYPE="$2"\n' + zshenv + check,
                        "test",
                        str(REPO / "zsh/.zsh/tools.zsh"),
                        os_name.lower(),
                    ],
                    env={
                        "HOME": str(home),
                        "PATH": f"{injected}{root}{DEFAULT}/bin:/usr/bin:/bin",
                    },
                    check=True,
                    capture_output=True,
                    text=True,
                )
                lines = result.stdout.splitlines()
                self.assertEqual(lines.count(str(shims)), int(use_mise))
                self.assertIn("activated-before=0", lines)
                self.assertIn(f"activated-after={int(use_mise)}", lines)
