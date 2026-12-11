"""Right-cluster RPROMPT: dirty-git glyph only when the work tree is dirty."""

from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory

REPO = Path(__file__).resolve().parents[2]
ZSH = shutil.which("zsh")
GIT = shutil.which("git")
TOOLS = REPO / "zsh/.zsh/tools.zsh"

# Must match docs/glyphs.toml [glyph].prompt_git_dirty (nf-fa pencil-square-o).
DIRTY_GLYPH = "\uf044"


def _rprompt(cwd: Path) -> str:
    assert ZSH is not None
    # Empty right cluster ends with a failed `(( ${#parts[@]} ))`, so exit 1
    # is the clean/no-marker case — only treat crashes as failures.
    result = subprocess.run(
        [
            ZSH,
            "-c",
            f'source "{TOOLS}" && cd -- "{cwd}" && _prompt_rprompt 0',
        ],
        check=False,
        capture_output=True,
        text=True,
        env={
            "HOME": str(cwd),
            "PATH": "/run/current-system/sw/bin:/usr/bin:/bin",
            "TERM": "xterm-256color",
        },
    )
    if result.returncode not in (0, 1) or result.stderr.strip():
        raise AssertionError(
            f"_prompt_rprompt failed ({result.returncode}): {result.stderr!r}"
        )
    return result.stdout


def _git(cwd: Path, *args: str) -> None:
    assert GIT is not None
    subprocess.run(
        [GIT, "-C", str(cwd), *args],
        check=True,
        capture_output=True,
        text=True,
    )


def _init_repo(root: Path) -> None:
    _git(root, "init")
    _git(root, "config", "user.email", "t@example.com")
    _git(root, "config", "user.name", "t")
    (root / "f").write_text("a\n")
    _git(root, "add", "f")
    _git(root, "commit", "-m", "init")


@unittest.skipUnless(ZSH, "requires zsh")
@unittest.skipUnless(GIT, "requires git")
class ZshPromptDirtyGitTests(unittest.TestCase):
    def test_unstaged_change_shows_glyph(self) -> None:
        with TemporaryDirectory() as tmp:
            root = Path(tmp)
            _init_repo(root)
            (root / "f").write_text("dirty\n")
            out = _rprompt(root)
        self.assertIn(DIRTY_GLYPH, out)

    def test_staged_change_shows_glyph(self) -> None:
        with TemporaryDirectory() as tmp:
            root = Path(tmp)
            _init_repo(root)
            (root / "f").write_text("staged\n")
            _git(root, "add", "f")
            out = _rprompt(root)
        self.assertIn(DIRTY_GLYPH, out)

    def test_clean_work_tree_hides_glyph(self) -> None:
        with TemporaryDirectory() as tmp:
            root = Path(tmp)
            _init_repo(root)
            out = _rprompt(root)
        self.assertNotIn(DIRTY_GLYPH, out)

    def test_untracked_only_hides_glyph(self) -> None:
        """Tracked-only check (Pure fast path): untracked files are ignored."""
        with TemporaryDirectory() as tmp:
            root = Path(tmp)
            _init_repo(root)
            (root / "u").write_text("untracked\n")
            out = _rprompt(root)
        self.assertNotIn(DIRTY_GLYPH, out)

    def test_non_git_directory_hides_glyph(self) -> None:
        with TemporaryDirectory() as tmp:
            out = _rprompt(Path(tmp))
        self.assertNotIn(DIRTY_GLYPH, out)

    def test_right_cluster_order_error_then_dirty(self) -> None:
        """Closer to the prompt: last-command error, then dirty-git."""
        with TemporaryDirectory() as tmp:
            root = Path(tmp)
            _init_repo(root)
            (root / "f").write_text("dirty\n")
            assert ZSH is not None
            result = subprocess.run(
                [
                    ZSH,
                    "-c",
                    f'source "{TOOLS}" && cd -- "{root}" && _prompt_rprompt 1',
                ],
                check=False,
                capture_output=True,
                text=True,
                env={
                    "HOME": str(root),
                    "PATH": "/run/current-system/sw/bin:/usr/bin:/bin",
                    "TERM": "xterm-256color",
                },
            )
        out = result.stdout
        error = "\uf057"  # prompt_error / fa-times-circle
        self.assertLess(out.index(error), out.index(DIRTY_GLYPH))
