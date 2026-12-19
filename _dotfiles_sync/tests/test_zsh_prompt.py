"""Right-cluster RPROMPT: dirty-git and direnv/nix glyphs follow live state."""

from __future__ import annotations

import shutil
import subprocess
import tomllib
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory

REPO = Path(__file__).resolve().parents[2]
ZSH = shutil.which("zsh")
GIT = shutil.which("git")
DIRENV = shutil.which("direnv")
TOOLS = REPO / "zsh/.zsh/tools.zsh"
PALETTE = tomllib.loads((REPO / "docs/palette.toml").read_text())

# Must match docs/glyphs.toml [glyph].prompt_git_dirty (nf-fa pencil-square-o).
DIRTY_GLYPH = "\uf044"
# Must match docs/glyphs.toml [glyph].prompt_direnv (nf-fa snowflake-o).
DIRENV_GLYPH = "\uf2dc"
DIRENV_LOADED = f"%F{{{PALETTE['mocha']['sky']}}}" + DIRENV_GLYPH
DIRENV_UNLOADED = f"%F{{{PALETTE['mocha']['red']}}}" + DIRENV_GLYPH


def _rprompt(cwd: Path, extra_env: dict[str, str] | None = None) -> str:
    assert ZSH is not None
    # Hostname is always present, so a clean prompt still exits 0; treat only
    # crashes (non-0/1 or stderr) as failures.
    env = {
        "HOME": str(cwd),
        "PATH": "/run/current-system/sw/bin:/usr/bin:/bin",
        "TERM": "xterm-256color",
    }
    if extra_env:
        env.update(extra_env)
    result = subprocess.run(
        [
            ZSH,
            "-c",
            f'source "{TOOLS}" && cd -- "{cwd}" && _prompt_rprompt 0',
        ],
        check=False,
        capture_output=True,
        text=True,
        env=env,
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


@unittest.skipUnless(ZSH, "requires zsh")
class ZshPromptNixShellTests(unittest.TestCase):
    def test_unloaded_envrc_shows_red_glyph(self) -> None:
        """DIRENV_DIR without IN_NIX_SHELL: denied, blocked, or failed load."""
        with TemporaryDirectory() as tmp:
            out = _rprompt(
                Path(tmp),
                extra_env={"DIRENV_DIR": f"-{tmp}"},
            )
        self.assertIn(DIRENV_UNLOADED, out)
        self.assertNotIn(DIRENV_LOADED, out)

    def test_in_nix_shell_shows_sky_glyph(self) -> None:
        with TemporaryDirectory() as tmp:
            out = _rprompt(
                Path(tmp),
                extra_env={"IN_NIX_SHELL": "impure"},
            )
        self.assertIn(DIRENV_LOADED, out)
        self.assertNotIn(DIRENV_UNLOADED, out)

    def test_loaded_flake_prefers_sky_over_red(self) -> None:
        with TemporaryDirectory() as tmp:
            out = _rprompt(
                Path(tmp),
                extra_env={
                    "DIRENV_DIR": f"-{tmp}",
                    "IN_NIX_SHELL": "impure",
                },
            )
        self.assertIn(DIRENV_LOADED, out)
        self.assertNotIn(DIRENV_UNLOADED, out)

    def test_no_envrc_hides_glyph(self) -> None:
        with TemporaryDirectory() as tmp:
            out = _rprompt(Path(tmp))
        self.assertNotIn(DIRENV_GLYPH, out)

    @unittest.skipUnless(DIRENV, "requires direnv")
    def test_loaded_non_nix_envrc_shows_sky_glyph(self) -> None:
        with TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / ".envrc").write_text("export FOO=loaded\n")
            env = {
                "HOME": str(root),
                "PATH": "/run/current-system/sw/bin:/usr/bin:/bin",
                "TERM": "xterm-256color",
            }
            assert DIRENV is not None
            subprocess.run(
                [DIRENV, "allow"],
                cwd=root,
                check=True,
                capture_output=True,
                text=True,
                env=env,
            )
            assert ZSH is not None
            result = subprocess.run(
                [
                    ZSH,
                    "-c",
                    (
                        f'source "{TOOLS}" && cd -- "{root}" && '
                        'eval "$(direnv export zsh)" && _prompt_rprompt 0'
                    ),
                ],
                check=False,
                capture_output=True,
                text=True,
                env=env,
            )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn(DIRENV_LOADED, result.stdout)
        self.assertNotIn(DIRENV_UNLOADED, result.stdout)
