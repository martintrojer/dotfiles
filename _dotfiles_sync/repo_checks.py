from __future__ import annotations

import logging
import os
import subprocess
from pathlib import Path

from .config import REPO_ROOT, REPO_WALK_SKIP_DIRS, lazy_header
from .inventory import IGNORED_TOPLEVEL_DIRS
from .model import PackageSpec

LOGGER = logging.getLogger("dotfiles-sync")


def check_package_coverage(specs: dict[str, PackageSpec], *, ignore: set[str]) -> bool:
    expected = set(specs) | IGNORED_TOPLEVEL_DIRS
    print_header = lazy_header("package-coverage")
    found_issue = False
    for child in sorted(REPO_ROOT.iterdir(), key=lambda path: path.name):
        if not child.is_dir() or child.name.startswith("."):
            continue
        if child.name not in expected:
            issue_id = f"unclassified:{child.name}"
            if issue_id in ignore:
                continue
            print_header()
            found_issue = True
            LOGGER.warning(f"UNCLASSIFIED: {child.name}  (--ignore {issue_id})")
    return found_issue


def repo_rel(path: Path) -> str:
    return path.relative_to(REPO_ROOT).as_posix()


def _git_tracked_or_committable() -> list[Path] | None:
    """Repo files git would let you commit today, or None if git can't say.

    ``--cached --others --exclude-standard`` is "tracked, plus untracked but
    not ignored" -- precisely the set the private-env scan cares about. A
    gitignored file was never committable, so flagging it only costs an
    ``--ignore`` entry that never expires.
    """
    result = subprocess.run(
        ["git", "ls-files", "-z", "--cached", "--others", "--exclude-standard"],
        cwd=REPO_ROOT,
        capture_output=True,
        text=True,
        check=False,
    )
    if result.returncode != 0:
        return None
    return [REPO_ROOT / rel for rel in result.stdout.split("\0") if rel and rel.strip()]


def iter_repo_files() -> list[Path]:
    from_git = _git_tracked_or_committable()
    if from_git is not None:
        # git lists deleted-but-staged paths and symlinks too; keep the walk's
        # contract of "real files present on disk".
        return [path for path in from_git if path.is_file() and not path.is_symlink()]
    # No usable git (e.g. a bare jj workspace): fall back to walking the tree
    # with the hand-maintained skip list.
    files: list[Path] = []
    for root, dirnames, filenames in os.walk(REPO_ROOT):
        root_path = Path(root)
        dirnames[:] = [
            dirname
            for dirname in dirnames
            if dirname not in REPO_WALK_SKIP_DIRS
            and f"{repo_rel(root_path / dirname)}" not in REPO_WALK_SKIP_DIRS
        ]
        for filename in filenames:
            path = root_path / filename
            if path.is_symlink():
                continue
            files.append(path)
    return files
