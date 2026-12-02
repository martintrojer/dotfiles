from __future__ import annotations

import logging
from pathlib import Path
from typing import Final

from .config import REPO_ROOT
from .model import PackageScope, PackageSpec

LOGGER: Final[logging.Logger] = logging.getLogger("dotfiles-sync")

# (scope, parent_dir, package_names)
PACKAGE_GROUPS: Final[tuple[tuple[PackageScope, Path, tuple[str, ...]], ...]] = (
    (
        "common",
        REPO_ROOT,
        (
            "bat",
            "btop",
            "cursor",
            "debrief",
            "eza",
            "gdu",
            "ghostty",
            "git",
            "jj",
            "local-bin",
            "mise",
            "murmur",
            "muster",
            "muzzle",
            "nvim",
            "pi",
            "ramble",
            "skills",
            "ssh",
            "tmux",
            "vale",
            "yazi",
            "zsh",
        ),
    ),
    (
        "darwin",
        REPO_ROOT,
        (
            "ghostty-macos",
            "hammerspoon",
            "homebrew",
            "mise-macos",
            "rex",
        ),
    ),
    (
        "linux",
        REPO_ROOT,
        (
            "cliphist",
            "fuzzel",
            "ghostty-linux",
            "kanshi",
            "mise-linux",
            "mako",
            "sway",
            "swayward",
            "swaylock",
            "swaywardlock",
            "thunar",
            "waybar",
            "xdg",
        ),
    ),
    # Gaming layer: opt-out module for the main Linux gaming rig. Active by
    # default on Linux, suppressed with `--skip-gaming` on hosts that want a
    # pure Sway baseline. The single "home" stow package holds gaming helpers
    # (`optirun`, `optiscaler-sync`); `gaming/data/` and `gaming/tests/` sit
    # alongside it.
    (
        "gaming",
        REPO_ROOT / "gaming",
        ("home",),
    ),
)

# Top-level directories that exist on disk but are not stow packages and should
# not trip the package-coverage check. Dot-prefixed dirs are auto-skipped, so
# .git/.jj/.ruff_cache/.vecgrep don't need to be listed here.
IGNORED_TOPLEVEL_DIRS: Final[set[str]] = {
    "__pycache__",
    "_dotfiles_sync",
    "docs",  # cross-cutting documentation hosted at repo root
    "gaming",  # contains its own `home` stow package, data, and tests
    "guides",  # interactive learning guides, rendered by guides/build.py
    "nixos",  # NixOS flake + modules (OS layer, not stowed into $HOME)
    "node_modules",  # local npm scratch; never a stow package
    "npm",  # shared global npm manifest (npm/globals.txt)
}

# Package-relative dirs whose children link as opaque directory symlinks
# instead of per-leaf. See PackageSpec.bundle_dirs.
BUNDLE_DIRS: Final[dict[str, tuple[Path, ...]]] = {
    # Each skill must land as one directory symlink so its vendored
    # README/LICENSE ride along past the ignore rules.
    "skills": (Path(".agents") / "skills",),
}


def build_specs() -> dict[str, PackageSpec]:
    return {
        name: PackageSpec(
            name=name,
            parent_dir=parent_dir,
            scope=scope,
            bundle_dirs=BUNDLE_DIRS.get(name, ()),
        )
        for scope, parent_dir, names in PACKAGE_GROUPS
        for name in names
    }


def resolve_requested_packages(
    specs: dict[str, PackageSpec],
    requested: tuple[str, ...],
    scopes: set[PackageScope],
) -> set[str]:
    if not requested:
        return {name for name, spec in specs.items() if spec.scope in scopes}

    unknown = sorted({name for name in requested if name not in specs})
    if unknown:
        available = ", ".join(sorted(specs))
        LOGGER.error(f"Unknown package(s): {', '.join(unknown)}")
        LOGGER.error(f"Available packages: {available}")
        raise SystemExit(2)

    unsupported = sorted(
        {name for name in requested if specs[name].scope not in scopes}
    )
    if unsupported:
        details = ", ".join(f"{name}[{specs[name].scope}]" for name in unsupported)
        LOGGER.error(f"Requested package(s) are not active on this machine: {details}")
        raise SystemExit(2)

    return set(requested)


def group_active_packages(
    specs: dict[str, PackageSpec], active_names: set[str]
) -> dict[PackageScope, list[str]]:
    """Group active packages by scope, purely for reporting.

    Link mode is now a per-package property the planner reads directly, so it
    no longer has to split the grouping the way stow's per-invocation --fold
    flag did.
    """
    groups: dict[PackageScope, list[str]] = {}
    for name in sorted(active_names):
        groups.setdefault(specs[name].scope, []).append(name)
    return groups
