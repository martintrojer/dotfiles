from __future__ import annotations

import argparse
import logging
import shutil
import subprocess
import sys
from pathlib import Path
from typing import Final

from .config import REPO_ROOT, lazy_header

LOGGER: Final[logging.Logger] = logging.getLogger("dotfiles-sync")
NPM_GLOBALS_MANIFEST: Final[Path] = REPO_ROOT / "npm" / "globals.txt"


def package_name(spec: str) -> str:
    """Return the package name from an npm spec (stripping optional @version)."""
    if spec.startswith("@"):
        # Scoped package: @scope/name or @scope/name@version
        slash = spec.find("/")
        if slash == -1:
            return spec
        at = spec.find("@", slash + 1)
        return spec if at == -1 else spec[:at]
    at = spec.find("@")
    return spec if at == -1 else spec[:at]


def parse_npm_globals(manifest: Path = NPM_GLOBALS_MANIFEST) -> list[str]:
    """Parse npm/globals.txt into ordered package specs (ignoring blanks/comments)."""
    if not manifest.is_file():
        return []
    specs: list[str] = []
    for raw_line in manifest.read_text(encoding="utf-8").splitlines():
        line = raw_line.split("#", 1)[0].strip()
        if line:
            specs.append(line)
    return specs


def installed_npm_globals(prefix: Path) -> set[str]:
    """Inspect `<prefix>/lib/node_modules` directly (fast, offline, hermetic)."""
    root = prefix / "lib" / "node_modules"
    if not root.is_dir():
        return set()
    installed: set[str] = set()
    for entry in root.iterdir():
        if entry.name.startswith("."):
            continue
        if entry.name.startswith("@") and entry.is_dir():
            for scoped in entry.iterdir():
                if (scoped / "package.json").is_file():
                    installed.add(f"{entry.name}/{scoped.name}")
        elif (entry / "package.json").is_file():
            installed.add(entry.name)
    return installed


def check_npm_globals(
    target: Path,
    *,
    verbose: bool,
    ignore: set[str],
    manifest: Path = NPM_GLOBALS_MANIFEST,
    has_npm: bool | None = None,
) -> bool:
    """Check that every package in npm/globals.txt is installed under `<target>/.local`."""
    specs = parse_npm_globals(manifest)
    if not specs:
        return False
    if has_npm is None:
        has_npm = shutil.which("npm") is not None
    if not has_npm:
        return False

    prefix = target / ".local"
    installed = installed_npm_globals(prefix)
    print_header = lazy_header("npm-globals")
    wanted_names = {package_name(spec) for spec in specs}
    found_issue = False

    for spec in specs:
        name = package_name(spec)
        issue_id = f"npm-global:{name}"
        if issue_id in ignore:
            continue
        if name not in installed:
            print_header()
            LOGGER.warning(
                f"MISSING: {spec} (run 'make npm-sync'; --ignore {issue_id})"
            )
            found_issue = True
        elif verbose:
            LOGGER.debug(f"OK: {name}")

    if verbose:
        for extra in sorted(installed - wanted_names):
            LOGGER.debug(f"EXTRA (not in npm/globals.txt): {extra}")

    return found_issue


def apply_npm_globals(
    target: Path,
    *,
    verbose: bool,
    manifest: Path = NPM_GLOBALS_MANIFEST,
) -> None:
    """Install any missing packages from npm/globals.txt into `<target>/.local`."""
    specs = parse_npm_globals(manifest)
    if not specs or shutil.which("npm") is None:
        return
    prefix = target / ".local"
    installed = installed_npm_globals(prefix)
    missing = [s for s in specs if package_name(s) not in installed]
    if not missing:
        if verbose:
            LOGGER.debug(f"OK: all {len(specs)} global npm packages already installed")
        return
    print(f"Installing {len(missing)} missing global npm package(s) into {prefix}...")
    proc = subprocess.run(
        ["npm", "install", "-g", "--prefix", str(prefix), *missing],
        check=False,
    )
    if proc.returncode != 0:
        LOGGER.warning(
            f"npm install -g exited with status {proc.returncode}; see check output below."
        )


def sync_npm_globals(
    *,
    prefix: Path,
    manifest: Path = NPM_GLOBALS_MANIFEST,
    update: bool = False,
    prune: bool = False,
) -> int:
    """Install missing (or all, with --update) packages from npm/globals.txt."""
    specs = parse_npm_globals(manifest)
    if not specs:
        print(f"No packages listed in {manifest}.")
        return 0
    if shutil.which("npm") is None:
        print("ERROR: npm not found on PATH.", file=sys.stderr)
        return 1

    installed = installed_npm_globals(prefix)
    wanted_names = {package_name(spec) for spec in specs}
    to_install = (
        specs if update else [s for s in specs if package_name(s) not in installed]
    )
    extras = sorted(installed - wanted_names)

    if to_install:
        verb = "Updating" if update else "Installing"
        print(f"{verb} {len(to_install)} global npm package(s) into {prefix}...")
        proc = subprocess.run(
            ["npm", "install", "-g", "--prefix", str(prefix), *to_install],
            check=False,
        )
        if proc.returncode != 0:
            return proc.returncode
    else:
        print(f"All {len(specs)} global npm packages already installed in {prefix}.")

    if extras:
        if prune:
            print(f"Pruning {len(extras)} extra package(s): {', '.join(extras)}")
            proc = subprocess.run(
                ["npm", "uninstall", "-g", "--prefix", str(prefix), *extras],
                check=False,
            )
            if proc.returncode != 0:
                return proc.returncode
        else:
            print(f"Extra global packages not in {manifest.name}: {', '.join(extras)}")

    return 0


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Sync global npm packages from npm/globals.txt into ~/.local."
    )
    parser.add_argument(
        "--update",
        action="store_true",
        help="Reinstall/update every package in npm/globals.txt, not just missing ones.",
    )
    parser.add_argument(
        "--prune",
        action="store_true",
        help="Uninstall global packages not listed in npm/globals.txt.",
    )
    parser.add_argument(
        "--prefix",
        default=str(Path.home() / ".local"),
        help="npm global prefix (default: %(default)s).",
    )
    args = parser.parse_args(argv)
    return sync_npm_globals(
        prefix=Path(args.prefix).expanduser(),
        update=args.update,
        prune=args.prune,
    )


if __name__ == "__main__":
    raise SystemExit(main())
