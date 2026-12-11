from __future__ import annotations

import logging
import subprocess
from collections.abc import Callable
from pathlib import Path

from .config import lazy_header
from .pins import (
    MU_CREW_DOTFILES,
    MU_CREW_DOTFILES_DEST,
    TPM,
    TPM_DEST,
    ZSH_PLUGINS,
    ZSH_PLUGINS_DEST,
)

LOGGER = logging.getLogger("dotfiles-sync")


# Shared by zsh plugin pinning and TPM pinning.
def _pinned_clone_head(dest: Path) -> str | None:
    """Return the resolved object SHA at HEAD, or None if not a git repo."""
    result = subprocess.run(
        ["git", "-C", str(dest), "rev-parse", "--verify", "HEAD"],
        capture_output=True,
        text=True,
        check=False,
    )
    if result.returncode != 0:
        return None
    return result.stdout.strip()


def _pinned_clone_resolve(dest: Path, ref: str) -> str | None:
    """Resolve the SHA of a ref inside an existing clone, or None if missing."""
    result = subprocess.run(
        ["git", "-C", str(dest), "rev-parse", "--verify", f"{ref}^{{commit}}"],
        capture_output=True,
        text=True,
        check=False,
    )
    if result.returncode != 0:
        return None
    return result.stdout.strip()


def _apply_pinned_clone(
    *,
    name: str,
    url: str,
    ref: str,
    dest: Path,
    verbose: bool,
    print_header: Callable[[], None],
) -> None:
    if (dest.exists() or dest.is_symlink()) and not dest.is_dir():
        print_header()
        LOGGER.warning(f"BLOCKED: {dest} exists and is not a directory; leaving alone")
        return

    try:
        if not dest.exists():
            print_header()
            LOGGER.warning(f"CLONING: {name} @ {ref}")
            subprocess.run(["git", "clone", "--quiet", url, str(dest)], check=True)
        else:
            current_sha = _pinned_clone_head(dest)
            if current_sha is None:
                print_header()
                LOGGER.warning(
                    f"BLOCKED: {dest} exists but is not a git checkout; leaving alone"
                )
                return
            target_sha = _pinned_clone_resolve(dest, ref)
            if target_sha is None:
                print_header()
                LOGGER.warning(f"FETCHING: {name} (ref {ref} not in clone)")
                subprocess.run(
                    ["git", "-C", str(dest), "fetch", "--tags", "--quiet"],
                    check=True,
                )
                target_sha = _pinned_clone_resolve(dest, ref)
            if target_sha is not None and current_sha == target_sha:
                if verbose:
                    LOGGER.debug(f"OK: {name} @ {ref} ({target_sha[:12]})")
                return

        subprocess.run(["git", "-C", str(dest), "checkout", "--quiet", ref], check=True)
    except subprocess.CalledProcessError as exc:
        print_header()
        LOGGER.warning(f"FAILED: {name} @ {ref} (git exited {exc.returncode})")
        return

    sha = _pinned_clone_head(dest) or "unknown"
    print_header()
    LOGGER.warning(f"PINNED: {name} @ {ref} ({sha[:12]})")


def apply_zsh_plugins(target: Path, *, verbose: bool) -> None:
    """Clone or update zsh plugins listed in ZSH_PLUGINS to the pinned refs."""
    plugins_dir = target / ZSH_PLUGINS_DEST
    plugins_dir.mkdir(parents=True, exist_ok=True)
    print_header = lazy_header("zsh-plugins")

    for name, url, ref in ZSH_PLUGINS:
        _apply_pinned_clone(
            name=name,
            url=url,
            ref=ref,
            dest=plugins_dir / name,
            verbose=verbose,
            print_header=print_header,
        )


def apply_tmux_tpm(target: Path, *, verbose: bool) -> None:
    """Clone or fast-forward TPM to its pinned ref under ~/.tmux/plugins/tpm."""
    name, url, ref = TPM
    dest = target / TPM_DEST
    dest.parent.mkdir(parents=True, exist_ok=True)
    print_header = lazy_header("tmux-tpm")

    _apply_pinned_clone(
        name=name,
        url=url,
        ref=ref,
        dest=dest,
        verbose=verbose,
        print_header=print_header,
    )


def apply_mu_crew_dotfiles(target: Path, *, verbose: bool) -> None:
    """Clone or move mu-crew/dotfiles to its pinned ref; .tmux.conf sources it."""
    name, url, ref = MU_CREW_DOTFILES
    dest = target / MU_CREW_DOTFILES_DEST
    dest.parent.mkdir(parents=True, exist_ok=True)
    _apply_pinned_clone(
        name=name,
        url=url,
        ref=ref,
        dest=dest,
        verbose=verbose,
        print_header=lazy_header("mu-crew-dotfiles"),
    )
