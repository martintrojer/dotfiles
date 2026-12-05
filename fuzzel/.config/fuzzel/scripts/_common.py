#!/usr/bin/env python3
"""Shared helpers for fuzzel-based scripts.

Colocated with the executables on purpose: sway invokes them directly,
and Python's ``sys.path[0]`` makes ``from _common import ...`` resolve
without any PYTHONPATH plumbing. Leading underscore marks it as the
library file in this directory (don't ``exec _common``).
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
from collections.abc import Callable, Iterable, Sequence
from pathlib import Path


class ScriptError(RuntimeError):
    """Raised for expected user-facing script errors."""


def cli_main(name: str, main_fn: Callable[[], int]) -> None:
    """Standard entrypoint wrapper for fuzzel scripts.

    Catches ``ScriptError``, prints ``name: message`` to stderr, exits 1.
    Anything else propagates so unexpected bugs aren't hidden behind a
    user-facing error message.
    """
    try:
        rc = main_fn()
    except ScriptError as exc:
        print(f"{name}: {exc}", file=sys.stderr)
        raise SystemExit(1) from None
    raise SystemExit(rc)


def command_exists(name: str) -> bool:
    return shutil.which(name) is not None


def notify(title: str, message: str) -> None:
    if command_exists("notify-send"):
        subprocess.run(["notify-send", title, message], check=False)


def run(
    cmd: Sequence[str],
    *,
    input_text: str | None = None,
    check: bool = True,
    capture_output: bool = True,
) -> subprocess.CompletedProcess[str]:
    """Run ``cmd``; a missing binary yields rc 127 rather than a traceback.

    Desktop scripts are launched by sway/fuzzel with no terminal attached, so
    an unhandled ``FileNotFoundError`` is invisible to the user. Report it the
    way a shell does instead, and let the caller decide.
    """
    try:
        return subprocess.run(
            list(cmd),
            input=input_text,
            capture_output=capture_output,
            text=True,
            check=check,
        )
    except FileNotFoundError:
        return subprocess.CompletedProcess(
            list(cmd), 127, "", f"command not found: {cmd[0]}"
        )


def run_bytes(
    cmd: Sequence[str],
    *,
    input_bytes: bytes,
    check: bool = True,
    capture_output: bool = True,
) -> subprocess.CompletedProcess[bytes]:
    """Like ``run``, but stdin/stdout are bytes (cliphist image payloads)."""
    try:
        return subprocess.run(
            list(cmd),
            input=input_bytes,
            capture_output=capture_output,
            text=False,
            check=check,
        )
    except FileNotFoundError:
        return subprocess.CompletedProcess(
            list(cmd), 127, b"", f"command not found: {cmd[0]}".encode()
        )


def _dmenu_cmd(
    *,
    prompt: str,
    width: int,
    lines: int | None,
    cache: str | None,
    hide_before_typing: bool,
) -> list[str]:
    cmd = ["fuzzel", "--dmenu", "--prompt", prompt, "--width", str(width)]
    if hide_before_typing:
        cmd.append("--hide-before-typing")
    if lines is not None:
        cmd.extend(["--lines", str(lines)])
    if cache:
        cmd.extend(["--cache", cache])
    return cmd


def fuzzel_dmenu(
    *,
    prompt: str,
    width: int,
    lines: int | None = None,
    cache: str | None = None,
    options: Iterable[str] | None = None,
    input_text: str | None = None,
    hide_before_typing: bool = False,
) -> str:
    cmd = _dmenu_cmd(
        prompt=prompt,
        width=width,
        lines=lines,
        cache=cache,
        hide_before_typing=hide_before_typing,
    )
    payload = "\n".join(options) if options is not None else input_text or ""

    result = run(cmd, input_text=payload, check=False)
    if result.returncode != 0:
        return ""
    return result.stdout.strip()


def fuzzel_dmenu_index(
    *,
    prompt: str,
    width: int,
    options: Sequence[str],
    lines: int | None = None,
    cache: str | None = None,
    hide_before_typing: bool = False,
) -> int | None:
    """Like :func:`fuzzel_dmenu` but returns the selected *row index*.

    Uses fuzzel's own ``--index``, so a row is identified by position rather
    than by its display string. Duplicate labels therefore stay distinct, and
    callers no longer need markers or whitespace tricks to keep a reverse
    lookup honest.

    Returns ``None`` when the user cancelled (Escape / focus loss), ``-1``
    when the user hit Enter on free text that matched no row (fuzzel prints
    ``-1`` for that), otherwise the 0-based index into ``options``.
    """
    cmd = _dmenu_cmd(
        prompt=prompt,
        width=width,
        lines=lines,
        cache=cache,
        hide_before_typing=hide_before_typing,
    )
    cmd.append("--index")

    result = run(cmd, input_text="\n".join(options), check=False)
    if result.returncode != 0:
        return None
    try:
        idx = int(result.stdout.strip())
    except ValueError:
        return None
    if idx < 0 or idx >= len(options):
        return -1
    return idx


def require_commands(commands: Sequence[str]) -> None:
    missing = [name for name in commands if not command_exists(name)]
    if missing:
        raise ScriptError(f"Missing required command(s): {', '.join(missing)}")


def list_sway_windows(*, strict: bool = False) -> list[dict]:
    """Return a flat list of sway windows extracted from ``swaymsg -t get_tree``.

    Each entry has ``id`` (sway con id), ``app_id`` (Wayland app_id, falling
    back to X11 ``window_properties.class``), ``title`` (window name), and
    ``focused`` (whether the window currently has keyboard focus).

    Returns an empty list if swaymsg fails or the tree cannot be parsed; let
    callers decide how to surface that to the user (notify, ScriptError, etc.).
    With ``strict=True`` that failure raises ``ScriptError`` instead, for
    callers that must not confuse "could not ask sway" with "no such window".
    """
    tree = _get_sway_tree()
    if tree is None:
        if strict:
            raise ScriptError("sway IPC unavailable (swaymsg -t get_tree failed)")
        return []
    return _collect_dfs(tree)


def _get_sway_tree() -> dict | None:
    """Run ``swaymsg -t get_tree`` and return the parsed root, or ``None``."""
    result = run(["swaymsg", "-t", "get_tree"], check=False)
    if result.returncode != 0:
        return None
    try:
        tree = json.loads(result.stdout)
    except json.JSONDecodeError:
        return None
    return tree if isinstance(tree, dict) else None


def _is_window(node: dict) -> bool:
    return node.get("type") in {"con", "floating_con"} and node.get("pid") is not None


def _window_dict(node: dict) -> dict:
    props = node.get("window_properties") or {}
    return {
        "id": node.get("id"),
        "app_id": node.get("app_id") or props.get("class") or "",
        "title": node.get("name") or "",
        "focused": bool(node.get("focused")),
    }


def _collect_dfs(node: dict) -> list[dict]:
    """Walk the tree depth-first and return windows in tree order."""
    out: list[dict] = []
    if _is_window(node):
        out.append(_window_dict(node))
    for child in (*node.get("nodes", []), *node.get("floating_nodes", [])):
        if isinstance(child, dict):
            out.extend(_collect_dfs(child))
    return out


def caffeinate_flag() -> Path:
    """Path to the caffeinate flag; its presence means "skip idle suspend".

    In ``$XDG_RUNTIME_DIR`` rather than ``$XDG_STATE_HOME`` on purpose: that
    is a mode=700 tmpfs logind destroys when the user's last session ends, so
    reboot, crash, and logout all clear the flag with no cleanup code and no
    way for a stale flag to leave suspend disabled. Kept in sync by hand with
    ``sway/.config/sway/scripts/session-swayidle`` (which reads it in shell)
    and ``waybar/.config/waybar/scripts/caffeinate`` (which owns toggle +
    render) -- three packages, one path, and no importable helper between them
    (see docs/DECISIONS.md, "A shared pylib/ helper module").
    """
    runtime = os.environ.get("XDG_RUNTIME_DIR") or f"/run/user/{os.getuid()}"
    return Path(runtime) / "caffeinate"


def caffeinated() -> bool:
    return caffeinate_flag().exists()


def picker_cache_path(name: str) -> str:
    cache_home = Path(os.environ.get("XDG_CACHE_HOME") or Path.home() / ".cache")
    fuzzel_cache = cache_home / "fuzzel"
    if fuzzel_cache.exists() and not fuzzel_cache.is_dir():
        # Some setups use ~/.cache/fuzzel as a file; keep picker caches separate.
        cache_dir = cache_home / "fuzzel-pickers"
    else:
        cache_dir = fuzzel_cache / "pickers"
    try:
        cache_dir.mkdir(parents=True, exist_ok=True)
        return str(cache_dir / f"{name}.cache")
    except OSError:
        # Fallback for restricted environments.
        tmp_dir = Path(tempfile.gettempdir()) / "fuzzel-pickers"
        try:
            tmp_dir.mkdir(parents=True, exist_ok=True)
            return str(tmp_dir / f"{name}.cache")
        except OSError:
            # Last resort: disable cache for this run.
            return "/dev/null"
