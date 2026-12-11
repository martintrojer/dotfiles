"""Ensure ~/.grok/hooks/hooks.json includes the OSC 7577 resume bridge hook.

Temporary bridge until Grok Build ships native OSC 7577 support (it already
emits OSC 7501 natively). The hook itself lives in mu-crew/dotfiles
(`grok/osc7577`); remove this module once native support lands.

~/.grok/hooks/hooks.json is shared with other tools (mu, muzzle, museum), so it
is not linked. --check reports missing entries and --apply appends missing
matcher groups, leaving every other event and hook intact.
"""

from __future__ import annotations

import json
import logging
from pathlib import Path
from typing import Any, Final

from .config import lazy_header
from .pins import MU_CREW_DOTFILES_DEST

LOGGER: Final[logging.Logger] = logging.getLogger("dotfiles-sync")
ISSUE_ID: Final[str] = "osc7577-hooks"

GROK_HOOKS_PATH: Final[Path] = Path(".grok") / "hooks" / "hooks.json"
GROK_COMMAND: Final[str] = f"$HOME/{MU_CREW_DOTFILES_DEST}/grok/osc7577"

GROK_EVENTS: Final[tuple[str, ...]] = (
    "SessionStart",
    "UserPromptSubmit",
    "SessionEnd",
)


def _has_command(groups: list[Any], command: str) -> bool:
    for group in groups:
        if not isinstance(group, dict):
            continue
        hooks = group.get("hooks")
        if not isinstance(hooks, list):
            continue
        for entry in hooks:
            if isinstance(entry, dict) and entry.get("command") == command:
                return True
    return False


def _load(path: Path) -> dict[str, Any] | None:
    if not path.exists():
        return {"hooks": {}}
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        lazy_header(ISSUE_ID)()
        LOGGER.warning(f"UNREADABLE: {path}: {exc} (--ignore {ISSUE_ID})")
        return None
    if not isinstance(data, dict):
        lazy_header(ISSUE_ID)()
        LOGGER.warning(f"INVALID: {path} is not a JSON object (--ignore {ISSUE_ID})")
        return None
    hooks = data.get("hooks")
    if hooks is not None and not isinstance(hooks, dict):
        lazy_header(ISSUE_ID)()
        LOGGER.warning(
            f"INVALID: {path} 'hooks' is not a JSON object (--ignore {ISSUE_ID})"
        )
        return None
    return data


def _missing_events(data: dict[str, Any]) -> list[str]:
    hooks = data.get("hooks")
    if not isinstance(hooks, dict):
        return list(GROK_EVENTS)
    missing: list[str] = []
    for event in GROK_EVENTS:
        groups = hooks.get(event)
        if not isinstance(groups, list) or not _has_command(groups, GROK_COMMAND):
            missing.append(event)
    return missing


def check_osc7577_hooks(target: Path, *, verbose: bool, ignore: set[str]) -> bool:
    if ISSUE_ID in ignore:
        return False
    path = target / GROK_HOOKS_PATH
    data = _load(path)
    if data is None:
        return True
    missing = _missing_events(data)
    if missing:
        lazy_header(ISSUE_ID)()
        LOGGER.warning(
            f"DRIFT: {path} missing {GROK_COMMAND!r} in "
            f"{', '.join(missing)} (--ignore {ISSUE_ID})"
        )
        return True
    if verbose:
        LOGGER.debug(f"OK: {path} has {GROK_COMMAND!r}")
    return False


def apply_osc7577_hooks(target: Path, *, verbose: bool) -> None:
    path = target / GROK_HOOKS_PATH
    data = _load(path)
    if data is None:
        return
    missing = _missing_events(data)
    if not missing:
        if verbose:
            LOGGER.debug(f"OK: {path} already has {GROK_COMMAND!r}")
        return
    hooks = data.setdefault("hooks", {})
    if not isinstance(hooks, dict):
        return
    for event in missing:
        groups = hooks.get(event)
        if not isinstance(groups, list):
            groups = []
            hooks[event] = groups
        groups.append({"hooks": [{"type": "command", "command": GROK_COMMAND}]})
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(data, indent=2) + "\n", encoding="utf-8")
    LOGGER.info(f"Updated {path}: added {GROK_COMMAND!r} to {', '.join(missing)}")
