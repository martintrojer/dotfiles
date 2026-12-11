"""Merge repo-owned keys into ~/.grok/config.toml.

Grok writes model picks and other preferences into ~/.grok/config.toml, so
symlinking a tracked copy would churn or drop CLI-owned keys. This module
checks and deep-merges only the repo-owned keys, leaving every other table and
key intact.
"""

from __future__ import annotations

import json
import logging
import tomllib
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Final

from .config import lazy_header

LOGGER: Final[logging.Logger] = logging.getLogger("dotfiles-sync")


def _table_matches(current: Any, owned: dict[str, Any]) -> bool:
    if not isinstance(current, dict):
        return False
    for key, value in owned.items():
        if key not in current:
            return False
        if isinstance(value, dict):
            if not _table_matches(current[key], value):
                return False
        elif current[key] != value:
            return False
    return True


def _deep_merge(current: dict[str, Any], owned: dict[str, Any]) -> dict[str, Any]:
    merged = dict(current)
    for key, value in owned.items():
        if isinstance(value, dict) and isinstance(merged.get(key), dict):
            merged[key] = _deep_merge(merged[key], value)
        elif isinstance(value, dict):
            merged[key] = _deep_merge({}, value)
        else:
            merged[key] = value
    return merged


def _format_key(key: str) -> str:
    if key and all(c.isalnum() or c in "-_" for c in key):
        return key
    return json.dumps(key)


def _format_value(value: Any) -> str:
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, int | float):
        return str(value)
    if isinstance(value, str):
        return json.dumps(value)
    if isinstance(value, list):
        return "[" + ", ".join(_format_value(v) for v in value) + "]"
    if isinstance(value, dict):
        items = ", ".join(
            f"{_format_key(k)} = {_format_value(v)}" for k, v in value.items()
        )
        return "{" + items + "}"
    raise TypeError(f"Unsupported TOML value type: {type(value).__name__}")


def _dump_toml(data: dict[str, Any]) -> str:
    """Serialize a nested dict of TOML primitives/tables to canonical TOML."""
    lines: list[str] = []

    def emit_table(prefix: list[str], table: dict[str, Any]) -> None:
        scalars: list[tuple[str, Any]] = []
        subtables: list[tuple[str, dict[str, Any]]] = []
        array_tables: list[tuple[str, list[dict[str, Any]]]] = []
        for k, v in table.items():
            if isinstance(v, dict):
                subtables.append((k, v))
            elif isinstance(v, list) and v and all(isinstance(x, dict) for x in v):
                array_tables.append((k, v))
            else:
                scalars.append((k, v))

        if prefix and (scalars or (not subtables and not array_tables)):
            if lines:
                lines.append("")
            lines.append("[" + ".".join(_format_key(p) for p in prefix) + "]")
        for k, v in scalars:
            lines.append(f"{_format_key(k)} = {_format_value(v)}")
        for k, sub in subtables:
            emit_table([*prefix, k], sub)
        for k, items in array_tables:
            header = ".".join(_format_key(p) for p in [*prefix, k])
            for item in items:
                if lines:
                    lines.append("")
                lines.append(f"[[{header}]]")
                for ik, iv in item.items():
                    lines.append(f"{_format_key(ik)} = {_format_value(iv)}")

    emit_table([], data)
    return "\n".join(lines) + ("\n" if lines else "")


@dataclass(frozen=True)
class TomlKeys:
    """Repo-owned keys inside a TOML file the tool also writes."""

    issue_id: str
    path: Path
    owned: dict[str, Any]

    def _load(self, target: Path) -> dict[str, Any] | None:
        path = target / self.path
        if not path.exists():
            return {}
        try:
            data = tomllib.loads(path.read_text(encoding="utf-8"))
        except (OSError, tomllib.TOMLDecodeError) as exc:
            lazy_header(self.issue_id)()
            LOGGER.warning(f"UNREADABLE: {path}: {exc} (--ignore {self.issue_id})")
            return None
        return data

    def _drift(self, current: dict[str, Any]) -> list[str]:
        drift: list[str] = []
        for key, value in self.owned.items():
            if isinstance(value, dict):
                if not _table_matches(current.get(key), value):
                    drift.append(key)
            elif current.get(key) != value:
                drift.append(key)
        return drift

    def check(self, target: Path, *, verbose: bool, ignore: set[str]) -> bool:
        if self.issue_id in ignore:
            return False
        current = self._load(target)
        if current is None:
            return True
        path = target / self.path
        drift = self._drift(current)
        if drift:
            lazy_header(self.issue_id)()
            LOGGER.warning(
                f"DRIFT: {path} differs on {', '.join(drift)} "
                f"(--ignore {self.issue_id})"
            )
            return True
        if verbose:
            LOGGER.debug(f"OK: {path}")
        return False

    def apply(self, target: Path, *, verbose: bool) -> None:
        current = self._load(target)
        if current is None:
            return
        path = target / self.path
        drift = self._drift(current)
        if not drift:
            if verbose:
                LOGGER.debug(f"OK: {path} already matches")
            return
        merged = _deep_merge(current, self.owned)
        rendered = _dump_toml(merged)
        # Validate round-trip before touching the file.
        tomllib.loads(rendered)
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(rendered, encoding="utf-8")
        LOGGER.info(f"Updated {path}: {', '.join(drift)}")


# Owned keys in ~/.grok/config.toml (Grok keeps [models] and other preferences).
GROK_CONFIG: Final[TomlKeys] = TomlKeys(
    issue_id="grok-config",
    path=Path(".grok") / "config.toml",
    owned={
        # Unified Cursor route: model id "default" is the Auto router (not "auto").
        "models": {
            "default": "default",
        },
        # Channel table the vendor unified installer writes; without it,
        # `grok update` errors with "no custom channel with binary = agent-host".
        "cli": {
            "channel": "unified",
            "installer": "internal",
            "channels": {
                "unified": {
                    "binary": "agent-host",
                    "sources": [
                        {
                            "url": "https://x.ai/cli/unified",
                            "auth": "anonymous",
                        },
                        {
                            "url": "https://storage.googleapis.com/grok-build-public-artifacts/cli/unified",
                            "auth": "anonymous",
                        },
                    ],
                },
            },
        },
        "ui": {
            "theme": "terminal",
            "multiline_default": False,
            "page_flip_on_send": False,
            "permission_mode": "always-approve",
            "turn_token_count": True,
            "notifications": {
                "program_status": "on",
            },
        },
        "keys": {
            "vim": "all",
        },
        "paths": {
            "extra_rule_dirs": ["~/.pi/agent"],
        },
    },
)
