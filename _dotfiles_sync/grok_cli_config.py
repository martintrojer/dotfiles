"""Keep Grok Build agent settings this repo cares about in ~/.cursor/cli-config.json.

Grok Build's agent host still reads Cursor's cli-config path for approval mode
and commit/PR attribution. The file is not linked: the CLI writes auth, model
choice, and caches into it, so a tracked copy would churn and would commit
account data. This repo owns only the keys in GROK_CLI_CONFIG. --check reports
drift, --apply merges them in, and every other key stays the CLI's.
"""

from __future__ import annotations

from pathlib import Path
from typing import Final

from .json_keys import JsonKeys

ISSUE_ID: Final[str] = "grok-cli-config"
SETTINGS_PATH: Final[Path] = Path(".cursor") / "cli-config.json"

# "unrestricted" is Run Everything (--force / --yolo): auto-approve tool calls.
# attribution off: stop Co-authored-by / agent PR attribution injection.
GROK_CLI_CONFIG: Final[dict[str, object]] = {
    "approvalMode": "unrestricted",
    "attribution": {
        "attributeCommitsToAgent": False,
        "attributePRsToAgent": False,
    },
}

_FILE: Final[JsonKeys] = JsonKeys(
    issue_id=ISSUE_ID,
    path=SETTINGS_PATH,
    owned=GROK_CLI_CONFIG,
    trailing_newline=True,
)

check_grok_cli_config = _FILE.check
apply_grok_cli_config = _FILE.apply
