#!/usr/bin/env python3
"""Fetch upstream release metadata and write normalized Nix-friendly JSON manifests."""

from __future__ import annotations

import argparse
import json
import re
import urllib.request
from pathlib import Path

MANIFESTS_DIR = Path(__file__).resolve().parent.parent / "manifests"

REX_URL = "https://blob.superlogical.com/api/releases/rex/stable"
REX_ARCH_BY_SYSTEM = {
    "x86_64-linux": "amd64",
    "aarch64-linux": "arm64",
}

T3_SUMS_URL = "https://github.com/pingdotgg/t3code/releases/latest/download/SHA256SUMS"
T3_LINUX_YML_URL = (
    "https://github.com/pingdotgg/t3code/releases/latest/download/latest-linux.yml"
)
T3_TARGET_BY_SYSTEM = {
    "x86_64-linux": "linux-x64",
    "aarch64-linux": "linux-arm64",
    "aarch64-darwin": "darwin-arm64",
}


def fetch_text(url: str) -> str:
    with urllib.request.urlopen(url, timeout=30) as resp:
        return resp.read().decode("utf-8")


def write_manifest(path: Path, data: dict[str, object]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(data, indent="\t") + "\n", encoding="utf-8")


def bump_rex() -> None:
    raw = json.loads(fetch_text(REX_URL))
    version: str = raw["version"]
    by_filename = {a["filename"]: a for a in raw["artifacts"] if a.get("os") == "linux"}

    artifacts: dict[str, dict[str, str]] = {}
    for system, arch in REX_ARCH_BY_SYSTEM.items():
        filename = f"rex-linux-{arch}.tar.gz"
        entry = by_filename.get(filename)
        if entry is None:
            raise RuntimeError(f"rex: {filename} missing from manifest ({version})")
        artifacts[system] = {
            "url": entry["downloadUrl"],
            "sha256": entry["sha256"],
        }

    out = MANIFESTS_DIR / "rex.json"
    write_manifest(out, {"version": version, "artifacts": artifacts})
    print(f"updated {out.relative_to(MANIFESTS_DIR.parent.parent)} ({version})")


def bump_t3code() -> None:
    sums_text = fetch_text(T3_SUMS_URL)
    yml_text = fetch_text(T3_LINUX_YML_URL)

    cli: dict[str, dict[str, str]] = {}
    cli_versions: set[str] = set()
    for system, target in T3_TARGET_BY_SYSTEM.items():
        pattern = re.compile(
            rf"^([0-9a-f]{{64}})\s+\*?(t3-([0-9][^\s]*)-{re.escape(target)}\.tar\.gz)$",
            re.MULTILINE,
        )
        match = pattern.search(sums_text)
        if match is None:
            raise RuntimeError(f"t3code: no {target} entry in SHA256SUMS")
        sha256, filename, version = match.groups()
        cli_versions.add(version)
        cli[system] = {
            "filename": filename,
            "sha256": sha256,
        }

    if len(cli_versions) != 1:
        raise RuntimeError(
            f"t3code: inconsistent CLI versions in SHA256SUMS: {sorted(cli_versions)}"
        )
    cli_version = next(iter(cli_versions))

    yml_ver_match = re.search(
        r"^version:\s*'?([0-9][^\s'\"]+)'?\s*$", yml_text, re.MULTILINE
    )
    if yml_ver_match is None:
        raise RuntimeError("t3code: version not found in latest-linux.yml")
    desktop_version = yml_ver_match.group(1)

    if desktop_version != cli_version:
        raise RuntimeError(
            f"t3code: version mismatch between SHA256SUMS ({cli_version}) "
            f"and latest-linux.yml ({desktop_version})"
        )

    sha512_match = re.search(
        r"-\s+url:\s*T3-Code-x86_64\.AppImage\s*\n\s+sha512:\s*([A-Za-z0-9+/=]+)",
        yml_text,
    )
    if sha512_match is None:
        raise RuntimeError("t3code: AppImage sha512 not found in latest-linux.yml")

    desktop = {
        "x86_64-linux": {
            "filename": "T3-Code-x86_64.AppImage",
            "hash": f"sha512-{sha512_match.group(1)}",
        }
    }

    out = MANIFESTS_DIR / "t3code.json"
    write_manifest(out, {"version": cli_version, "cli": cli, "desktop": desktop})
    print(f"updated {out.relative_to(MANIFESTS_DIR.parent.parent)} ({cli_version})")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("target", choices=["rex", "t3code"])
    args = parser.parse_args()
    if args.target == "rex":
        bump_rex()
    else:
        bump_t3code()


if __name__ == "__main__":
    main()
