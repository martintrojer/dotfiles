#!/usr/bin/env python3
"""Render theme regions across the dotfiles repo from `docs/palette.toml`.

Each consumer config file (sway, waybar, tmux, fuzzel, mako,
swaylock, btop, eza, zsh, plus a handful of Python helpers) carries
a marker pair around the section that needs theme hex values:

    # THEME BEGIN: <name>
    ...marked region...
    # THEME END: <name>

The comment syntax of each marker line is the file's own comment
syntax. The `<name>` is opaque to the file but tells the renderer
which template under `_dotfiles_sync/themes/<name>.tmpl` to render.
Templates are plain text with ``{{mocha.<colorname>}}`` placeholders.

Run modes:
    --check   Print drift; exit 1 if any file is out of sync.
    --write   Rewrite drifting regions in place. Default.

The repo Makefile wires this up as `make theme` (write) and
`make check-theme` (check). Per `AGENTS.md`, this lives under
`_dotfiles_sync/` because it's repo control plane, not user-facing.

Why not import the rendered values at runtime instead of materializing
them into each config? Because the apps that read these files
(swaybg, fuzzel, mako, btop, zsh, …) don't speak Python and can't
indirect through `docs/palette.toml`. Materializing keeps the apps
oblivious; the indirection is purely an authoring convenience.
"""

from __future__ import annotations

import argparse
import difflib
import os
import re
import sys
import tomllib
from collections.abc import Callable, Iterable
from dataclasses import dataclass
from pathlib import Path

from .config import REPO_ROOT, REPO_WALK_SKIP_DIRS

PALETTE_PATH = REPO_ROOT / "docs" / "palette.toml"
GLYPHS_PATH = REPO_ROOT / "docs" / "glyphs.toml"
TEMPLATES_DIR = Path(__file__).resolve().parent / "themes"

# Marker pattern. The `<comment-prefix>` is whatever the file uses
# (`#`, `//`, `/*`); the `<comment-suffix>` is whatever closes it
# (typically nothing, or `*/` for CSS). The name capture is the
# part the renderer uses to locate the template. The full marker
# line (whitespace and comment chars included) is preserved
# verbatim during rewrite — only the content *between* the two
# markers is replaced.
#
# A marker must be the *whole* comment: the prefix may only contain
# indentation plus the comment leader. Without that anchor, any prose
# mentioning the phrase (a doc sentence, a shell string, a comment
# explaining the mechanism) parses as a real marker. A file using an
# exotic comment syntax must extend this pattern; it then fails loud
# with a marker/registry mismatch rather than drifting silently.
_MARKER_PREFIX = r"(?P<prefix>[ \t]*(?:\#|//|/\*|--)[ \t]*)"
_MARKER_TAIL = r"\s*(?P<name>[A-Za-z0-9_\-]+)\s*(?P<suffix>.*)$"
MARKER_BEGIN_RE = re.compile(rf"^{_MARKER_PREFIX}THEME BEGIN:{_MARKER_TAIL}")
MARKER_END_RE = re.compile(rf"^{_MARKER_PREFIX}THEME END:{_MARKER_TAIL}")

PLACEHOLDER_RE = re.compile(
    r"\{\{\s*(?P<group>\w+)\.(?P<color>\w+)"
    r"(?:\s*\|\s*(?P<filter>\w+))?\s*\}\}"
)

# Supported placeholder filters. Add new ones here — a typo'd filter
# name fails loud rather than silently passing the raw hex through.
FILTERS: dict[str, Callable[[str], str]] = {
    # Strip the leading '#' from a hex string. swaylock's config
    # syntax wants bare 6-char hex (no '#'), often with an alpha
    # suffix appended in the template: `{{mocha.red|nohash}}ff`.
    "nohash": (lambda v: v[1:] if v.startswith("#") else v),
}


# ---------------------------------------------------------------------
# File registry
# ---------------------------------------------------------------------
#
# Each consumer file is declared explicitly. Adding a new consumer:
#   1. Add a marker pair to the file.
#   2. Add a template under _dotfiles_sync/themes/<name>.tmpl.
#   3. Append a Consumer() entry below.
#
# Files NOT in this list are not touched by the renderer, even if they
# contain hex values. Vendored theme files (yazi flavors, bat tmTheme)
# stay vendored; they're upstream artifacts, not our authoring surface.


@dataclass(frozen=True)
class Consumer:
    """A file with one or more named theme regions."""

    path: Path
    regions: tuple[str, ...]


def repo(rel: str) -> Path:
    return REPO_ROOT / rel


CONSUMERS: tuple[Consumer, ...] = (
    Consumer(repo("sway/.config/sway/config"), ("sway-palette",)),
    Consumer(repo("waybar/.config/waybar/style.css"), ("waybar-palette",)),
    Consumer(repo("waybar/.config/waybar/config.jsonc"), ("waybar-calendar-colors",)),
    Consumer(repo("mako/.config/mako/config"), ("mako-colors",)),
    Consumer(repo("swaylock/.config/swaylock/config"), ("swaylock-colors",)),
    Consumer(repo("tmux/.tmux.conf"), ("tmux-palette", "tmux-mu-crew-glyphs")),
    Consumer(
        repo("zsh/.zsh/tools.zsh"),
        ("zsh-prompt-colors", "zsh-prompt-glyphs"),
    ),
    Consumer(repo("fuzzel/.config/fuzzel/fuzzel.ini"), ("fuzzel-colors",)),
    Consumer(repo("btop/.config/btop/themes/current.theme"), ("btop-colors",)),
    Consumer(repo("eza/.config/eza/theme.yml"), ("eza-colors",)),
    Consumer(
        repo("sway/.config/sway/scripts/lock-screen"),
        ("lock-screen-fallback-color",),
    ),
    Consumer(
        repo("swayward/.config/swayward/shared-look.kdl"),
        (
            "swaywardlock-fallback-color",
            "swaywardlock-clock",
            "swaywardlock-ring",
        ),
    ),
    Consumer(
        repo("swaywardlock/.config/swaywardlock/config.kdl"),
        (
            "swaywardlock-date",
            "swaywardlock-footer",
        ),
    ),
    Consumer(
        repo("swaywardgreet/.config/swaywardgreet/config.kdl"),
        (
            "swaywardgreet-pill",
            "swaywardgreet-pill",
            "swaywardlock-footer",
        ),
    ),
    Consumer(
        repo("sway/.config/sway/scripts/session-wallpaper"),
        ("session-wallpaper-fallback-color",),
    ),
    Consumer(repo("guides/style.css"), ("guides-palette",)),
    Consumer(
        repo("waybar/.config/waybar/scripts/caffeinate"),
        ("waybar-caffeinate-glyph",),
    ),
    Consumer(
        repo("waybar/.config/waybar/scripts/issues"),
        ("waybar-issue-glyphs",),
    ),
    Consumer(
        repo("waybar/.config/waybar/scripts/notifications"),
        ("waybar-notification-glyphs",),
    ),
    Consumer(
        repo("fuzzel/.config/fuzzel/scripts/powermenu"),
        ("fuzzel-power-glyphs",),
    ),
    Consumer(
        repo("fuzzel/.config/fuzzel/scripts/cider"),
        ("fuzzel-media-glyphs",),
    ),
    Consumer(
        repo("pi/.pi/agent/extensions/_lib.ts"),
        ("pi-glyphs",),
    ),
    Consumer(
        repo("local-bin/.local/bin/solo"),
        ("solo-glyphs",),
    ),
)


# ---------------------------------------------------------------------
# Audit allowlist
# ---------------------------------------------------------------------
#
# `--audit` greps the repo for palette hex outside any marked region and
# fails on every hit. That is the backstop for CONSUMERS being a
# hand-maintained list: forgetting a Consumer() entry used to be silent,
# now it is a failing check. Files that legitimately hold palette hex
# outside a region are listed here, with the reason, so the exemption is
# executable rather than prose in docs/THEME.md.

AUDIT_ALLOWLIST: dict[str, str] = {
    "docs/palette.toml": "the palette itself",
    "docs/THEME.md": "human-readable gloss of the palette",
    "swayward/.config/swayward/config.kdl": (
        "hand-maintained Sway migration whose colors track the source config"
    ),
    "docs/DECISIONS.md": (
        "decision records quote the colours a reverted setup used (SwayFX)"
    ),
    "bat/.config/bat/themes/Catppuccin Mocha.tmTheme": "vendored upstream",
    "yazi/.config/yazi/flavors/catppuccin-mocha.yazi/flavor.toml": "vendored upstream",
    "yazi/.config/yazi/flavors/catppuccin-mocha.yazi/tmtheme.xml": "vendored upstream",
    "debrief/.config/debrief/config.toml": (
        "debrief --init-config output; its commented [theme.colors] lists Mocha"
    ),
    "ramble/.config/ramble/config.toml": (
        "ramble --init-config output; its commented [theme.colors] lists Mocha"
    ),
}


# ---------------------------------------------------------------------
# Palette loading and template expansion
# ---------------------------------------------------------------------


def load_glyphs(path: Path = GLYPHS_PATH) -> dict[str, str]:
    """Parse ``docs/glyphs.toml``: one ``[glyph]`` table of strings.

    Glyphs are not colors, so they get their own file rather than a group
    in ``palette.toml``, but they are managed the same way. Exposing the
    table here as a ``glyph`` group lets surfaces that cannot read TOML
    at runtime (``.tmux.conf``, CSS, INI) be generated from it, so
    ``make check-theme`` fails on drift instead of a config quietly
    keeping a stale shape.

    The shape is validated strictly: a stray table or a non-string leaf
    is a typo that would otherwise surface as a rendered ``{}`` in a
    status bar.
    """
    with path.open("rb") as fp:
        raw = tomllib.load(fp)
    extra = sorted(set(raw) - {"glyph"})
    if extra:
        raise SystemExit(
            f"render_theme: {path} defines table(s) other than `glyph`: {extra}"
        )
    glyphs = raw.get("glyph")
    if not isinstance(glyphs, dict):
        raise SystemExit(f"render_theme: {path} has no `glyph` table")
    bad = sorted(key for key, value in glyphs.items() if not isinstance(value, str))
    if bad:
        raise SystemExit(
            f"render_theme: {path}: `glyph` values must be strings; not: {bad}"
        )
    return glyphs


def load_palette(path: Path = PALETTE_PATH) -> dict[str, dict[str, str]]:
    """Parse the TOML palette. Returns a nested dict keyed by group then color.

    The returned mapping also carries a ``glyph`` group (see
    :func:`load_glyphs`) so templates can reference the canonical glyph
    vocabulary alongside colors.
    """
    with path.open("rb") as fp:
        raw = tomllib.load(fp)
    if not isinstance(raw, dict):
        raise SystemExit(f"render_theme: {path} is not a TOML table")
    if "glyph" in raw:
        raise SystemExit(
            f"render_theme: {path} defines a `glyph` group, which is reserved "
            f"for {GLYPHS_PATH.name}"
        )
    raw["glyph"] = load_glyphs()
    return raw


def expand_template(text: str, palette: dict[str, dict[str, str]], where: str) -> str:
    """Substitute ``{{group.color}}`` placeholders. Loud failure on misses."""

    def replace(match: re.Match[str]) -> str:
        group = match.group("group")
        color = match.group("color")
        filter_name = match.group("filter")
        if group not in palette:
            raise SystemExit(f"render_theme: {where}: unknown group `{group}`")
        if color not in palette[group]:
            raise SystemExit(
                f"render_theme: {where}: unknown color `{group}.{color}` "
                f"(known: {sorted(palette[group])})"
            )
        value = palette[group][color]
        if filter_name is None:
            return value
        if filter_name not in FILTERS:
            raise SystemExit(
                f"render_theme: {where}: unknown filter `{filter_name}` "
                f"(known: {sorted(FILTERS)})"
            )
        return FILTERS[filter_name](value)

    return PLACEHOLDER_RE.sub(replace, text)


def render_region(name: str, palette: dict[str, dict[str, str]]) -> str:
    tmpl_path = TEMPLATES_DIR / f"{name}.tmpl"
    if not tmpl_path.is_file():
        raise SystemExit(f"render_theme: missing template `{tmpl_path}`")
    body = tmpl_path.read_text(encoding="utf-8")
    return expand_template(body, palette, where=str(tmpl_path))


# ---------------------------------------------------------------------
# Marker-bounded region rewrite
# ---------------------------------------------------------------------


@dataclass
class RegionEdit:
    """One marked region in a file: the byte range to replace."""

    name: str
    begin_line: int  # 0-indexed, the marker line itself (kept)
    end_line: int  # 0-indexed, the marker line itself (kept)


def find_regions(path: Path, expected: Iterable[str]) -> list[RegionEdit]:
    """Locate marked regions, validating the BEGIN/END pairing.

    `expected` is the consumer's declared region names; this is just
    used as a sanity check so a typo in the registry surfaces clearly.
    """
    lines = path.read_text(encoding="utf-8").splitlines()
    found: list[RegionEdit] = []
    open_marker: tuple[int, str] | None = None
    for idx, line in enumerate(lines):
        if (m := MARKER_BEGIN_RE.match(line)) is not None:
            name = m.group("name")
            if open_marker is not None:
                raise SystemExit(
                    f"render_theme: {path}: BEGIN `{name}` at line {idx + 1} "
                    f"while `{open_marker[1]}` is still open"
                )
            open_marker = (idx, name)
        elif (m := MARKER_END_RE.match(line)) is not None:
            name = m.group("name")
            if open_marker is None:
                raise SystemExit(
                    f"render_theme: {path}: END `{name}` at line {idx + 1} "
                    f"with no matching BEGIN"
                )
            if open_marker[1] != name:
                raise SystemExit(
                    f"render_theme: {path}: END `{name}` at line {idx + 1} "
                    f"does not match BEGIN `{open_marker[1]}`"
                )
            found.append(RegionEdit(name=name, begin_line=open_marker[0], end_line=idx))
            open_marker = None
    if open_marker is not None:
        raise SystemExit(
            f"render_theme: {path}: BEGIN `{open_marker[1]}` "
            f"at line {open_marker[0] + 1} has no matching END"
        )
    found_names = [r.name for r in found]
    expected_list = list(expected)
    if sorted(found_names) != sorted(expected_list):
        raise SystemExit(
            f"render_theme: {path}: marker mismatch. "
            f"file has {found_names}, registry expects {expected_list}"
        )
    return found


def apply_edits(
    path: Path,
    edits: list[RegionEdit],
    palette: dict[str, dict[str, str]],
) -> tuple[str, str]:
    """Return (old_text, new_text) for `path` after applying every edit.

    The marker lines themselves are preserved verbatim — only the
    content strictly between them is replaced with the rendered
    template body.
    """
    old_text = path.read_text(encoding="utf-8")
    lines = old_text.splitlines(keepends=True)

    # Apply edits bottom-up so earlier offsets stay valid.
    for edit in sorted(edits, key=lambda e: e.begin_line, reverse=True):
        rendered = render_region(edit.name, palette)
        # The template renders to a block of full lines; ensure trailing
        # newline so splice math stays simple.
        if not rendered.endswith("\n"):
            rendered += "\n"
        rendered_lines = rendered.splitlines(keepends=True)
        # Replace lines (begin_line, end_line) exclusive of the marker
        # lines themselves.
        lines[edit.begin_line + 1 : edit.end_line] = rendered_lines

    return old_text, "".join(lines)


# ---------------------------------------------------------------------
# Blindspot audit
# ---------------------------------------------------------------------

# Six hex digits plus an optional alpha pair: swaywardlock, mako and fuzzel
# write #rrggbbaa, and the colour part of those is still palette drift.
HEX_RE = re.compile(r"#[0-9a-fA-F]{6}(?:[0-9a-fA-F]{2})?\b")


def palette_values(palette: dict[str, dict[str, str]]) -> set[str]:
    return {value.lower() for group in palette.values() for value in group.values()}


def unmanaged_palette_hex(path: Path, known: set[str]) -> list[tuple[int, str]]:
    """Palette hex on lines of `path` that sit outside a marked region.

    Only exact palette values count: a hand-picked non-Catppuccin color
    (guides/style.css's `#eef2ff`) is not drift, so matching all hex
    would be noise. Marker lines themselves are region boundaries and
    are never reported.
    """
    try:
        text = path.read_text(encoding="utf-8")
    except OSError, UnicodeDecodeError:
        return []  # binary or unreadable: nothing a text renderer owns
    hits: list[tuple[int, str]] = []
    inside = False
    for lineno, line in enumerate(text.splitlines(), start=1):
        if MARKER_BEGIN_RE.match(line):
            inside = True
            continue
        if MARKER_END_RE.match(line):
            inside = False
            continue
        if inside:
            continue
        hits += [
            (lineno, m.group(0))
            for m in HEX_RE.finditer(line)
            if m.group(0)[:7].lower() in known
        ]
    return hits


def iter_audit_files(root: Path = REPO_ROOT) -> Iterable[Path]:
    for dirpath, dirnames, filenames in os.walk(root):
        dirnames[:] = sorted(d for d in dirnames if d not in REPO_WALK_SKIP_DIRS)
        for name in sorted(filenames):
            path = Path(dirpath, name)
            if not path.is_symlink():
                yield path


def audit(palette: dict[str, dict[str, str]]) -> int:
    """Fail on palette hex living outside a marked region or the allowlist.

    CONSUMERS is hand-maintained, so a new file holding palette values is
    invisible to `--check` until someone remembers to register it. This
    turns that omission into a failure.
    """
    known = palette_values(palette)
    strays = 0
    for path in iter_audit_files():
        rel = path.relative_to(REPO_ROOT).as_posix()
        if rel in AUDIT_ALLOWLIST:
            continue
        for lineno, value in unmanaged_palette_hex(path, known):
            strays += 1
            print(f"UNMANAGED: {rel}:{lineno}: {value}")
    if strays:
        print(
            f"\nrender_theme: {strays} palette hex value(s) outside a THEME "
            "region.\nEither add a marker pair + template + CONSUMERS entry, "
            "or add the file to AUDIT_ALLOWLIST with a reason.",
            file=sys.stderr,
        )
        return 1
    return 0


# ---------------------------------------------------------------------
# Driver
# ---------------------------------------------------------------------


def process(
    consumers: Iterable[Consumer],
    palette: dict[str, dict[str, str]],
    *,
    check: bool,
) -> int:
    """Run check or write across every consumer. Return process exit code."""
    drift = 0
    for c in consumers:
        if not c.path.is_file():
            print(f"render_theme: missing file: {c.path}", file=sys.stderr)
            drift += 1
            continue
        edits = find_regions(c.path, c.regions)
        old_text, new_text = apply_edits(c.path, edits, palette)
        if old_text == new_text:
            continue
        rel = c.path.relative_to(REPO_ROOT)
        if check:
            drift += 1
            print(f"DRIFT: {rel}")
            sys.stdout.writelines(
                difflib.unified_diff(
                    old_text.splitlines(keepends=True),
                    new_text.splitlines(keepends=True),
                    fromfile=f"a/{rel}",
                    tofile=f"b/{rel}",
                )
            )
        else:
            c.path.write_text(new_text, encoding="utf-8")
            print(f"wrote {rel}")
    return 1 if drift else 0


GREETER_CACHE_DIR = Path("/var/cache/swaywardgreet")
GREETER_MIRROR_FILES: tuple[tuple[str, str], ...] = (
    ("swayward/.config/swayward/shared-look.kdl", "swayward/shared-look.kdl"),
    ("swaywardgreet/.config/swaywardgreet/config.kdl", "swaywardgreet/config.kdl"),
)


def check_greeter_cache(
    cache_dir: Path = GREETER_CACHE_DIR, *, verbose: bool = False
) -> bool:
    """Return True if /var/cache/swaywardgreet exists and is missing or stale."""
    import logging

    logger = logging.getLogger("dotfiles-sync")
    if not cache_dir.is_dir():
        return False
    drifted = False
    for src_rel, dst_rel in GREETER_MIRROR_FILES:
        src = REPO_ROOT / src_rel
        dst = cache_dir / dst_rel
        if not src.is_file():
            continue
        try:
            if not dst.is_file() or dst.read_bytes() != src.read_bytes():
                logger.warning(
                    f"Greeter cache out of sync: {dst} (differs from {src_rel}); "
                    "run dotfiles-sync --apply"
                )
                drifted = True
            elif verbose:
                logger.info(f"  OK {dst}")
        except OSError as exc:
            logger.warning(f"Cannot read greeter cache {dst}: {exc}")
            drifted = True
    return drifted


def sync_greeter_cache(cache_dir: Path = GREETER_CACHE_DIR) -> None:
    """Mirror swayward/shared-look.kdl and swaywardgreet/config.kdl into the greeter cache.

    No-op when the cache directory is absent or not writable (e.g. macOS or before
    systemd-tmpfiles creates it).
    """
    if not cache_dir.is_dir():
        return
    for src_rel, dst_rel in GREETER_MIRROR_FILES:
        src = REPO_ROOT / src_rel
        dst = cache_dir / dst_rel
        if not src.is_file() or not dst.parent.is_dir():
            continue
        try:
            content = src.read_bytes()
            if dst.is_file() and dst.read_bytes() == content:
                continue
            tmp = dst.with_suffix(".tmp")
            tmp.write_bytes(content)
            tmp.chmod(0o644)
            tmp.replace(dst)
        except OSError:
            continue


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(prog="render-theme", description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument(
        "--check",
        action="store_true",
        help="check for drift; exit 1 if any file is out of sync",
    )
    mode.add_argument(
        "--write",
        action="store_true",
        help="render templates in place (default if neither flag given)",
    )
    mode.add_argument(
        "--audit",
        action="store_true",
        help="report palette hex outside any THEME region or the allowlist",
    )
    args = parser.parse_args(argv)
    palette = load_palette()
    if args.audit:
        return audit(palette)
    check = args.check  # --write is just the default; no special handling
    code = process(CONSUMERS, palette, check=check)
    if check:
        # Drift and blindspot are the same question -- "is any palette value
        # unmanaged?" -- so --check answers both. Keeping them in one command
        # means `make check-theme` cannot gain the drift check and miss the
        # audit. `--audit` alone stays available for a fast targeted run.
        code = audit(palette) or code
    else:
        sync_greeter_cache()
    return code


if __name__ == "__main__":
    raise SystemExit(main())
