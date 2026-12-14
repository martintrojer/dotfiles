#!/usr/bin/env python3
"""Focused behavior tests for sway/.local/bin/wallpaper."""

from __future__ import annotations

import argparse
import contextlib
import importlib.machinery
import importlib.util
import io
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path
from typing import Any
from unittest import mock

ROOT = Path(__file__).resolve().parents[5]
WALLPAPER = ROOT / "sway/.local/bin/wallpaper"


def load_script(name: str, path: Path) -> Any:
    loader = importlib.machinery.SourceFileLoader(name, str(path))
    spec = importlib.util.spec_from_loader(name, loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


class WallpaperTests(unittest.TestCase):
    def test_wallpaper_archives_symlink_target_without_moving_source(self) -> None:
        wallpaper = load_script("wallpaper_test", WALLPAPER)
        with tempfile.TemporaryDirectory() as raw_tmp:
            root = Path(raw_tmp).resolve()
            source = root / "outside/source image.png"
            source.parent.mkdir()
            source.write_bytes(b"wallpaper")
            wallpaper.ARCHIVE_DIR = root / "wallpapers/archive"
            wallpaper.ARCHIVE_DIR.mkdir(parents=True)
            wallpaper.CURRENT_LINK = root / "wallpapers/current"
            wallpaper.CURRENT_LINK.symlink_to(source)

            wallpaper.archive_existing_current()

            archived = list(wallpaper.ARCHIVE_DIR.iterdir())
            self.assertEqual(len(archived), 1)
            self.assertEqual(archived[0].read_bytes(), b"wallpaper")
            self.assertEqual(wallpaper.CURRENT_LINK.resolve(), source)
            self.assertEqual(source.read_bytes(), b"wallpaper")

    def wallpaper_env(self, root: Path) -> Any:
        """Load wallpaper with its data/cache dirs pointed at a scratch tree."""
        wallpaper = load_script("wallpaper_test", WALLPAPER)
        wallpaper.TARGET_DIR = root / "wallpapers"
        wallpaper.ARCHIVE_DIR = wallpaper.TARGET_DIR / "archive"
        wallpaper.CURRENT_LINK = wallpaper.TARGET_DIR / "current"
        wallpaper.CACHE_DIR = root / "cache"
        wallpaper.ARCHIVE_DIR.mkdir(parents=True)
        wallpaper.CACHE_DIR.mkdir()
        return wallpaper

    def test_crop_loss_selects_only_small_crops(self) -> None:
        wallpaper = load_script("wallpaper_test", WALLPAPER)
        self.assertLessEqual(wallpaper._crop_loss(1687, 884, 3840, 2160), 0.10)
        self.assertGreater(wallpaper._crop_loss(1200, 1600, 3840, 2160), 0.10)

    def test_image_size_keeps_opaque_borders(self) -> None:
        wallpaper = load_script("wallpaper_test", WALLPAPER)
        result = subprocess.CompletedProcess(
            [], 0, "1687 1322 True 1600x1200+40+60", ""
        )
        with mock.patch.object(wallpaper.subprocess, "run", return_value=result):
            self.assertEqual(
                wallpaper._image_geometry(Path("framed.jpg")), (1687, 1322, False)
            )

    def test_image_size_ignores_transparent_outer_padding(self) -> None:
        wallpaper = load_script("wallpaper_test", WALLPAPER)
        result = subprocess.CompletedProcess(
            [], 0, "1687 1322 False 1687x884+0+219", ""
        )
        with mock.patch.object(wallpaper.subprocess, "run", return_value=result):
            self.assertEqual(
                wallpaper._image_geometry(Path("padded.png")), (1687, 884, True)
            )

    def test_active_output_size_uses_focused_physical_mode(self) -> None:
        wallpaper = load_script("wallpaper_test", WALLPAPER)
        outputs = [
            {
                "active": True,
                "focused": True,
                "current_mode": {"width": 3840, "height": 2160},
            }
        ]
        result = subprocess.CompletedProcess([], 0, json.dumps(outputs), "")
        with mock.patch.object(wallpaper.subprocess, "run", return_value=result):
            self.assertEqual(wallpaper._active_output_size(), (3840, 2160))

    def test_active_output_size_falls_back_when_sway_is_unavailable(self) -> None:
        wallpaper = load_script("wallpaper_test", WALLPAPER)
        result = subprocess.CompletedProcess([], 1, "", "sway unavailable")
        with mock.patch.object(wallpaper.subprocess, "run", return_value=result):
            self.assertEqual(wallpaper._active_output_size(), (2560, 1440))

    def test_display_render_uses_crop_recipe_for_near_match(self) -> None:
        with tempfile.TemporaryDirectory() as raw_tmp:
            root = Path(raw_tmp).resolve()
            wallpaper = self.wallpaper_env(root)
            source = wallpaper.ARCHIVE_DIR / "wide.png"
            source.write_bytes(b"source")
            destination = root / "display.png"

            def run(command: list[str], **kwargs: Any) -> subprocess.CompletedProcess:
                if command[1] == "identify":
                    return subprocess.CompletedProcess(
                        command, 0, "1920 1200 True 1920x1200+0+0", ""
                    )
                Path(command[-1]).write_bytes(b"rendered")
                self.assertIn("3840x2160^", command)
                self.assertNotIn("-blur", command)
                return subprocess.CompletedProcess(command, 0, b"", b"")

            with (
                mock.patch.object(wallpaper.subprocess, "run", side_effect=run),
                mock.patch.object(wallpaper.shutil, "which", return_value="/magick"),
            ):
                self.assertEqual(
                    wallpaper._build_display_image(source, destination, 3840, 2160),
                    (True, None),
                )
            self.assertEqual(destination.read_bytes(), b"rendered")

    def test_display_render_uses_backdrop_recipe_for_art_scan(self) -> None:
        with tempfile.TemporaryDirectory() as raw_tmp:
            root = Path(raw_tmp).resolve()
            wallpaper = self.wallpaper_env(root)
            source = wallpaper.ARCHIVE_DIR / "scan.jpg"
            source.write_bytes(b"source")
            destination = root / "display.png"

            def run(command: list[str], **kwargs: Any) -> subprocess.CompletedProcess:
                if command[1] == "identify":
                    return subprocess.CompletedProcess(
                        command, 0, "1200 1600 False 1200x1600+0+0", ""
                    )
                Path(command[-1]).write_bytes(b"rendered")
                self.assertIn("-blur", command)
                self.assertIn("3840x2160", command)
                self.assertIn("-composite", command)
                self.assertGreaterEqual(command.count("-trim"), 2)
                self.assertIn("#08090c", command)
                return subprocess.CompletedProcess(command, 0, b"", b"")

            with (
                mock.patch.object(wallpaper.subprocess, "run", side_effect=run),
                mock.patch.object(wallpaper.shutil, "which", return_value="/magick"),
            ):
                self.assertEqual(
                    wallpaper._build_display_image(source, destination, 3840, 2160),
                    (True, None),
                )
            self.assertEqual(destination.read_bytes(), b"rendered")

    @unittest.skipUnless(shutil.which("magick"), "ImageMagick is required")
    def test_display_render_trims_transparent_padding_and_has_no_solid_bars(
        self,
    ) -> None:
        with tempfile.TemporaryDirectory() as raw_tmp:
            root = Path(raw_tmp).resolve()
            wallpaper = self.wallpaper_env(root)
            source = root / "transparent.png"
            destination = root / "display.png"
            subprocess.run(
                [
                    "magick",
                    "-size",
                    "120x160",
                    "xc:none",
                    "-fill",
                    "#304080",
                    "-draw",
                    "rectangle 20,20 99,139",
                    str(source),
                ],
                check=True,
            )

            self.assertEqual(wallpaper._image_geometry(source), (80, 120, True))
            self.assertEqual(
                wallpaper._build_display_image(source, destination, 160, 90),
                (True, None),
            )
            properties = subprocess.check_output(
                [
                    "magick",
                    "identify",
                    "-format",
                    "%w %h %[opaque] %[pixel:p{0,45}]",
                    str(destination),
                ],
                text=True,
            )
            self.assertEqual(properties.split()[:3], ["160", "90", "True"])
            self.assertNotIn("srgb(8,9,12)", properties)

    def test_display_cache_path_includes_target_dimensions(self) -> None:
        with tempfile.TemporaryDirectory() as raw_tmp:
            root = Path(raw_tmp).resolve()
            wallpaper = self.wallpaper_env(root)
            image = wallpaper.ARCHIVE_DIR / "pic.png"
            image.write_bytes(b"source")

            first = wallpaper._display_cache_path(image, 2560, 1440)
            second = wallpaper._display_cache_path(image, 3840, 2160)

            self.assertNotEqual(first, second)
            self.assertTrue(first.name.endswith(".display-v1-2560x1440.png"))
            self.assertTrue(second.name.endswith(".display-v1-3840x2160.png"))

    def test_use_rejects_an_archive_argument(self) -> None:
        wallpaper = load_script("wallpaper_test", WALLPAPER)
        with (
            contextlib.redirect_stderr(io.StringIO()),
            self.assertRaises(SystemExit) as raised,
        ):
            wallpaper.build_parser().parse_args(["use", "archive.png"])
        self.assertEqual(raised.exception.code, 2)

    def test_cache_paths_version_artifacts_independently(self) -> None:
        """A display recipe change must not invalidate the preview thumbnail."""
        with tempfile.TemporaryDirectory() as raw_tmp:
            root = Path(raw_tmp).resolve()
            wallpaper = self.wallpaper_env(root)
            image = wallpaper.ARCHIVE_DIR / "pic.png"
            image.write_bytes(b"source")

            display = wallpaper._display_cache_path(image, 3840, 2160)
            preview = wallpaper._preview_cache_path(image)

            wallpaper.DISPLAY_RENDER_VERSION += 1
            self.assertNotEqual(
                wallpaper._display_cache_path(image, 3840, 2160), display
            )
            self.assertEqual(wallpaper._preview_cache_path(image), preview)

            os.utime(image, ns=(0, 1234567890))
            self.assertNotEqual(wallpaper._preview_cache_path(image), preview)
            self.assertIsNone(wallpaper._cache_key(wallpaper.ARCHIVE_DIR / "gone.png"))

    def test_delete_archive_clears_cache_but_spares_the_active_wallpaper(self) -> None:
        with tempfile.TemporaryDirectory() as raw_tmp:
            root = Path(raw_tmp).resolve()
            wallpaper = self.wallpaper_env(root)
            active = wallpaper.ARCHIVE_DIR / "active.png"
            stale = wallpaper.ARCHIVE_DIR / "stale.png"
            active.write_bytes(b"active")
            stale.write_bytes(b"stale")
            wallpaper.CURRENT_LINK.symlink_to(active)

            active_cache = wallpaper._display_cache_path(active, 3840, 2160)
            active_cache.write_bytes(b"png")
            key = wallpaper._cache_key(stale)
            for name in (
                f"{key}.lock-v18.png",
                f"{key}.display-v1-3840x2160.png",
                f"{key}.preview-v19.png",
            ):
                (wallpaper.CACHE_DIR / name).write_bytes(b"artifact")
            unrelated = wallpaper.CACHE_DIR / "deadbeef.png"
            unrelated.write_bytes(b"someone else's")

            with contextlib.redirect_stderr(io.StringIO()) as err:
                self.assertEqual(
                    wallpaper.cmd__delete_archive(
                        argparse.Namespace(basename="active.png")
                    ),
                    1,
                )
            self.assertIn("refusing to delete currently-active", err.getvalue())
            self.assertTrue(active.is_file())
            self.assertTrue(active_cache.is_file())

            self.assertEqual(
                wallpaper.cmd__delete_archive(argparse.Namespace(basename="stale.png")),
                0,
            )
            self.assertFalse(stale.exists())
            self.assertEqual(
                sorted(p.name for p in wallpaper.CACHE_DIR.iterdir()),
                sorted([active_cache.name, unrelated.name]),
            )

    def test_set_rejects_non_image_before_activate(self) -> None:
        with tempfile.TemporaryDirectory() as raw_tmp:
            root = Path(raw_tmp).resolve()
            wallpaper = self.wallpaper_env(root)
            bad = root / "1-eyes-wide.webp"
            bad.write_text("<!DOCTYPE html><html><body>nope</body></html>\n")

            with (
                mock.patch.object(wallpaper, "_image_geometry", return_value=None),
                mock.patch.object(wallpaper, "activate") as activate,
                contextlib.redirect_stderr(io.StringIO()) as err,
                self.assertRaises(SystemExit) as raised,
            ):
                wallpaper.cmd_set(argparse.Namespace(source=str(bad)))

            self.assertEqual(raised.exception.code, 1)
            self.assertIn("not a readable image", err.getvalue())
            activate.assert_not_called()
            self.assertEqual(list(wallpaper.ARCHIVE_DIR.iterdir()), [])

    def test_picker_delete_uses_ctrl_x_and_surfaces_status(self) -> None:
        with tempfile.TemporaryDirectory() as raw_tmp:
            root = Path(raw_tmp).resolve()
            wallpaper = self.wallpaper_env(root)
            (wallpaper.ARCHIVE_DIR / "pic.png").write_bytes(b"png")
            run = mock.Mock(return_value=subprocess.CompletedProcess([], 1, "", ""))
            with (
                mock.patch.object(
                    wallpaper.shutil, "which", return_value="/usr/bin/fzf"
                ),
                mock.patch.object(wallpaper.subprocess, "run", run),
            ):
                self.assertIsNone(wallpaper.pick_with_fzf())

            argv = run.call_args.args[0]
            self.assertEqual(argv[0], "fzf")
            bind = argv[argv.index("--bind") + 1]
            self.assertTrue(bind.startswith("ctrl-x:"), bind)
            self.assertIn("transform-header", bind)

    def test_intro_sidecar_lifecycle_and_archive_filtering(self) -> None:
        with tempfile.TemporaryDirectory() as raw_tmp:
            root = Path(raw_tmp).resolve()
            wallpaper = self.wallpaper_env(root)
            active = wallpaper.ARCHIVE_DIR / "20261214-eyes.abc123.webp"
            stale = wallpaper.ARCHIVE_DIR / "20261213-road.def456.webp"
            active.write_bytes(b"webp")
            stale.write_bytes(b"webp")
            wallpaper.CURRENT_LINK.symlink_to(active)

            video = root / "eyes.mp4"
            video.write_bytes(b"mp4-bytes")

            dst = wallpaper._set_intro_sidecar(active, video)
            self.assertEqual(dst.name, "20261214-eyes.abc123.intro.mp4")
            self.assertEqual(wallpaper.resolve_intro(), dst)
            self.assertEqual(
                wallpaper._list_archive_basenames(),
                ["20261214-eyes.abc123.webp", "20261213-road.def456.webp"],
            )

            stale_intro = wallpaper._set_intro_sidecar(stale, video)
            self.assertTrue(stale_intro.is_file())
            with contextlib.redirect_stderr(io.StringIO()):
                self.assertEqual(
                    wallpaper.cmd__delete_archive(
                        argparse.Namespace(basename=stale.name)
                    ),
                    0,
                )
            self.assertFalse(stale_intro.exists())

            removed = wallpaper._clear_intro_sidecar(active)
            self.assertEqual(removed, [dst])
            self.assertIsNone(wallpaper.resolve_intro())

    def test_play_intro_runs_mpvpaper_on_layer_shell_and_respects_session_once(
        self,
    ) -> None:
        with tempfile.TemporaryDirectory() as raw_tmp:
            root = Path(raw_tmp).resolve()
            wallpaper = self.wallpaper_env(root)
            active = wallpaper.ARCHIVE_DIR / "20261214-eyes.abc123.webp"
            active.write_bytes(b"webp")
            wallpaper.CURRENT_LINK.symlink_to(active)
            intro = wallpaper.ARCHIVE_DIR / "20261214-eyes.abc123.intro.mp4"
            intro.write_bytes(b"mp4")

            run = mock.Mock(return_value=subprocess.CompletedProcess([], 0, "", ""))
            env = {
                "XDG_RUNTIME_DIR": str(root / "run"),
                "SWAYSOCK": "/run/user/1000/sway-ipc.1.sock",
            }
            with (
                mock.patch.dict(os.environ, env, clear=False),
                mock.patch.object(
                    wallpaper.shutil, "which", return_value="/usr/bin/mpvpaper"
                ),
                mock.patch.object(wallpaper.subprocess, "run", run),
            ):
                self.assertEqual(wallpaper.play_intro(session_once=True), 0)
                self.assertEqual(run.call_count, 1)
                self.assertEqual(
                    run.call_args.args[0],
                    [
                        "mpvpaper",
                        "-l",
                        "bottom",
                        "-o",
                        wallpaper.INTRO_MPV_OPTIONS,
                        "*",
                        str(intro),
                    ],
                )
                # Second call in same session is a no-op.
                self.assertEqual(wallpaper.play_intro(session_once=True), 0)
                self.assertEqual(run.call_count, 1)

            # New SWAYSOCK replays the intro.
            env2 = {
                "XDG_RUNTIME_DIR": str(root / "run"),
                "SWAYSOCK": "/run/user/1000/sway-ipc.2.sock",
            }
            with (
                mock.patch.dict(os.environ, env2, clear=False),
                mock.patch.object(
                    wallpaper.shutil, "which", return_value="/usr/bin/mpvpaper"
                ),
                mock.patch.object(wallpaper.subprocess, "run", run),
            ):
                self.assertEqual(wallpaper.play_intro(session_once=True), 0)
                self.assertEqual(run.call_count, 2)

    def test_picker_marks_intro_entries_and_strips_prefix_on_select_and_delete(
        self,
    ) -> None:
        with tempfile.TemporaryDirectory() as raw_tmp:
            root = Path(raw_tmp).resolve()
            wallpaper = self.wallpaper_env(root)
            with_intro = wallpaper.ARCHIVE_DIR / "20261214-eyes.webp"
            plain = wallpaper.ARCHIVE_DIR / "20261213-road.webp"
            with_intro.write_bytes(b"webp")
            plain.write_bytes(b"webp")
            (wallpaper.ARCHIVE_DIR / "20261214-eyes.intro.mp4").write_bytes(b"mp4")

            glyph = wallpaper.INTRO_PICKER_GLYPH
            self.assertEqual(
                wallpaper._list_picker_lines(),
                [f"{glyph} 20261214-eyes.webp", "  20261213-road.webp"],
            )

            run = mock.Mock(
                return_value=subprocess.CompletedProcess(
                    [], 0, f"{glyph} 20261214-eyes.webp\n", ""
                )
            )
            with (
                mock.patch.object(
                    wallpaper.shutil, "which", return_value="/usr/bin/fzf"
                ),
                mock.patch.object(wallpaper.subprocess, "run", run),
            ):
                picked = wallpaper.pick_with_fzf()

            self.assertEqual(picked, with_intro)
            self.assertEqual(
                run.call_args.kwargs["input"],
                f"{glyph} 20261214-eyes.webp\n  20261213-road.webp",
            )
            with contextlib.redirect_stderr(io.StringIO()):
                self.assertEqual(
                    wallpaper.cmd__delete_archive(
                        argparse.Namespace(basename="  20261213-road.webp")
                    ),
                    0,
                )
            self.assertFalse(plain.exists())


if __name__ == "__main__":
    unittest.main()
