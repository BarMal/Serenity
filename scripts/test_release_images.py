#!/usr/bin/env python3
"""Tests for scripts/release_images.py, which picks the app images the dependency scan reads the bundled JRE from:

    python3 -m unittest scripts.test_release_images -v
"""

from __future__ import annotations

import io
import json
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from typing import Any

from scripts import release_images

_BASE = "https://github.com/BarMal/Serenity/releases/download"


def _release(tag: str, *assets: str, prerelease: bool = False, draft: bool = False, published: str = "2026-06-06T18:19:07Z") -> dict[str, Any]:
    return {
        "tag_name": tag,
        "draft": draft,
        "prerelease": prerelease,
        "published_at": published,
        "assets": [{"name": name, "browser_download_url": f"{_BASE}/{tag}/{name}"} for name in assets],
    }


_NIGHTLY = _release(
    "desktop-latest",
    "Serenity-linux-x64.jar",
    "Serenity-linux-x64.zip",
    "Serenity-macos-arm64.zip",
    "Serenity-windows-x64.zip",
    "Serenity.cdx.json",
    "SHA256SUMS",
    prerelease=True,
)


class ImagesTest(unittest.TestCase):
    def test_takes_every_app_image_zip_of_the_nightly_and_nothing_else(self) -> None:
        images = release_images.images([_NIGHTLY])
        self.assertEqual(
            ["Serenity-linux-x64.zip", "Serenity-macos-arm64.zip", "Serenity-windows-x64.zip"],
            [image.name for image in images],
        )
        self.assertEqual({"desktop-latest"}, {image.tag for image in images})
        self.assertEqual(f"{_BASE}/desktop-latest/Serenity-linux-x64.zip", images[0].url)

    def test_adds_the_newest_stable_release(self) -> None:
        older = _release("v1.0.0", "Serenity-linux-x64.zip", published="2026-07-01T00:00:00Z")
        newer = _release("v1.1.0", "Serenity-linux-x64.zip", published="2026-09-01T00:00:00Z")
        tags = {image.tag for image in release_images.images([_NIGHTLY, older, newer])}
        self.assertEqual({"desktop-latest", "v1.1.0"}, tags)

    def test_skips_drafts_and_other_prereleases_as_the_stable_release(self) -> None:
        draft = _release("v2.0.0", "Serenity-linux-x64.zip", draft=True, published="2026-12-01T00:00:00Z")
        candidate = _release("v2.0.0-rc.1", "Serenity-linux-x64.zip", prerelease=True, published="2026-11-01T00:00:00Z")
        tags = {image.tag for image in release_images.images([_NIGHTLY, draft, candidate])}
        self.assertEqual({"desktop-latest"}, tags)

    def test_a_stable_release_without_app_images_adds_nothing(self) -> None:
        jar_only = _release("v1.0.0", "Serenity.jar")
        self.assertEqual({"desktop-latest"}, {image.tag for image in release_images.images([_NIGHTLY, jar_only])})

    def test_no_nightly_release_is_an_error_naming_what_was_visible(self) -> None:
        with self.assertRaises(ValueError) as raised:
            release_images.images([_release("v1.0.0", "Serenity-linux-x64.zip")])
        self.assertIn("desktop-latest", str(raised.exception))
        self.assertIn("v1.0.0", str(raised.exception))

    def test_no_release_at_all_is_an_error(self) -> None:
        with self.assertRaises(ValueError) as raised:
            release_images.images([])
        self.assertIn("no releases", str(raised.exception))

    def test_a_nightly_without_app_images_is_an_error(self) -> None:
        with self.assertRaises(ValueError):
            release_images.images([_release("desktop-latest", "Serenity.jar", prerelease=True)])


class MainTest(unittest.TestCase):
    def _run(self, payload: object) -> tuple[int, str, str]:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "releases.json"
            path.write_text(json.dumps(payload))
            out, err = io.StringIO(), io.StringIO()
            with redirect_stdout(out), redirect_stderr(err):
                code = release_images.main([str(path)])
            return code, out.getvalue(), err.getvalue()

    def test_prints_tag_name_and_url_tab_separated(self) -> None:
        code, out, _ = self._run([_NIGHTLY])
        self.assertEqual(0, code)
        self.assertIn(f"desktop-latest\tSerenity-linux-x64.zip\t{_BASE}/desktop-latest/Serenity-linux-x64.zip\n", out)
        self.assertEqual(3, len(out.splitlines()))

    def test_a_missing_nightly_fails_loudly(self) -> None:
        code, out, err = self._run([])
        self.assertEqual(2, code)
        self.assertEqual("", out)
        self.assertIn("release_images", err)

    def test_input_that_is_not_a_release_list_fails(self) -> None:
        code, _, err = self._run({"message": "Not Found"})
        self.assertEqual(2, code)
        self.assertIn("Not Found", err)


if __name__ == "__main__":
    unittest.main()
