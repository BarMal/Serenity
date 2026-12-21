#!/usr/bin/env python3
"""Tests for scripts/release_jre.py on synthetic app-image zips in each OS's layout:

    python3 -m unittest scripts.test_release_jre -v
"""

from __future__ import annotations

import io
import json
import tempfile
import unittest
import zipfile
from contextlib import redirect_stderr
from pathlib import Path

from scripts import release_jre

# Where jpackage puts the runtime's `release` file in each app image, as the desktop-latest zips have it.
_LINUX = "Serenity/lib/runtime/release"
_MACOS = "Serenity.app/Contents/runtime/Contents/Home/release"
_WINDOWS = "Serenity/runtime/release"


def _release(version: str) -> str:
    return f'JAVA_VERSION="{version}"\nMODULES="java.base java.desktop"\n'


def _zip(directory: Path, name: str, entries: dict[str, str]) -> Path:
    path = directory / name
    with zipfile.ZipFile(path, "w") as archive:
        for entry, content in entries.items():
            archive.writestr(entry, content)
    return path


class VersionTest(unittest.TestCase):
    def test_reads_java_version(self) -> None:
        self.assertEqual("25.0.5.1", release_jre.java_version(_release("25.0.5.1")))

    def test_reads_a_windows_release_file_with_crlf_line_ends(self) -> None:
        self.assertEqual("25.0.5", release_jre.java_version(_release("25.0.5").replace("\n", "\r\n")))

    def test_a_release_file_without_java_version_is_an_error(self) -> None:
        with self.assertRaises(ValueError):
            release_jre.java_version('MODULES="java.base"\n')

    def test_drops_a_fourth_component(self) -> None:
        self.assertEqual("25.0.5", release_jre.semver("25.0.5.1"))

    def test_keeps_three_components(self) -> None:
        self.assertEqual("21.0.7", release_jre.semver("21.0.7"))

    def test_pads_a_ga_version(self) -> None:
        self.assertEqual("25.0.0", release_jre.semver("25"))

    def test_refuses_a_version_it_cannot_compare(self) -> None:
        with self.assertRaises(ValueError):
            release_jre.semver("25-ea")


class RuntimeReleaseTest(unittest.TestCase):
    def test_finds_the_runtime_in_every_os_layout(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            for entry in (_LINUX, _MACOS, _WINDOWS):
                with self.subTest(entry=entry):
                    archive = _zip(Path(tmp), "app.zip", {entry: _release("25.0.5"), "Serenity/README": "x"})
                    self.assertEqual("25.0.5", release_jre.runtime_version(archive))

    def test_ignores_a_release_file_outside_the_runtime(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            archive = _zip(Path(tmp), "app.zip", {"Serenity/lib/app/release": _release("1.0"), _LINUX: _release("25.0.5")})
            self.assertEqual("25.0.5", release_jre.runtime_version(archive))

    def test_an_image_without_a_runtime_is_an_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            archive = _zip(Path(tmp), "app.zip", {"Serenity/lib/app/Serenity.jar": "x"})
            with self.assertRaises(ValueError):
                release_jre.runtime_version(archive)


class BomTest(unittest.TestCase):
    _ASSETS = [
        release_jre.Asset("desktop-latest/Serenity-linux-x64.zip", "25.0.5.1"),
        release_jre.Asset("desktop-latest/Serenity-macos-arm64.zip", "25.0.3"),
    ]

    def test_one_bitnami_jre_component_per_asset_at_its_semver(self) -> None:
        components = release_jre.jre_bom(self._ASSETS)["components"]
        self.assertEqual(["pkg:bitnami/jre@25.0.5", "pkg:bitnami/jre@25.0.3"], [c["purl"] for c in components])
        self.assertEqual(2, len({c["bom-ref"] for c in components}))

    def test_each_component_names_its_asset_and_real_version(self) -> None:
        component = release_jre.jre_bom(self._ASSETS)["components"][0]
        self.assertIn({"name": "serenity:asset", "value": "desktop-latest/Serenity-linux-x64.zip"}, component["properties"])
        self.assertIn({"name": "serenity:java-version", "value": "25.0.5.1"}, component["properties"])

    def test_is_a_cyclonedx_document(self) -> None:
        bom = release_jre.jre_bom(self._ASSETS)
        self.assertEqual(("CycloneDX", "1.6"), (bom["bomFormat"], bom["specVersion"]))

    def test_the_markdown_maps_each_asset_to_what_was_scanned(self) -> None:
        text = release_jre.markdown(self._ASSETS)
        self.assertIn("| `desktop-latest/Serenity-linux-x64.zip` | 25.0.5.1 | 25.0.5 |", text)


class MainTest(unittest.TestCase):
    def test_reads_each_zip_and_labels_it_by_release_and_name(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            release_dir = Path(tmp) / "desktop-latest"
            release_dir.mkdir()
            linux = _zip(release_dir, "Serenity-linux-x64.zip", {_LINUX: _release("25.0.5.1")})
            windows = _zip(release_dir, "Serenity-windows-x64.zip", {_WINDOWS: _release("25.0.3")})
            out, summary = Path(tmp) / "jre.cdx.json", Path(tmp) / "jre.md"
            code = release_jre.main([str(out), "--markdown", str(summary), str(linux), str(windows)])
            self.assertEqual(0, code)
            self.assertEqual(
                ["pkg:bitnami/jre@25.0.5", "pkg:bitnami/jre@25.0.3"],
                [c["purl"] for c in json.loads(out.read_text())["components"]],
            )
            self.assertIn("desktop-latest/Serenity-windows-x64.zip", summary.read_text())

    def test_a_zip_without_a_runtime_fails_rather_than_passing_silently(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bad = _zip(Path(tmp), "Serenity-linux-x64.zip", {"Serenity/lib/app/Serenity.jar": "x"})
            with redirect_stderr(io.StringIO()) as err:
                self.assertEqual(2, release_jre.main([str(Path(tmp) / "jre.cdx.json"), str(bad)]))
            self.assertIn("Serenity-linux-x64.zip", err.getvalue())

    def test_no_zips_is_an_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp, redirect_stderr(io.StringIO()):
            self.assertEqual(2, release_jre.main([str(Path(tmp) / "jre.cdx.json")]))


if __name__ == "__main__":
    unittest.main()
