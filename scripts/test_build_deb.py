#!/usr/bin/env python3
"""Checks of the Debian package and the menu entry built from the Linux app image (#2025):

    python3 -m unittest scripts.test_build_deb -v
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

from scripts import build_deb

_ROOT = Path(__file__).resolve().parent.parent
_LINUX = _ROOT / "packaging" / "linux"
_JAR_TIME = 1_700_000_001


def _stub_image(parent: Path) -> Path:
    image = parent / "Serenity"
    (image / "bin").mkdir(parents=True)
    (image / "lib" / "app").mkdir(parents=True)
    launcher = image / "bin" / "Serenity"
    launcher.write_text('#!/bin/sh\necho "started $*"\n')
    launcher.chmod(0o755)
    for name in ("LICENSE", "THIRD-PARTY-NOTICES.md", "serenity.aot"):
        (image / "lib" / "app" / name).write_text(name)
    jar = image / "lib" / "app" / "Serenity.jar"
    jar.write_text("jar")
    os.utime(jar, (_JAR_TIME, _JAR_TIME))
    build_deb.add_menu_entry(image)
    return image


class VersionTests(unittest.TestCase):
    def test_a_release_tag_is_its_own_version(self) -> None:
        self.assertEqual("1.2.0", build_deb.deb_version("v1.2.0-0-gabcdef1", "202612261200"))

    def test_versions_sort_in_the_order_the_builds_were_made(self) -> None:
        in_order = [
            build_deb.deb_version("abcdef1", "202612261200"),
            build_deb.deb_version("abcdef2", "202612271200"),
            build_deb.deb_version("v1.0.0-rc.1-0-gabcdef3", "202612281200"),
            build_deb.deb_version("v1.0.0-rc.1-4-gabcdef4", "202612291200"),
            build_deb.deb_version("v1.0.0-0-gabcdef5", "202612301200"),
            build_deb.deb_version("v1.0.0-7-gabcdef6", "202612311200"),
            build_deb.deb_version("v1.0.1-0-gabcdef7", "202701011200"),
        ]
        for older, newer in zip(in_order, in_order[1:]):
            with self.subTest(older=older, newer=newer):
                compared = subprocess.run(["dpkg", "--compare-versions", older, "lt", newer])
                self.assertEqual(0, compared.returncode)

    def test_a_describe_that_names_no_version_is_refused(self) -> None:
        with self.assertRaises(ValueError):
            build_deb.deb_version("release-1", "202612261200")


class DependencyTests(unittest.TestCase):
    def test_only_what_the_terminal_interface_needs_is_required(self) -> None:
        needs = build_deb.dependencies({"libc.so.6", "libm.so.6", "libstdc++.so.6", "libX11.so.6", "libGL.so.1"}, "2.17")
        self.assertEqual(["libc6 (>= 2.17)", "libstdc++6"], needs.depends)
        self.assertIn("libx11-6", needs.recommends)
        self.assertIn("libgl1", needs.recommends)

    def test_a_library_nobody_has_named_a_package_for_stops_the_build(self) -> None:
        with self.assertRaisesRegex(ValueError, "libnew.so.3"):
            build_deb.dependencies({"libc.so.6", "libnew.so.3"}, "2.17")


def _library(path: Path, soname: str, *needs: Path) -> Path:
    subprocess.run(
        ["gcc", "-shared", "-nostdlib", "-Wl,--no-as-needed", f"-Wl,-soname,{soname}", "-o", path, "-x", "c", "/dev/null"]
        + ["-x", "none", *needs],
        check=True,
    )
    return path


class ImageNeedsTests(unittest.TestCase):
    def setUp(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.natives = Path(directory.name) / "natives"
        self.natives.mkdir()
        self.skia = _library(self.natives / "libskia.so", "$ORIGIN/libskia.so")
        _library(self.natives / "libgpu.so", "$ORIGIN/libgpu.so", self.skia)

    def test_a_library_found_beside_the_one_that_needs_it_comes_from_no_package(self) -> None:
        self.assertEqual([], build_deb.image_needs(self.natives).depends)

    def test_a_library_missing_from_beside_the_one_that_needs_it_stops_the_build(self) -> None:
        elsewhere = self.natives / "other"
        elsewhere.mkdir()
        self.skia.rename(elsewhere / self.skia.name)
        with self.assertRaisesRegex(ValueError, "libskia.so"):
            build_deb.image_needs(self.natives)


class PackageTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory()
        cls.addClassCleanup(cls._tmp.cleanup)
        root = Path(cls._tmp.name)
        cls.package = root / "serenity.deb"
        build_deb.build(_stub_image(root), "1.2.0", "amd64", cls.package)
        cls.installed = root / "installed"
        subprocess.run(["dpkg-deb", "-x", cls.package, cls.installed], check=True)

    def _field(self, name: str) -> str:
        return subprocess.run(
            ["dpkg-deb", "-f", self.package, name], check=True, capture_output=True, text=True
        ).stdout.strip()

    def test_it_names_its_version_and_architecture(self) -> None:
        self.assertEqual(
            ("serenity", "1.2.0", "amd64"), tuple(map(self._field, ("Package", "Version", "Architecture")))
        )

    def test_the_jar_keeps_its_time_or_the_jvm_would_refuse_the_start_up_cache(self) -> None:
        self.assertEqual(_JAR_TIME, int((self.installed / "opt/serenity/lib/app/Serenity.jar").stat().st_mtime))

    def test_the_command_on_the_path_is_the_launcher(self) -> None:
        listing = subprocess.run(["dpkg-deb", "-c", self.package], check=True, capture_output=True, text=True).stdout
        self.assertIn("./usr/bin/serenity -> /opt/serenity/bin/Serenity\n", listing)

    def test_the_menu_entry_runs_that_command_with_the_files_it_was_opened_on(self) -> None:
        entry = (self.installed / "usr/share/applications/serenity.desktop").read_text()
        self.assertIn("\nExec=serenity %F\n", entry)
        self.assertTrue((self.installed / "usr/share/icons/hicolor/256x256/apps/serenity.png").is_file())

    def test_the_licence_and_notices_are_where_debian_looks(self) -> None:
        copyright_file = (self.installed / "usr/share/doc/serenity/copyright").read_text()
        self.assertIn("GPL-3", copyright_file)
        self.assertIn("/opt/serenity/lib/app/THIRD-PARTY-NOTICES.md", copyright_file)

    def test_the_zips_own_menu_entry_script_is_left_out(self) -> None:
        self.assertFalse((self.installed / "opt/serenity/install-menu-entry.sh").exists())


class MenuEntryTests(unittest.TestCase):
    _entry = _LINUX / "serenity.desktop"

    def test_it_offers_serenity_for_the_document_types_and_no_others(self) -> None:
        line = next(line for line in self._entry.read_text().splitlines() if line.startswith("MimeType="))
        self.assertEqual(
            {
                "text/markdown",
                "text/plain",
                "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
                "application/vnd.oasis.opendocument.text",
                "application/rtf",
                "text/rtf",
            },
            set(line.removeprefix("MimeType=").strip(";").split(";")),
        )

    def test_it_belongs_to_the_window_serenity_opens(self) -> None:
        self.assertIn("\nStartupWMClass=serenity\n", self._entry.read_text())

    def _run(self, image: Path, home: Path, *args: str) -> subprocess.CompletedProcess[str]:
        env = {"PATH": os.environ["PATH"], "HOME": str(home)}
        return subprocess.run(
            [image / "install-menu-entry.sh", *args], env=env, capture_output=True, text=True, check=False
        )

    def test_the_zips_script_adds_an_entry_for_where_it_was_unpacked_and_takes_it_away_again(self) -> None:
        with tempfile.TemporaryDirectory(prefix="my 100% apps ") as tmp:
            image, home = _stub_image(Path(tmp)), Path(tmp) / "home"
            home.mkdir()
            added = self._run(image, home)
            self.assertEqual(0, added.returncode, added.stderr)
            entry = home / ".local/share/applications/serenity.desktop"
            launcher = str(image / "bin" / "Serenity").replace("%", "%%")
            self.assertIn(f'\nExec="{launcher}" %F\n', entry.read_text())
            icon = home / ".local/share/icons/hicolor/256x256/apps/serenity.png"
            self.assertTrue(icon.is_file())

            removed = self._run(image, home, "--remove")
            self.assertEqual(0, removed.returncode, removed.stderr)
            self.assertFalse(entry.exists())
            self.assertFalse(icon.exists())

    def test_the_zips_script_refuses_a_place_a_menu_entry_cannot_name(self) -> None:
        with tempfile.TemporaryDirectory(prefix="my$apps") as tmp:
            image, home = _stub_image(Path(tmp)), Path(tmp) / "home"
            home.mkdir()
            result = self._run(image, home)
            self.assertNotEqual(0, result.returncode)
            self.assertIn("move", result.stderr)
            self.assertFalse((home / ".local").exists())


if __name__ == "__main__":
    unittest.main()
