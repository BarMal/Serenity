#!/usr/bin/env python3
"""Tests for .github/scripts/warm-page-cache.sh, which reads the files a test or benchmark JVM maps on first use
(Mesa's software GL above all) into the page cache before the JVM starts, so their first load is not a burst of reads
from a cold disk that stalls the JVM (#3378):

    python3 -m unittest scripts.test_warm_page_cache -v
"""

from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

_SCRIPT = Path(__file__).resolve().parent.parent / ".github" / "scripts" / "warm-page-cache.sh"


def _run(*arguments: str, env: dict[str, str] | None = None) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["bash", str(_SCRIPT), *arguments],
        capture_output=True,
        text=True,
        env={"PATH": "/usr/bin:/bin", **(env or {})},
        check=False,
    )


class WarmPageCacheTest(unittest.TestCase):
    def setUp(self) -> None:
        self._temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self._temporary.cleanup)
        self.root = Path(self._temporary.name)
        (self.root / "libLLVM.so.22").write_bytes(b"x" * 3 * 1024 * 1024)
        (self.root / "libgallium.so").write_bytes(b"y" * 1024 * 1024)

    def test_reads_the_named_files_and_logs_the_bytes_and_seconds(self) -> None:
        result = _run(str(self.root / "libLLVM.so.22"), str(self.root / "libgallium.so"))
        self.assertEqual(0, result.returncode)
        self.assertRegex(result.stdout, r"warm-page-cache: read 4\.0 MB from 2 files in \d+\.\d s")

    def test_a_file_linked_twice_is_read_once(self) -> None:
        os.link(self.root / "libgallium.so", self.root / "radeonsi_dri.so")
        os.symlink(self.root / "libgallium.so", self.root / "swrast_dri.so")
        result = _run(str(self.root / "libgallium.so"), str(self.root / "radeonsi_dri.so"), str(self.root / "swrast_dri.so"))
        self.assertRegex(result.stdout, r"read 1\.0 MB from 1 files")

    def test_missing_files_and_empty_globs_are_skipped_not_fatal(self) -> None:
        result = _run(str(self.root / "nothing-here.so"), str(self.root / "libgallium.so"), "/no/such/dir/*")
        self.assertEqual(0, result.returncode)
        self.assertRegex(result.stdout, r"read 1\.0 MB from 1 files")

    def test_an_unreadable_file_is_skipped_not_fatal(self) -> None:
        locked = self.root / "locked.so"
        locked.write_bytes(b"z" * 1024)
        locked.chmod(0)
        result = _run(str(locked), str(self.root / "libgallium.so"))
        self.assertEqual(0, result.returncode)
        self.assertIn("warm-page-cache: read", result.stdout)

    def test_the_gl_set_names_mesa_and_the_jdk(self) -> None:
        listed = _run("--list", "gl", env={"JAVA_HOME": "/opt/jdk"}).stdout
        for pattern in ("libLLVM", "libgallium", "/dri/", "libGL", "libEGL", "/opt/jdk/lib/modules", "/opt/jdk/lib/server"):
            self.assertIn(pattern, listed)

    def test_the_gl_set_names_the_toolkit_a_first_window_loads_with_it(self) -> None:
        # In the runs after the GL warm-up, the last intervals with 90-160 faults at the first GL context were GTK and
        # GLib coming in with it (#3378).
        listed = _run("--list", "gl").stdout
        for library in ("libgtk-3", "libgdk-3", "libglib-2.0", "libgio-2.0", "libgobject-2.0", "libcairo", "libX11", "libepoxy"):
            self.assertIn(library, listed)

    def test_nothing_to_read_still_says_so(self) -> None:
        result = _run("/no/such/file")
        self.assertEqual(0, result.returncode)
        self.assertRegex(result.stdout, r"read 0\.0 MB from 0 files")


if __name__ == "__main__":
    unittest.main()
