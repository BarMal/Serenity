#!/usr/bin/env python3
"""Tests for .github/scripts/sample-linux-memory.sh, which records a Linux runner's paging, swap and CPU steal during a
test run, so a JVM stall can be told apart from a machine that paged or was not given the CPU (#3378), run against a
stand-in for /proc:

    python3 -m unittest scripts.test_sample_linux_memory -v
"""

from __future__ import annotations

import subprocess
import tempfile
import unittest
from pathlib import Path

_SCRIPT = Path(__file__).resolve().parent.parent / ".github" / "scripts" / "sample-linux-memory.sh"

_MEMINFO = """MemTotal:       16384000 kB
MemFree:          512000 kB
MemAvailable:    2048000 kB
SwapTotal:       4194304 kB
SwapFree:        3145728 kB
"""
_VMSTAT = "nr_free_pages 128000\npgmajfault 4200\npswpin 300\npswpout 900\n"
_STAT = "cpu  1000 0 500 8000 250 0 50 200 0 0\ncpu0 500 0 250 4000 125 0 25 100 0 0\n"
_SBT_CMDLINE = "java\0-Xmx6g\0-jar\0/usr/share/sbt/bin/sbt-launch.jar\0test\0"
# The command name holds a space and a parenthesis, as /proc/<pid>/stat allows: fields are counted after the last ")".
_SBT_STAT = "4242 (java (sbt) x) S 1 4242 4242 0 -1 4194560 100 0 77 0 10 5 0 0 20 0 60 0 1000 9000000000 262144 0\n"
_SBT_IO = "rchar: 999999999\nwchar: 1\nsyscr: 5\nsyscw: 1\nread_bytes: 104857600\nwrite_bytes: 0\n"
# Two mappings of one file add up; anonymous memory and pseudo-files ([heap]) are not files the disk has to read.
_SBT_SMAPS = """7f0000000000-7f0000100000 r--s 00000000 08:01 123                        /opt/jdk/lib/modules
Size:               1024 kB
Rss:                 512 kB
7f0000100000-7f0000200000 r--s 00100000 08:01 123                        /opt/jdk/lib/modules
Size:               1024 kB
Rss:                 256 kB
7f0000200000-7f0000300000 rw-p 00000000 00:00 0
Rss:                1000 kB
7f0000300000-7f0000400000 r-xp 00000000 08:01 456                        /usr/lib/libskiko linux.so
Rss:                  64 kB
7f0000400000-7f0000500000 rw-p 00000000 00:00 0                          [heap]
Rss:                2048 kB
7f0000500000-7f0000600000 r--p 00000000 08:01 789                        /usr/share/fonts/unused.ttf
Rss:                   0 kB
"""


def _proc(root: Path, with_jvm: bool = True) -> Path:
    proc = root / "proc"
    proc.mkdir()
    (proc / "meminfo").write_text(_MEMINFO)
    (proc / "vmstat").write_text(_VMSTAT)
    (proc / "stat").write_text(_STAT)
    other = proc / "17"
    other.mkdir()
    (other / "cmdline").write_text("bash\0-c\0sleep 1\0")
    (other / "stat").write_text("17 (bash) S 1 17 17 0 -1 0 0 0 5 0 0 0 0 0 20 0 1 0 1 1000 100 0\n")
    if with_jvm:
        jvm = proc / "4242"
        jvm.mkdir()
        (jvm / "cmdline").write_text(_SBT_CMDLINE)
        (jvm / "stat").write_text(_SBT_STAT)
        (jvm / "io").write_text(_SBT_IO)
        (jvm / "smaps").write_text(_SBT_SMAPS)
    return proc


def _run(arguments: list[str], proc: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["bash", str(_SCRIPT), *arguments],
        capture_output=True,
        text=True,
        env={"PATH": "/usr/bin:/bin", "SAMPLE_PROC_ROOT": str(proc), "SAMPLE_PAGE_BYTES": "4096"},
        check=True,
    )


class SampleLinuxMemoryTest(unittest.TestCase):
    def setUp(self) -> None:
        self._temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self._temporary.cleanup)
        self.root = Path(self._temporary.name)

    def test_one_sample_records_paging_swap_steal_and_the_sbt_jvm(self) -> None:
        fields = _run(["once"], _proc(self.root)).stdout.rstrip("\n").split("\t")
        self.assertEqual(15, len(fields))
        self.assertRegex(fields[0], r"^\d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ$")
        self.assertRegex(fields[1], r"^\d{10,}$")
        # MemAvailable, SwapTotal and SwapFree in MB; major faults, swap-ins, swap-outs; all CPU ticks, steal, iowait;
        # then the sbt JVM's pid, major faults, resident MB and MB read from the disk.
        self.assertEqual(
            ["2000", "4096", "3072", "4200", "300", "900", "10000", "200", "250", "4242", "77", "1024", "100"], fields[2:]
        )

    def test_a_run_before_the_jvm_starts_records_the_machine_alone(self) -> None:
        fields = _run(["once"], _proc(self.root, with_jvm=False)).stdout.rstrip("\n").split("\t")
        self.assertEqual(["-", "-", "-", "-"], fields[11:])

    def test_the_loop_appends_the_requested_number_of_samples(self) -> None:
        directory = self.root / "diag"
        _run(["loop", str(directory), "0", "3"], _proc(self.root))
        lines = (directory / "linux-mem.log").read_text().splitlines()
        self.assertEqual(3, len(lines))
        self.assertTrue(all(len(line.split("\t")) == 15 for line in lines))

    def test_a_snapshot_lists_the_resident_kb_of_each_file_the_jvm_maps(self) -> None:
        lines = _run(["maps"], _proc(self.root)).stdout.splitlines()
        rows = sorted(line.split("\t")[1:] for line in lines)
        # pid, resident KB, path, and how many mappings of the file the JVM holds: one file mapped many times reads as
        # many times its size (#3426).
        self.assertEqual(
            [["4242", "64", "/usr/lib/libskiko linux.so", "1"], ["4242", "768", "/opt/jdk/lib/modules", "2"]], rows
        )
        self.assertTrue(all(len(line.split("\t")) == 5 for line in lines))

    def test_the_loop_snapshots_the_mapped_files_every_few_samples(self) -> None:
        directory = self.root / "diag"
        proc = _proc(self.root)
        subprocess.run(
            ["bash", str(_SCRIPT), "loop", str(directory), "0", "5"],
            env={"PATH": "/usr/bin:/bin", "SAMPLE_PROC_ROOT": str(proc), "SAMPLE_PAGE_BYTES": "4096", "SAMPLE_MAPS_EVERY": "2"},
            check=True,
        )
        stamps = {line.split("\t")[0] + str(i) for i, line in enumerate((directory / "linux-maps.log").read_text().splitlines())}
        # Samples 1, 3 and 5 take a snapshot of two files each.
        self.assertEqual(6, len(stamps))

    def test_no_snapshot_before_the_jvm_starts(self) -> None:
        self.assertEqual("", _run(["maps"], _proc(self.root, with_jvm=False)).stdout)

    def test_a_machine_without_proc_records_nothing_and_does_not_fail(self) -> None:
        directory = self.root / "diag"
        result = _run(["loop", str(directory), "0", "2"], self.root / "missing")
        self.assertEqual(0, result.returncode)
        self.assertFalse((directory / "linux-mem.log").exists())


if __name__ == "__main__":
    unittest.main()
