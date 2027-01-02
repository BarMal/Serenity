#!/usr/bin/env python3
"""Tests for .github/scripts/summarize-jvm-diag.sh on fixtures shaped like the CI logs:

    python3 -m unittest scripts.test_summarize_jvm_diag -v
"""

from __future__ import annotations

import subprocess
import tempfile
import unittest
from pathlib import Path

_SCRIPTS = Path(__file__).resolve().parent
_SCRIPT = _SCRIPTS.parent / ".github" / "scripts" / "summarize-jvm-diag.sh"
_FIXTURES = _SCRIPTS / "fixtures" / "jvm-diag"


def _summarize(directory: Path) -> str:
    result = subprocess.run(["bash", str(_SCRIPT), str(directory)], capture_output=True, text=True, check=True)
    return result.stdout


# A safepoint a thread kept the VM waiting 3.7 s for, as -XX:+SafepointTimeout reports it, then one reached in time.
_TIME_TO_SAFEPOINT_LOG = (
    "[2026-10-10T12:00:08.500+0000][8.500s][warning][safepoint   ] \n"
    "[2026-10-10T12:00:08.500+0000][8.500s][warning][safepoint   ] # SafepointSynchronize::begin: Timeout detected:\n"
    "[2026-10-10T12:00:08.500+0000][8.500s][warning][safepoint   ] # SafepointSynchronize::begin: Threads which did not reach the safepoint:\n"
    '[2026-10-10T12:00:08.500+0000][8.500s][warning][safepoint   ] # "pool-7-thread-3" #26 [30358] prio=5 os_prio=0 cpu=56.60ms elapsed=0.06s tid=0x00007f5150193aa0 nid=30358 runnable  [0x00007f51307f5000]\n'
    "[2026-10-10T12:00:08.500+0000][8.500s][warning][safepoint   ]    java.lang.Thread.State: RUNNABLE\n"
    "[2026-10-10T12:00:08.500+0000][8.500s][warning][safepoint   ] # SafepointSynchronize::begin: (End of list)\n"
    "[2026-10-10T12:00:09.000+0000][9.000s][info ][gc          ] GC(7) Pause Young (Mixed) (G1 Evacuation Pause) 3574M->526M(5084M) 47.089ms\n"
    '[2026-10-10T12:00:09.000+0000][9.000s][info ][safepoint   ] Safepoint "G1CollectForAllocation", Time since last: 3589551328 ns, Reaching safepoint: 3685822245 ns, At safepoint: 47180298 ns, Leaving safepoint: 44177 ns, Total: 3733046720 ns, Threads: 1 runnable, 70 total\n'
    '[2026-10-10T12:00:10.000+0000][10.000s][info ][safepoint   ] Safepoint "ICBufferFull", Time since last: 1 ns, Reaching safepoint: 150000000 ns, At safepoint: 1000000 ns, Leaving safepoint: 1 ns, Total: 151000001 ns\n'
)


# Four 5 s samples from sample-linux-memory.sh: time, epoch, MemAvailable, SwapTotal, SwapFree (MB), major faults,
# swap-ins, swap-outs, CPU ticks, steal ticks, iowait ticks, JVM pid, JVM major faults, JVM resident MB, JVM MB read
# from the disk. The machine paged hard in the interval ending 12:00:10.
_LINUX_MEM_LOG = (
    "2026-10-10T12:00:00Z\t1791633600\t3000\t4096\t4096\t100\t0\t0\t1000\t0\t0\t-\t-\t-\t-\n"
    "2026-10-10T12:00:05Z\t1791633605\t3000\t4096\t4096\t110\t0\t0\t2000\t0\t0\t4242\t0\t5000\t40\n"
    "2026-10-10T12:00:10Z\t1791633610\t900\t4096\t2596\t2110\t1000\t2000\t3000\t100\t200\t4242\t1400\t7100\t190\n"
    "2026-10-10T12:00:15Z\t1791633615\t1500\t4096\t2700\t2310\t1200\t2400\t4000\t150\t300\t4242\t1500\t6900\t200\n"
)
# Snapshots of the files the JVM maps (resident KB, mappings): lib/modules grew by 60 MB between the first two, and the
# font appeared mapped 40 times over.
_LINUX_MAPS_LOG = (
    "2026-10-10T12:00:00Z\t4242\t10240\t/opt/jdk/lib/modules\t1\n"
    "2026-10-10T12:00:00Z\t4242\t2048\t/usr/lib/libskiko.so\t3\n"
    "2026-10-10T12:00:30Z\t4242\t71680\t/opt/jdk/lib/modules\t1\n"
    "2026-10-10T12:00:30Z\t4242\t2048\t/usr/lib/libskiko.so\t3\n"
    "2026-10-10T12:00:30Z\t4242\t5120\t/usr/share/fonts/noto.ttf\t40\n"
    "2026-10-10T12:01:00Z\t4242\t71680\t/opt/jdk/lib/modules\t1\n"
    "2026-10-10T12:01:00Z\t4242\t12288\t/usr/lib/libskiko.so\t3\n"
)


class SummarizeJvmDiagTest(unittest.TestCase):
    def setUp(self) -> None:
        self.output = _summarize(_FIXTURES)

    def test_counts_pauses_over_thresholds(self) -> None:
        self.assertIn("6 logged, 2 over 100 ms, 1 over 1 s", self.output)

    def test_lists_longest_pause_first_with_cause_and_timestamp(self) -> None:
        rows = [line for line in self.output.splitlines() if line.startswith("| 1500.250")]
        self.assertEqual(["| 1500.250 | gc | Full (System.gc()) | 2026-10-10T12:00:04.000+0000 |"], rows)

    def test_reads_safepoint_total_in_milliseconds(self) -> None:
        self.assertIn("| 250.000 | safepoint | ICBufferFull | 2026-10-10T12:00:05.000+0000 |", self.output)

    def test_ignores_gc_lines_without_a_pause_duration(self) -> None:
        self.assertNotIn("G1 Evacuation Pause)\n", self.output)
        self.assertNotIn("Version", self.output)

    def test_counts_full_gcs_and_their_total_time(self) -> None:
        self.assertIn("Full GCs: 1, 1500.250 ms in total.", self.output)

    def test_reports_the_heap_left_after_each_collection(self) -> None:
        self.assertIn("Heap after a collection: smallest 3 MB, largest 5 MB, capacity 64 MB.", self.output)

    def test_heap_after_a_collection_leaves_out_remark_and_cleanup(self) -> None:
        # Remark and Cleanup free nothing: their figures are the occupancy before the next collection reclaims it, so a
        # nearly full heap there read as a nearly full live set (#3378).
        with tempfile.TemporaryDirectory() as directory:
            (Path(directory) / "gc-safepoint.log").write_text(
                "[2026-10-10T12:00:01.000+0000][1.000s][info ][gc          ] GC(1) Pause Remark 60M->60M(64M) 3.000ms\n"
                "[2026-10-10T12:00:02.000+0000][2.000s][info ][gc          ] GC(1) Pause Cleanup 61M->61M(64M) 0.200ms\n"
                "[2026-10-10T12:00:03.000+0000][3.000s][info ][gc          ] GC(2) Pause Young (Mixed) (G1 Evacuation Pause) 62M->9M(64M) 5.000ms\n"
            )
            output = _summarize(Path(directory))
        self.assertIn("Heap after a collection: smallest 9 MB, largest 9 MB, capacity 64 MB.", output)

    def test_reports_the_heap_after_full_gcs_alone(self) -> None:
        self.assertIn("Heap after a Full GC: 3 MB.", self.output)

    def test_lists_longest_stall_first(self) -> None:
        self.assertLess(self.output.index("| 2400 |"), self.output.index("| 900 |"))
        self.assertIn("| 2400 | 2026-10-10T12:00:05.100Z | 5100ms |", self.output)

    def test_no_pauses_means_no_heap_figures(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            (Path(directory) / "gc-safepoint.log").write_text("[2026-10-10T12:00:01.100+0000][1.100s][info ][gc,init] Version: 21\n")
            output = _summarize(Path(directory))
        self.assertIn("Full GCs: 0, 0.000 ms in total.", output)
        self.assertIn("Heap after a collection: none logged.", output)
        self.assertIn("Heap after a Full GC: none logged.", output)

    def test_summarises_os_memory_samples(self) -> None:
        self.assertIn("OS memory: 4 samples over 90 s.", self.output)
        self.assertIn("Lowest free memory: 8%.", self.output)
        self.assertIn("Most swap in use: 2048.00 MB.", self.output)
        self.assertIn("Swapouts: 1500 to 4200 pages (2700 during the run).", self.output)
        self.assertIn("Most memory held by the compressor: 61000 pages (953 MB at 16384 bytes a page).", self.output)

    def test_a_run_without_os_memory_samples_says_so(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            output = _summarize(Path(directory))
        self.assertIn("No OS memory samples.", output)

    def test_reports_time_to_safepoint_apart_from_the_pause_and_names_the_late_thread(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            (Path(directory) / "gc-safepoint.log").write_text(_TIME_TO_SAFEPOINT_LOG)
            output = _summarize(Path(directory))
        self.assertIn("Time to safepoint: 2 over 100 ms, 1 over 1 s.", output)
        self.assertIn(
            "| 3685.822 | 47.180 | G1CollectForAllocation | pool-7-thread-3 | 2026-10-10T12:00:09.000+0000 |", output
        )

    def test_a_safepoint_reached_in_time_names_no_thread(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            (Path(directory) / "gc-safepoint.log").write_text(_TIME_TO_SAFEPOINT_LOG)
            output = _summarize(Path(directory))
        self.assertIn("| 150.000 | 1.000 | ICBufferFull | - | 2026-10-10T12:00:10.000+0000 |", output)

    def test_reads_the_rotated_logs_too(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            (Path(directory) / "gc-safepoint.log.0").write_text(
                "[2026-10-10T12:00:01.000+0000][1.000s][info ][gc          ] GC(1) Pause Full (System.gc()) 40M->3M(64M) 400.000ms\n"
            )
            (Path(directory) / "gc-safepoint.log").write_text(
                "[2026-10-10T12:00:02.000+0000][2.000s][info ][gc          ] GC(2) Pause Young (Normal) (G1 Evacuation Pause) 20M->4M(64M) 5.000ms\n"
            )
            output = _summarize(Path(directory))
        self.assertIn("2 logged, 1 over 100 ms, 0 over 1 s", output)
        self.assertIn("Full GCs: 1, 400.000 ms in total.", output)

    def test_names_the_thread_and_frame_of_a_jvm_crash(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            (Path(directory) / "hs_err_pid8333.log").write_text(
                "#\n# A fatal error has been detected by the Java Runtime Environment:\n#\n"
                "#  SIGSEGV (0xb) at pc=0x00007f7c3d2487ed, pid=8333, tid=8334\n#\n"
                "# Problematic frame:\n# C  [libskiko-linux-x64.so+0x3a1b2c]  SkString::unref() const+0xc\n#\n"
                'Current thread (0x00007f7c2c02bfd0):  JavaThread "pool-7-thread-3"  [_thread_in_native, id=8334]\n'
            )
            output = _summarize(Path(directory))
        self.assertIn("JVM crash reports: 1.", output)
        self.assertIn(
            '| hs_err_pid8333.log | SIGSEGV | C  [libskiko-linux-x64.so+0x3a1b2c]  SkString::unref() const+0xc | JavaThread "pool-7-thread-3" |',
            output,
        )

    def test_a_run_without_a_crash_says_so(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            output = _summarize(Path(directory))
        self.assertIn("No JVM crash reports.", output)

    def test_summarises_linux_paging_swap_and_steal(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            (Path(directory) / "linux-mem.log").write_text(_LINUX_MEM_LOG)
            output = _summarize(Path(directory))
        self.assertIn("Linux memory: 4 samples over 15 s.", output)
        self.assertIn("Lowest MemAvailable: 900 MB. Most swap in use: 1500 MB of 4096 MB.", output)
        self.assertIn("Across the run: 2210 major faults, 1200 pages swapped in, 2400 swapped out; steal 5.0% and iowait 10.0% of CPU time.", output)
        self.assertIn("sbt JVM: largest resident 7100 MB, 1500 major faults.", output)

    def test_lists_the_intervals_with_the_most_major_faults_first(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            (Path(directory) / "linux-mem.log").write_text(_LINUX_MEM_LOG)
            output = _summarize(Path(directory))
        rows = [line for line in output.splitlines() if line.startswith("| 2026-10-10T12:00:")]
        self.assertEqual(
            [
                "| 2026-10-10T12:00:10Z | 2000 | 1000 | 2000 | 10.0 | 20.0 | 900 | 1400 | 150 |",
                "| 2026-10-10T12:00:15Z | 200 | 200 | 400 | 5.0 | 10.0 | 1500 | 100 | 10 |",
                "| 2026-10-10T12:00:05Z | 10 | 0 | 0 | 0.0 | 0.0 | 3000 | 0 | 40 |",
            ],
            rows,
        )

    def test_lists_the_mapped_files_that_grew_most_between_snapshots(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            (Path(directory) / "linux-mem.log").write_text(_LINUX_MEM_LOG)
            (Path(directory) / "linux-maps.log").write_text(_LINUX_MAPS_LOG)
            output = _summarize(Path(directory))
        rows = [line for line in output.splitlines() if line.startswith("| /")]
        self.assertEqual(
            [
                "| /opt/jdk/lib/modules | 60.0 | 1 → 1 | 2026-10-10T12:00:00Z | 2026-10-10T12:00:30Z |",
                "| /usr/lib/libskiko.so | 10.0 | 3 → 3 | 2026-10-10T12:00:30Z | 2026-10-10T12:01:00Z |",
                "| /usr/share/fonts/noto.ttf | 5.0 | 0 → 40 | 2026-10-10T12:00:00Z | 2026-10-10T12:00:30Z |",
            ],
            rows,
        )

    def test_reads_snapshots_written_before_they_counted_mappings(self) -> None:
        old = "".join(line.rsplit("\t", 1)[0] + "\n" for line in _LINUX_MAPS_LOG.splitlines())
        with tempfile.TemporaryDirectory() as directory:
            (Path(directory) / "linux-mem.log").write_text(_LINUX_MEM_LOG)
            (Path(directory) / "linux-maps.log").write_text(old)
            output = _summarize(Path(directory))
        self.assertIn("| /opt/jdk/lib/modules | 60.0 | - | 2026-10-10T12:00:00Z | 2026-10-10T12:00:30Z |", output)

    def test_counts_the_faults_of_each_sbt_jvm_in_turn(self) -> None:
        log = (
            "2026-10-10T12:00:00Z\t1791633600\t3000\t0\t0\t100\t0\t0\t1000\t0\t0\t11\t0\t500\n"
            "2026-10-10T12:00:05Z\t1791633605\t3000\t0\t0\t150\t0\t0\t2000\t0\t0\t11\t50\t600\n"
            "2026-10-10T12:00:10Z\t1791633610\t3000\t0\t0\t190\t0\t0\t3000\t0\t0\t22\t30\t400\n"
        )
        with tempfile.TemporaryDirectory() as directory:
            (Path(directory) / "linux-mem.log").write_text(log)
            output = _summarize(Path(directory))
        self.assertIn("sbt JVM: largest resident 600 MB, 80 major faults.", output)

    def test_a_run_without_linux_samples_says_nothing_of_them(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            output = _summarize(Path(directory))
        self.assertNotIn("Linux memory", output)

    def test_reports_what_the_page_cache_warm_up_read(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            (Path(directory) / "warm-page-cache.log").write_text("warm-page-cache: read 450.4 MB from 57 files in 9.2 s\n")
            output = _summarize(Path(directory))
        self.assertIn("warm-page-cache: read 450.4 MB from 57 files in 9.2 s", output)

    def test_missing_logs_are_reported_not_fatal(self) -> None:
        with tempfile.TemporaryDirectory() as empty:
            output = _summarize(Path(empty))
        self.assertIn("gc-safepoint.log.", output)
        self.assertIn("stalls.log.", output)


if __name__ == "__main__":
    unittest.main()
