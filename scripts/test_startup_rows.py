#!/usr/bin/env python3
"""Tests for bench/startup.py, which writes the startup.{cold,warm}.first_frame rows in the PerformanceBenchmarks CSV
layout, against a fake app image:

    python3 -m unittest scripts.test_startup_rows -v
"""

from __future__ import annotations

import importlib.util
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_SCRIPTS = _ROOT / "scripts"
_STARTUP = _ROOT / "bench" / "startup.py"
sys.path.insert(0, str(_SCRIPTS))

import check_perf_regression  # noqa: E402

# Logs whether the AOT cache is beside the launcher; starting without it takes longer, as a real image does.
_LAUNCHER = """#!/usr/bin/env bash
image="$(cd "$(dirname "$0")/.." && pwd)"
if [ -f "$image/lib/app/serenity.aot" ]; then echo warm >> "$image/../launches"; else echo cold >> "$image/../launches"; sleep {cold_sleep}; fi
{ready}
"""


def _image(root: Path, with_cache: bool = True, ready: bool = True, cold_sleep: float = 0.4) -> Path:
    image = root / "Serenity"
    (image / "bin").mkdir(parents=True)
    (image / "lib" / "app").mkdir(parents=True)
    launcher = image / "bin" / "Serenity"
    launcher.write_text(_LAUNCHER.format(cold_sleep=cold_sleep, ready="echo SERENITY_SMOKE_READY" if ready else "true"))
    launcher.chmod(0o755)
    if with_cache:
        (image / "lib" / "app" / "serenity.aot").write_text("cache")
    return image


def _run(*args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run([sys.executable, str(_STARTUP), *args], capture_output=True, text=True, check=False)


def _load_module():
    spec = importlib.util.spec_from_file_location("startup", _STARTUP)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.path.insert(0, str(_ROOT / "bench"))
    spec.loader.exec_module(module)
    return module


# The probe flag makes the real app print the ready line at its first frame and, once an injected key is painted, the
# interactive line. The args file shows which flags the harness passed.
_PROBE_LAUNCHER = """#!/usr/bin/env bash
image="$(cd "$(dirname "$0")/.." && pwd)"
echo "$@" >> "$image/../args"
if [ -f "$image/lib/app/serenity.aot" ]; then sleep 0.05; else sleep 0.3; fi
echo SERENITY_SMOKE_READY
if [[ " $* " == *" --startup-probe "* ]]; then
  sleep 0.1
  echo {probe_result}
fi
"""


def _probe_image(root: Path, probe_result: str = "SERENITY_PROBE_INTERACTIVE") -> Path:
    image = root / "Serenity"
    (image / "bin").mkdir(parents=True)
    (image / "lib" / "app").mkdir(parents=True)
    launcher = image / "bin" / "Serenity"
    launcher.write_text(_PROBE_LAUNCHER.format(probe_result=probe_result))
    launcher.chmod(0o755)
    (image / "lib" / "app" / "serenity.aot").write_text("cache")
    return image


class InteractiveRowsTest(unittest.TestCase):
    def test_interactive_mode_writes_first_frame_and_interactive_rows_for_both_modes(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            result = _run(str(_probe_image(root) / "bin" / "Serenity"), "2", "--interactive", "--csv", str(csv))
            self.assertEqual(result.returncode, 0, result.stderr)
            rows = check_perf_regression.parse_csv(str(csv))
            self.assertEqual(
                sorted(rows),
                [
                    "startup.cold.first_frame",
                    "startup.cold.interactive",
                    "startup.warm.first_frame",
                    "startup.warm.interactive",
                ],
            )
            for mode in ("cold", "warm"):
                self.assertGreater(rows[f"startup.{mode}.interactive"].p50_ms, rows[f"startup.{mode}.first_frame"].p50_ms)

    def test_interactive_mode_launches_with_the_probe_flag_and_the_default_mode_does_not(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            image = _probe_image(root)
            _run(str(image / "bin" / "Serenity"), "1", "--discard", "0", "--csv", str(root / "a.csv"))
            plain = (root / "args").read_text()
            (root / "args").unlink()
            _run(str(image / "bin" / "Serenity"), "1", "--discard", "0", "--interactive", "--csv", str(root / "b.csv"))
            probing = (root / "args").read_text()
            self.assertNotIn("--startup-probe", plain)
            self.assertIn("--smoke-test", plain)
            self.assertIn("--startup-probe", probing)
            self.assertIn("--safe-mode", probing)

    def test_default_mode_writes_no_interactive_rows(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            _run(str(_probe_image(root) / "bin" / "Serenity"), "1", "--csv", str(csv))
            self.assertNotIn("interactive", csv.read_text())

    def test_fails_without_writing_rows_when_the_key_is_never_painted(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            image = _probe_image(root, probe_result="SERENITY_PROBE_TIMED_OUT")
            result = _run(str(image / "bin" / "Serenity"), "1", "--discard", "0", "--interactive", "--csv", str(csv))
            self.assertNotEqual(result.returncode, 0)
            self.assertFalse(csv.exists())
            self.assertIn("interactive", result.stderr)

    def test_records_the_discarded_interactive_times_as_context_lines(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            _run(str(_probe_image(root) / "bin" / "Serenity"), "2", "--interactive", "--discard", "1", "--csv", str(csv))
            text = csv.read_text()
            self.assertIn("context,discarded_warm_interactive_ms,", text)
            self.assertIn("context,discarded_cold_interactive_ms,", text)


class StartupRowsTest(unittest.TestCase):
    def test_writes_a_cold_and_a_warm_row_the_perf_scripts_can_parse(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            result = _run(str(_image(root) / "bin" / "Serenity"), "3", "--csv", str(csv))
            self.assertEqual(result.returncode, 0, result.stderr)
            rows = check_perf_regression.parse_csv(str(csv))
            self.assertEqual(sorted(rows), ["startup.cold.first_frame", "startup.warm.first_frame"])
            self.assertGreater(rows["startup.cold.first_frame"].p50_ms, rows["startup.warm.first_frame"].p50_ms)

    def test_header_matches_the_one_the_benchmark_runner_prints(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            _run(str(_image(root) / "bin" / "Serenity"), "1", "--csv", str(csv), "--discard", "0")
            header = next(line for line in csv.read_text().splitlines() if line.startswith("name,"))
            source = (_ROOT / "src/test/scala/com/serenity/perf/BenchmarkRunner.scala").read_text()
            joined = re.sub(r'"\s*\+\s*"', "", source)
            self.assertIn(header, joined)
            self.assertEqual(
                header,
                "name,iterations,warmup_invocations,batch,min_ms,p50_ms,p95_ms,max_ms,"
                "allocation_p50_bytes,allocation_p95_bytes,retained_bytes",
            )

    def test_counts_every_timed_run_and_records_the_discarded_ones(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            result = _run(str(_image(root) / "bin" / "Serenity"), "3", "--csv", str(csv), "--discard", "2")
            self.assertEqual(result.returncode, 0, result.stderr)
            launches = (root / "launches").read_text().split()
            self.assertEqual(launches.count("warm"), 5)
            self.assertEqual(launches.count("cold"), 5)
            text = csv.read_text()
            self.assertIn("context,discarded_runs,2", text)
            warm = next(line for line in text.splitlines() if line.startswith("startup.warm.first_frame,"))
            self.assertEqual(warm.split(",")[1:4], ["3", "2", "1"])

    def test_records_the_discarded_samples_as_context_lines(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            result = _run(str(_image(root) / "bin" / "Serenity"), "3", "--csv", str(csv), "--discard", "2")
            self.assertEqual(result.returncode, 0, result.stderr)
            lines = {line.split(",")[1]: line.split(",")[2:] for line in csv.read_text().splitlines() if line.startswith("context,")}
            for mode in ("warm", "cold"):
                values = lines[f"discarded_{mode}_ms"]
                self.assertEqual(len(values), 2, values)
                self.assertTrue(all(float(value) > 0 for value in values))
            self.assertGreater(float(lines["discarded_cold_ms"][0]), float(lines["discarded_warm_ms"][0]))

    def test_discarded_samples_do_not_enter_the_rows(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            _run(str(_image(root) / "bin" / "Serenity"), "3", "--csv", str(csv), "--discard", "2")
            rows = check_perf_regression.parse_csv(str(csv))
            self.assertEqual(sorted(rows), ["startup.cold.first_frame", "startup.warm.first_frame"])
            warm = next(line for line in csv.read_text().splitlines() if line.startswith("startup.warm.first_frame,"))
            self.assertEqual(warm.split(",")[1], "3")

    def test_writes_no_discard_lines_when_nothing_is_discarded(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            _run(str(_image(root) / "bin" / "Serenity"), "2", "--csv", str(csv), "--discard", "0")
            self.assertNotIn("discarded_warm_ms", csv.read_text())

    def test_alternates_warm_and_cold_launches(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            _run(str(_image(root) / "bin" / "Serenity"), "3", "--discard", "0", "--csv", str(root / "s.csv"))
            self.assertEqual((root / "launches").read_text().split(), ["warm", "cold"] * 3)

    def test_puts_the_cache_back(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            image = _image(root)
            _run(str(image / "bin" / "Serenity"), "2", "--csv", str(root / "s.csv"))
            self.assertEqual((image / "lib" / "app" / "serenity.aot").read_text(), "cache")

    def test_refuses_an_image_without_a_cache(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            result = _run(str(_image(root, with_cache=False) / "bin" / "Serenity"), "1", "--csv", str(root / "s.csv"))
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("serenity.aot", result.stderr)
            self.assertFalse((root / "s.csv").exists())

    def test_fails_without_writing_rows_when_no_launch_reaches_a_first_frame(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "s.csv"
            result = _run(str(_image(root, ready=False) / "bin" / "Serenity"), "1", "--discard", "0", "--csv", str(csv))
            self.assertNotEqual(result.returncode, 0)
            self.assertFalse(csv.exists())

    def test_percentiles_use_the_benchmark_runners_nearest_rank(self) -> None:
        startup = _load_module()
        samples = [100.0, 200.0, 300.0, 400.0]
        self.assertEqual(startup.percentile(samples, 0.50), 200.0)
        self.assertEqual(startup.percentile(samples, 0.95), 400.0)



# Records, per launch, its flags, the home it was given, whether that home carries the probe's isolation marker, whether
# the XDG directories were left to default under it and whether the JVM was told the same home: Java reads user.home
# from the password database, not $HOME. A normal launch starts without --safe-mode, so it reads and writes its home:
# it must be a fresh one, never the real profile. Only a marked home is written to here, so the test touches no other.
# Then the document the launch was asked to open, if its last argument names a file that exists, and whether its config
# has it open the last session at launch.
_HOME_LAUNCHER = """#!/usr/bin/env bash
image="$(cd "$(dirname "$0")/.." && pwd)"
marked=no; [ -f "$HOME/.serenity-startup-probe-home" ] && marked=yes
cache=cold; [ -f "$image/lib/app/serenity.aot" ] && cache=warm
javahome=no; [[ " ${JAVA_TOOL_OPTIONS:-} " == *" -Duser.home=$HOME "* ]] && javahome=yes
last="${@: -1}"; document=none; [ -f "$last" ] && document="$last"
restores=no; grep -qx "startup.on_launch = last-session" "$HOME/.serenity/config.conf" 2>/dev/null && restores=yes
configured=no; grep -q "^config.version = " "$HOME/.serenity/config.conf" 2>/dev/null && configured=yes
echo "$cache|$*|$HOME|$marked|${XDG_CONFIG_HOME:-unset}${XDG_STATE_HOME:-unset}|$javahome|$document|$restores|$configured" >> "$image/../launches"
if [ "$marked" = yes ]; then mkdir -p "$HOME/.serenity" && echo written > "$HOME/.serenity/config.conf"; fi
echo SERENITY_SMOKE_READY
if [[ " $* " == *" --startup-probe "* ]]; then sleep 0.05; echo SERENITY_PROBE_INTERACTIVE; fi
"""


def _home_image(root: Path) -> Path:
    image = root / "Serenity"
    (image / "bin").mkdir(parents=True)
    (image / "lib" / "app").mkdir(parents=True)
    launcher = image / "bin" / "Serenity"
    launcher.write_text(_HOME_LAUNCHER)
    launcher.chmod(0o755)
    (image / "lib" / "app" / "serenity.aot").write_text("cache")
    return image


def _launches(root: Path) -> list[list[str]]:
    return [line.split("|") for line in (root / "launches").read_text().splitlines()]


class NormalLaunchRowsTest(unittest.TestCase):
    """--normal adds the launch a user makes: the trained cache, no --safe-mode, and a home of its own (#2422)."""

    def test_writes_a_normal_row_beside_the_cold_and_warm_ones(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            result = _run(str(_home_image(root) / "bin" / "Serenity"), "2", "--normal", "--csv", str(csv))
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(
                sorted(check_perf_regression.parse_csv(str(csv))),
                ["startup.cold.first_frame", "startup.normal.first_frame", "startup.warm.first_frame"],
            )

    def test_writes_no_normal_row_unless_asked(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            _run(str(_home_image(root) / "bin" / "Serenity"), "1", "--csv", str(csv))
            self.assertNotIn("normal", csv.read_text())
            self.assertEqual(len(_launches(root)), 4)

    def test_alternates_warm_cold_and_normal_launches_and_starts_the_normal_one_with_the_cache(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            _run(str(_home_image(root) / "bin" / "Serenity"), "2", "--discard", "0", "--normal", "--csv", str(root / "s.csv"))
            launches = _launches(root)
            self.assertEqual([launch[0] for launch in launches], ["warm", "cold", "warm"] * 2)
            self.assertEqual([("--safe-mode" in launch[1]) for launch in launches], [True, True, False] * 2)
            self.assertEqual({launch[1] for launch in launches[2::3]}, {"--smoke-test"})

    def test_gives_every_normal_launch_a_fresh_marked_home_and_removes_it_afterwards(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            _run(str(_home_image(root) / "bin" / "Serenity"), "3", "--discard", "0", "--normal", "--csv", str(root / "s.csv"))
            normal = _launches(root)[2::3]
            homes = [launch[2] for launch in normal]
            self.assertEqual(len(set(homes)), 3)
            self.assertNotIn(str(Path.home()), homes)
            self.assertEqual({launch[3] for launch in normal}, {"yes"})
            self.assertEqual({launch[4] for launch in normal}, {"unsetunset"})
            self.assertEqual({launch[5] for launch in normal}, {"yes"})
            self.assertFalse(any(Path(home).exists() for home in homes))

    def test_probes_a_normal_launch_without_safe_mode_when_interactive(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            result = _run(
                str(_home_image(root) / "bin" / "Serenity"), "1", "--discard", "0", "--normal", "--interactive", "--csv", str(csv)
            )
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertIn("startup.normal.interactive", check_perf_regression.parse_csv(str(csv)))
            normal = _launches(root)[2]
            self.assertEqual(normal[1], "--startup-probe " + _load_module().fixture_paths(normal[2])[0])

    def test_records_the_discarded_normal_times_as_context_lines(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            _run(str(_home_image(root) / "bin" / "Serenity"), "1", "--discard", "1", "--normal", "--csv", str(csv))
            self.assertIn("context,discarded_normal_ms,", csv.read_text())


class InteractiveDocumentTest(unittest.TestCase):
    """--interactive types its key into a document: a launch without one shows the start page, where a letter is a
    workflow shortcut and the key changes nothing (#2422)."""

    def test_probes_warm_and_cold_launches_with_a_fixture_document_open(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            _run(str(_home_image(root) / "bin" / "Serenity"), "1", "--discard", "0", "--interactive", "--csv", str(root / "s.csv"))
            fixture_paths = _load_module().fixture_paths
            for launch in _launches(root):
                document = launch[6]
                self.assertEqual(document, fixture_paths(str(Path(document).parent.parent))[0])
                self.assertEqual(launch[1], "--startup-probe --safe-mode " + document)

    def test_probes_a_normal_launch_with_a_fixture_document_in_its_own_home(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            _run(
                str(_home_image(root) / "bin" / "Serenity"), "1", "--discard", "0", "--normal", "--interactive", "--csv", str(root / "s.csv")
            )
            normal = _launches(root)[2]
            self.assertEqual(normal[6], _load_module().fixture_paths(normal[2])[0])

    def test_opens_no_document_in_a_launch_that_only_times_the_first_frame(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            _run(str(_home_image(root) / "bin" / "Serenity"), "1", "--discard", "0", "--normal", "--csv", str(root / "s.csv"))
            self.assertEqual({launch[6] for launch in _launches(root)}, {"none"})

    def test_removes_the_fixture_documents_it_wrote(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            _run(str(_home_image(root) / "bin" / "Serenity"), "2", "--discard", "0", "--interactive", "--csv", str(root / "s.csv"))
            self.assertFalse(any(Path(launch[6]).exists() for launch in _launches(root)))


class ReturningInteractiveTest(unittest.TestCase):
    """--session --interactive restores the session at launch, a setting a user can pick, so the key lands in its
    document; the returning launch of a run without --interactive is unchanged (#2422)."""

    def test_has_the_interactive_returning_launch_open_its_session_at_launch(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            _run(
                str(_home_image(root) / "bin" / "Serenity"), "1", "--discard", "0", "--session", "--interactive", "--csv", str(root / "s.csv")
            )
            priming, timed = _launches(root)[2], _launches(root)[3]
            self.assertEqual((priming[7], timed[1], timed[7]), ("no", "--startup-probe", "yes"))

    def test_leaves_the_returning_launch_of_a_first_frame_run_on_the_start_page(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            _run(str(_home_image(root) / "bin" / "Serenity"), "1", "--discard", "0", "--session", "--csv", str(root / "s.csv"))
            self.assertEqual({launch[7] for launch in _launches(root)}, {"no"})


class ReturningLaunchRowsTest(unittest.TestCase):
    """--session adds the launch a returning user makes: a normal launch into a home whose session an earlier, untimed
    launch saved after opening files there (#2422)."""

    def test_writes_a_returning_row_and_needs_nothing_else_to_be_asked(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            result = _run(str(_home_image(root) / "bin" / "Serenity"), "2", "--session", "--csv", str(csv))
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(
                sorted(check_perf_regression.parse_csv(str(csv))),
                ["startup.cold.first_frame", "startup.returning.first_frame", "startup.warm.first_frame"],
            )

    def test_primes_each_returning_home_with_an_untimed_launch_that_opens_the_fixture_files(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            _run(str(_home_image(root) / "bin" / "Serenity"), "2", "--discard", "0", "--session", "--csv", str(root / "s.csv"))
            launches = _launches(root)
            self.assertEqual([launch[0] for launch in launches], ["warm", "cold", "warm", "warm"] * 2)
            priming, timed = launches[2::4], launches[3::4]
            for prime, launch in zip(priming, timed):
                self.assertEqual(prime[2], launch[2])
                self.assertTrue(prime[1].startswith("--smoke-test "), prime[1])
                files = prime[1].split()[1:]
                self.assertTrue(files and all(file.startswith(prime[2]) for file in files), files)
                self.assertEqual(launch[1], "--smoke-test")
                self.assertEqual(launch[3], "yes")
                self.assertEqual(launch[5], "yes")
            self.assertEqual(len({launch[2] for launch in timed}), 2)
            self.assertFalse(any(Path(launch[2]).exists() for launch in timed))

    def test_probes_a_returning_launch_when_interactive(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            result = _run(
                str(_home_image(root) / "bin" / "Serenity"), "1", "--discard", "0", "--session", "--interactive", "--csv", str(csv)
            )
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertIn("startup.returning.interactive", check_perf_regression.parse_csv(str(csv)))
            launches = _launches(root)
            self.assertTrue(launches[2][1].startswith("--smoke-test "))
            self.assertEqual(launches[3][1], "--startup-probe")

class ConfiguredLaunchRowsTest(unittest.TestCase):
    """--configured adds a normal and a returning launch whose home has a config.conf, as every user who has changed a
    setting has: the app writes all of AppConfig, so it is the documented default config with a few changes. Without
    one the returning row understated a real launch by about 250 ms. The rows without a config stay as they were."""

    def _csv_rows(self, *flags: str) -> tuple[subprocess.CompletedProcess[str], list[str], list[list[str]]]:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            csv = root / "startup.csv"
            result = _run(str(_home_image(root) / "bin" / "Serenity"), "1", "--discard", "0", *flags, "--csv", str(csv))
            rows = sorted(check_perf_regression.parse_csv(str(csv))) if csv.exists() else []
            return result, rows, _launches(root) if (root / "launches").exists() else []

    def test_adds_a_configured_twin_of_the_normal_and_returning_rows_and_keeps_both(self) -> None:
        result, rows, _ = self._csv_rows("--normal", "--session", "--configured")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(
            rows,
            [
                "startup.cold.first_frame",
                "startup.normal.first_frame",
                "startup.normal_configured.first_frame",
                "startup.returning.first_frame",
                "startup.returning_configured.first_frame",
                "startup.warm.first_frame",
            ],
        )

    def test_only_the_configured_launches_start_with_a_config(self) -> None:
        _, _, launches = self._csv_rows("--normal", "--session", "--configured")
        # warm, cold, normal, (priming) returning, normal_configured, (priming) returning_configured
        self.assertEqual([launch[8] for launch in launches], ["no", "no", "no", "no", "no", "yes", "yes", "yes"])

    def test_the_configured_returning_launch_still_starts_on_the_start_page(self) -> None:
        _, _, launches = self._csv_rows("--session", "--configured")
        self.assertEqual({launch[7] for launch in launches}, {"no"})

    def test_a_configured_twin_comes_only_with_its_plain_row(self) -> None:
        _, rows, _ = self._csv_rows("--session", "--configured")
        self.assertNotIn("startup.normal_configured.first_frame", rows)
        self.assertIn("startup.returning_configured.first_frame", rows)

    def test_configured_alone_is_refused(self) -> None:
        result, rows, _ = self._csv_rows("--configured")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("--configured", result.stderr)
        self.assertEqual(rows, [])

    def test_the_config_is_the_documented_default_with_a_few_changes_to_settings_it_has(self) -> None:
        startup = _load_module()
        default = (_ROOT / "docs" / "default-config.conf").read_text()
        with tempfile.TemporaryDirectory() as home:
            startup.write_user_config(home)
            written = (Path(home) / ".serenity" / "config.conf").read_text()
        self.assertTrue(written.startswith(default))
        changes = [line for line in written[len(default):].splitlines() if line.strip()]
        self.assertGreaterEqual(len(changes), 3)
        keys = {line.split("=")[0].strip() for line in default.splitlines() if "=" in line and not line.lstrip().startswith("#")}
        for change in changes:
            with self.subTest(change=change):
                self.assertIn(change.split("=")[0].strip(), keys)


if __name__ == "__main__":
    unittest.main()
