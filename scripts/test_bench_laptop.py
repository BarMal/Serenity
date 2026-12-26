import os
import shutil
import stat
import subprocess
import tempfile
import time
import unittest

BENCH = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "bench")
LIB = os.path.join(BENCH, "bench-lib.sh")
SCRIPT = os.path.join(BENCH, "bench-laptop.sh")

FRAME = (
    "[FRAME] window=5.0s full=10 (2.0/s) cursor=0 (0.0/s) | render p50=2.00 p95=3.00 max=4.00 n=10 ms | "
    "input-to-paint p50=1.00 p95=2.00 max=3.00 n=10 ms"
)


def lib(command, env=None):
    """Runs `command` in bash with bench-lib.sh sourced."""
    merged = dict(os.environ, **(env or {}))
    return subprocess.run(
        ["bash", "-c", f'source "{LIB}"; {command}'], capture_output=True, text=True, env=merged, check=False
    )


def write(path, text):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", encoding="utf-8") as handle:
        handle.write(text)


class FindAppLogTests(unittest.TestCase):
    def test_finds_the_log_in_the_state_directory_the_app_writes_to_now(self):
        with tempfile.TemporaryDirectory() as home:
            log = os.path.join(home, ".local", "state", "serenity", "serenity.log")
            write(log, "Initial render completed\n")
            self.assertEqual(lib(f'find_app_log "{home}"').stdout.strip(), log)

    def test_falls_back_to_the_old_location(self):
        with tempfile.TemporaryDirectory() as home:
            log = os.path.join(home, ".serenity", "serenity.log")
            write(log, "Initial render completed\n")
            self.assertEqual(lib(f'find_app_log "{home}"').stdout.strip(), log)

    def test_prefers_the_state_directory_when_both_exist(self):
        with tempfile.TemporaryDirectory() as home:
            new = os.path.join(home, ".local", "state", "serenity", "serenity.log")
            write(new, "new\n")
            write(os.path.join(home, ".serenity", "serenity.log"), "old\n")
            self.assertEqual(lib(f'find_app_log "{home}"').stdout.strip(), new)

    def test_prints_nothing_and_fails_when_there_is_no_log(self):
        with tempfile.TemporaryDirectory() as home:
            result = lib(f'find_app_log "{home}"')
            self.assertNotEqual(result.returncode, 0)
            self.assertEqual(result.stdout.strip(), "")


class AcOnlineTests(unittest.TestCase):
    def test_reads_an_ac_supply_whatever_its_number(self):
        with tempfile.TemporaryDirectory() as supplies:
            write(os.path.join(supplies, "BAT0", "status"), "Full\n")
            write(os.path.join(supplies, "AC0", "online"), "1\n")
            self.assertEqual(lib("ac_online", {"BENCH_POWER_SUPPLY_DIR": supplies}).stdout.strip(), "1")

    def test_reads_a_supply_called_plain_ac(self):
        with tempfile.TemporaryDirectory() as supplies:
            write(os.path.join(supplies, "AC", "online"), "0\n")
            self.assertEqual(lib("ac_online", {"BENCH_POWER_SUPPLY_DIR": supplies}).stdout.strip(), "0")

    def test_says_unknown_when_no_ac_supply_reports(self):
        with tempfile.TemporaryDirectory() as supplies:
            write(os.path.join(supplies, "BAT0", "status"), "Full\n")
            self.assertEqual(lib("ac_online", {"BENCH_POWER_SUPPLY_DIR": supplies}).stdout.strip(), "unknown")


def fake_java(path, version_output, body="exit 1\n"):
    """A `java` that answers `-version` on stderr, as a JDK does, and otherwise runs `body`."""
    write(path, f'#!/usr/bin/env bash\nif [[ "$1" == "-version" ]]; then cat >&2 <<\'V\'\n{version_output}\nV\nexit 0; fi\n{body}')
    os.chmod(path, os.stat(path).st_mode | stat.S_IXUSR)
    return path


JDK21 = 'openjdk version "21.0.12.1" 2026-07-21\nOpenJDK Runtime Environment (build 21.0.12.1+1)'
JDK25 = (
    "Picked up JAVA_TOOL_OPTIONS: -Dsome.option=1\n"
    'openjdk version "25.0.4.1" 2026-07-21\nOpenJDK Runtime Environment (build 25.0.4.1+1)'
)


class JavaVersionTests(unittest.TestCase):
    """The jar needs JDK 25; a laptop whose default `java` is older timed out on every launch (#2380, Stage A3)."""

    def test_reads_the_major_version_past_any_line_the_jvm_prints_first(self):
        with tempfile.TemporaryDirectory() as work:
            java = fake_java(os.path.join(work, "java"), JDK25)
            self.assertEqual(lib(f'java_major "{java}"').stdout.strip(), "25")

    def test_reads_an_older_jdk(self):
        with tempfile.TemporaryDirectory() as work:
            java = fake_java(os.path.join(work, "java"), JDK21)
            self.assertEqual(lib(f'java_major "{java}"').stdout.strip(), "21")

    def test_accepts_a_jdk_of_at_least_the_version_asked_for(self):
        with tempfile.TemporaryDirectory() as work:
            java = fake_java(os.path.join(work, "java"), JDK25)
            self.assertEqual(lib(f'require_java "{java}" 25').returncode, 0)

    def test_refuses_an_older_jdk_and_says_how_to_name_another(self):
        with tempfile.TemporaryDirectory() as work:
            java = fake_java(os.path.join(work, "java"), JDK21)
            result = lib(f'require_java "{java}" 25')
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("JDK 21", result.stderr)
            self.assertIn("needs JDK 25", result.stderr)
            self.assertIn("BENCH_JAVA=", result.stderr)

    def test_refuses_a_java_that_is_not_there(self):
        result = lib('require_java /nonexistent/bin/java 25')
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("BENCH_JAVA=", result.stderr)


GEOMETRY = "Window 4194311\n  Position: 10,64 (screen: 0)\n  Geometry: 1480x1852\n"


class AppWindowTests(unittest.TestCase):
    """The run clicks, types and scrolls into the app's own window. Without a window manager, xdotool also finds the
    JVM's small internal windows, so the first one named Serenity can be a 10x10 one the input never reaches."""

    def test_picks_the_largest_window(self):
        windows = "4194305 10x10\n2097159 1024x768\n2097160 200x40\n"
        self.assertEqual(lib(f"printf '{windows}' | largest_window").stdout.strip(), "2097159")

    def test_picks_nothing_when_there_is_no_window(self):
        result = lib("printf '' | largest_window")
        self.assertEqual(result.stdout.strip(), "")
        self.assertNotEqual(result.returncode, 0)

    def test_skips_a_window_without_a_size(self):
        self.assertEqual(lib("printf '7 \\n8 30x30\\n' | largest_window").stdout.strip(), "8")


class WindowSizeTests(unittest.TestCase):
    """The Swing arm says what window it ran at, in a line bench/key_to_screen_summary.py reads (#2380)."""

    def test_takes_the_pixel_size_from_xdotools_geometry(self):
        self.assertEqual(lib(f"window_px_of_geometry '{GEOMETRY}'").stdout.strip(), "1480x1852")

    def test_gives_nothing_for_no_geometry(self):
        self.assertEqual(lib("window_px_of_geometry ''").stdout.strip(), "")

    def test_sizes_within_a_pixel_each_way_are_the_same(self):
        self.assertEqual(lib("same_window_px 1480x1852 1481x1851").returncode, 0)
        self.assertNotEqual(lib("same_window_px 1480x1852 1482x1852").returncode, 0)
        self.assertNotEqual(lib("same_window_px 1480x1852 ''").returncode, 0)

    def test_the_window_line_names_the_arm_the_backend_and_the_pixels(self):
        self.assertEqual(
            lib("window_report skia 1480x1852 ''").stdout.strip(),
            "[WINDOW] arm=swing backend=skia window=1480x1852px source=xdotool",
        )

    def test_a_run_without_a_backend_is_the_default_backend(self):
        self.assertIn("backend=default window=1480x1852px", lib("window_report '' 1480x1852 ''").stdout)

    def test_the_line_is_one_the_summary_script_reads(self):
        import sys

        sys.path.insert(0, BENCH)
        import key_to_screen_summary as summary

        line = lib("window_report skia-raster 1480x1852 ''").stdout.strip()
        self.assertEqual(summary.parse_window(line), ("skia-raster", (1480, 1852)))

    def test_an_unknown_size_is_said_and_is_not_a_size(self):
        import sys

        sys.path.insert(0, BENCH)
        import key_to_screen_summary as summary

        line = lib("window_report skia '' ''").stdout.strip()
        self.assertIn("window=unknown", line)
        self.assertIsNone(summary.parse_window(line))

    def test_a_window_of_another_size_than_the_one_asked_for_is_a_size_mismatch(self):
        out = lib("window_report skia 1480x1852 3000x2000").stdout
        self.assertIn("[WINDOW] arm=swing backend=skia window=1480x1852px", out)
        self.assertIn("size_mismatch: window is 1480x1852px, 3000x2000px was asked for", out)

    def test_a_window_of_the_size_asked_for_is_no_mismatch(self):
        self.assertNotIn("size_mismatch", lib("window_report skia 3000x2000 3000x2000").stdout)


class RunDataTests(unittest.TestCase):
    def test_a_run_with_frame_lines_has_data(self):
        with tempfile.TemporaryDirectory() as results:
            write(os.path.join(results, "x-run1.txt"), f"Launched PID 1\n{FRAME}\n")
            self.assertEqual(lib(f'runs_with_data "{results}" x').stdout.strip(), "1")

    def test_a_run_that_only_timed_out_has_none(self):
        with tempfile.TemporaryDirectory() as results:
            write(os.path.join(results, "x-run1.txt"), "Launched PID 1\nERROR: timed out waiting for initial render\n")
            write(os.path.join(results, "x-run2.txt"), "(none)\n")
            self.assertEqual(lib(f'runs_with_data "{results}" x').stdout.strip(), "0")


class KeepRunArtifactsTests(unittest.TestCase):
    def test_keeps_the_app_log_and_stdout_beside_the_run_file(self):
        with tempfile.TemporaryDirectory() as home, tempfile.TemporaryDirectory() as results:
            write(os.path.join(home, ".local", "state", "serenity", "serenity.log"), "per-key [LATENCY] line\n")
            write(os.path.join(home, "stdout.log"), "skiko long frame\n")
            result = lib(f'keep_run_artifacts "{home}" "{results}" x 2')
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            with open(os.path.join(results, "x-run2.applog"), encoding="utf-8") as kept:
                self.assertEqual(kept.read(), "per-key [LATENCY] line\n")
            with open(os.path.join(results, "x-run2.stdout"), encoding="utf-8") as kept:
                self.assertEqual(kept.read(), "skiko long frame\n")

    def test_a_run_that_never_wrote_a_log_still_succeeds(self):
        with tempfile.TemporaryDirectory() as home, tempfile.TemporaryDirectory() as results:
            result = lib(f'keep_run_artifacts "{home}" "{results}" x 1')
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertEqual(os.listdir(results), [])


class DisplayConditionsTests(unittest.TestCase):
    def fake_tools(self, work):
        fake_bin = os.path.join(work, "bin")
        os.makedirs(fake_bin)
        for name, body in (
            ("hyprctl", 'echo "Monitor eDP-1 (ID 0):"; echo "\t2880x1800@120.00000 at 0x0"; echo "\tscale: 2.00"; echo "\tfocused: yes"'),
            ("glxinfo", 'echo "OpenGL renderer string: Mesa Intel(R) UHD Graphics 620"; echo "extra"'),
        ):
            path = os.path.join(fake_bin, name)
            write(path, f"#!/usr/bin/env bash\n{body}\n")
            os.chmod(path, os.stat(path).st_mode | stat.S_IXUSR)
        return fake_bin

    def test_records_the_refresh_rate_scale_and_gpu(self):
        with tempfile.TemporaryDirectory() as work:
            fake_bin = self.fake_tools(work)
            result = lib("display_conditions", {"PATH": fake_bin + os.pathsep + os.environ["PATH"]})
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertIn("@120.00000", result.stdout)
            self.assertIn("scale: 2.00", result.stdout)
            self.assertIn("Intel(R) UHD Graphics 620", result.stdout)
            self.assertNotIn("focused", result.stdout)

    def test_says_nothing_and_succeeds_without_the_tools(self):
        with tempfile.TemporaryDirectory() as only_bash:
            os.symlink(shutil.which("bash"), os.path.join(only_bash, "bash"))
            result = lib("display_conditions", {"PATH": only_bash})
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)


class StopAppTests(unittest.TestCase):
    """stop_app ends a JVM that is still alive after the quit key, and leaves a thread dump when it will not go."""

    def fake_jcmd(self, work):
        path = os.path.join(work, "fake-jcmd")
        write(path, '#!/usr/bin/env bash\necho "JCMD-DUMP for pid $1 ($2)"\n')
        os.chmod(path, os.stat(path).st_mode | stat.S_IXUSR)
        return path

    def spawn_stubborn(self, work):
        """A process that ignores SIGTERM and answers SIGQUIT the way a JVM does, by printing a dump to its stdout."""
        out = open(os.path.join(work, "stdout.log"), "w", encoding="utf-8")
        process = subprocess.Popen(
            ["bash", "-c", 'trap "" TERM; trap "echo STDOUT-DUMP" QUIT; while true; do sleep 0.2; done'],
            stdout=out,
            stderr=subprocess.DEVNULL,
        )
        self.addCleanup(lambda: process.poll() is None and process.kill())
        return process

    def test_a_jvm_that_ignores_sigterm_is_dumped_then_killed_within_the_grace(self):
        with tempfile.TemporaryDirectory() as work, tempfile.TemporaryDirectory() as results:
            process = self.spawn_stubborn(work)
            started = time.monotonic()
            result = lib(
                f'stop_app {process.pid} "{results}" x 3',
                {"BENCH_QUIT_GRACE": "1", "BENCH_JCMD": self.fake_jcmd(work)},
            )
            elapsed = time.monotonic() - started
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertLess(elapsed, 15)
            self.assertIsNotNone(process.wait(timeout=5))
            with open(os.path.join(results, "x-run3.threads"), encoding="utf-8") as dumps:
                text = dumps.read()
            self.assertEqual(text.count("JCMD-DUMP"), 2, text)
            self.assertIn("after the quit key", text)
            self.assertIn("after SIGTERM", text)
            self.assertIn("still alive", result.stdout + result.stderr)

    def test_a_jvm_that_exits_on_sigterm_is_dumped_once_and_not_killed_hard(self):
        with tempfile.TemporaryDirectory() as work, tempfile.TemporaryDirectory() as results:
            process = subprocess.Popen(["bash", "-c", 'trap "echo STDOUT-DUMP" QUIT; while true; do sleep 0.2; done'], stdout=subprocess.DEVNULL)
            self.addCleanup(lambda: process.poll() is None and process.kill())
            result = lib(
                f'stop_app {process.pid} "{results}" x 1',
                {"BENCH_QUIT_GRACE": "5", "BENCH_JCMD": self.fake_jcmd(work)},
            )
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertIsNotNone(process.wait(timeout=5))
            with open(os.path.join(results, "x-run1.threads"), encoding="utf-8") as dumps:
                text = dumps.read()
            self.assertEqual(text.count("JCMD-DUMP"), 1, text)
            self.assertNotIn("still alive", result.stdout + result.stderr)

    def test_a_jvm_that_already_exited_is_left_alone(self):
        with tempfile.TemporaryDirectory() as work, tempfile.TemporaryDirectory() as results:
            process = subprocess.Popen(["true"])
            process.wait()
            result = lib(f'stop_app {process.pid} "{results}" x 1', {"BENCH_JCMD": self.fake_jcmd(work)})
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertEqual(os.listdir(results), [])

    def test_the_script_stops_the_app_through_it(self):
        with open(SCRIPT, encoding="utf-8") as source:
            text = source.read()
        self.assertIn('stop_app "$serenity_pid"', text)
        self.assertNotIn('kill "$serenity_pid" 2>/dev/null || true\n  wait', text)


class StatsTests(unittest.TestCase):
    def test_stats_fail_when_no_run_produced_a_frame_line(self):
        with tempfile.TemporaryDirectory() as results:
            for n in (1, 2, 3):
                write(os.path.join(results, f"x-run{n}.txt"), "ERROR: timed out waiting for initial render\n")
            result = lib(f'compute_stats "{results}" x')
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("No run produced data", result.stdout + result.stderr)

    def test_stats_pass_when_a_run_produced_frame_lines(self):
        with tempfile.TemporaryDirectory() as results:
            write(os.path.join(results, "x-run1.txt"), f"=== [FRAME] lines ===\n{FRAME}\n")
            result = lib(f'compute_stats "{results}" x')
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertIn("input-to-paint", result.stdout)


    def test_stats_report_the_stages_a_frame_and_an_apply_split_into(self):
        stages = " | ".join(
            f"{phase} p50=1.50 p95=3.00 max=4.00 n=9 ms"
            for phase in (
                "apply-decode", "apply-typed-step", "apply-event", "apply-placement", "apply-typed-commit", "apply-damage",
                "render-layout", "render-draw", "render-flush", "render-hand-over",
            )
        )
        with tempfile.TemporaryDirectory() as results:
            write(os.path.join(results, "x-run1.txt"), f"=== [FRAME] lines ===\n{FRAME} | {stages}\n")
            result = lib(f'compute_stats "{results}" x')
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            for phase in ("apply-decode", "apply-placement", "apply-typed-commit", "render-layout", "render-draw",
                          "render-flush", "render-hand-over"):
                self.assertIn(phase, result.stdout)


    def test_stats_say_what_each_phase_is_sampled_over_and_keep_cursor_frames_apart(self):
        # A phase's percentile is over its own samples: per full frame, per cursor frame, per paint, per dispatch,
        # per input or event. A sub-stage is comparable with its parent only over the same population (#2794).
        stages = " | ".join(
            f"{phase} p50=1.50 p95=3.00 max=4.00 n=9 ms"
            for phase in ("render-cursor", "render-draw", "apply-event", "paint-hop", "input-apply")
        )
        with tempfile.TemporaryDirectory() as results:
            write(os.path.join(results, "x-run1.txt"), f"=== [FRAME] lines ===\n{FRAME} | {stages}\n")
            result = lib(f'compute_stats "{results}" x')
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            rows = {line.split()[0]: line for line in result.stdout.splitlines() if line.strip()}
            self.assertTrue(rows["render-cursor"].rstrip().endswith("per cursor frame"), rows["render-cursor"])
            self.assertTrue(rows["render-draw"].rstrip().endswith("per full frame"), rows["render-draw"])
            self.assertTrue(rows["apply-event"].rstrip().endswith("per input or event"), rows["apply-event"])
            self.assertTrue(rows["paint-hop"].rstrip().endswith("per paint"), rows["paint-hop"])
            self.assertTrue(rows["input-apply"].rstrip().endswith("per dispatch"), rows["input-apply"])

    def test_stats_report_the_two_parts_of_the_layers_paint(self):
        stages = " | ".join(f"{phase} p50=1.50 p95=3.00 max=4.00 n=9 ms" for phase in ("paint-cycle", "paint-hop"))
        with tempfile.TemporaryDirectory() as results:
            write(os.path.join(results, "x-run1.txt"), f"=== [FRAME] lines ===\n{FRAME} | {stages}\n")
            result = lib(f'compute_stats "{results}" x')
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            for phase in ("paint-cycle", "paint-hop"):
                self.assertIn(phase, result.stdout)


class QuitSequenceTests(unittest.TestCase):
    """What bench-laptop.sh records around the final quit, on top of stop_app's bounded stop (#2507)."""

    def _quit_section(self):
        with open(SCRIPT, encoding="utf-8") as handle:
            text = handle.read()
        return text[text.index('echo "[$(date +%T)] Quitting"') :]

    def test_the_output_says_how_the_quit_key_was_sent_and_whether_the_modal_appeared(self):
        section = self._quit_section()
        self.assertIn("Quit key:", section)
        self.assertIn("STATE MODAL", section)

    def test_a_hang_is_reported_and_keeps_the_app_logs_next_to_the_dump(self):
        section = self._quit_section()
        self.assertIn("after SIGTERM", section)
        self.assertIn('hang_prefix="$RESULTS_DIR/${LABEL}-run${run_n}-hang"', section)
        self.assertIn('"$hang_prefix.stdout.log"', section)
        self.assertIn('"$hang_prefix.app.log"', section)
        self.assertIn("HUNG:", section)

    def test_the_stop_goes_through_the_bounded_stop_app_and_never_an_unbounded_wait(self):
        section = self._quit_section().split("# Collect FRAME lines")[0]
        self.assertIn('stop_app "$serenity_pid"', section)
        self.assertNotIn('wait "$serenity_pid"', section)


class WholeScriptTests(unittest.TestCase):
    def test_exits_non_zero_when_every_launch_fails(self):
        with tempfile.TemporaryDirectory() as work:
            fake_bin = os.path.join(work, "bin")
            os.makedirs(fake_bin)
            java = os.path.join(fake_bin, "java")
            write(java, '#!/usr/bin/env bash\nif [[ "$1" == "-version" ]]; then echo "openjdk 25" >&2; exit 0; fi\nexit 1\n')
            os.chmod(java, os.stat(java).st_mode | stat.S_IXUSR)
            jar = os.path.join(work, "Serenity.jar")
            write(jar, "not a jar\n")
            # A copy of bench/ with a lorem file, so the script's results land in the temp directory.
            bench = os.path.join(work, "bench")
            os.makedirs(bench)
            for name in ("bench-laptop.sh", "bench-lib.sh"):
                with open(os.path.join(BENCH, name), encoding="utf-8") as source:
                    write(os.path.join(bench, name), source.read())
            write(os.path.join(bench, "lorem-bench.txt"), "lorem\n")
            env = dict(os.environ, PATH=fake_bin + os.pathsep + os.environ["PATH"], BENCH_RUN_PAUSE="0")
            result = subprocess.run(
                ["bash", os.path.join(bench, "bench-laptop.sh"), jar, "t"],
                capture_output=True,
                text=True,
                env=env,
                check=False,
            )
            self.assertNotEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertIn("No run produced data", result.stdout + result.stderr)


    def run_script(self, work, java_body, extra_env=None):
        fake_bin = os.path.join(work, "bin")
        os.makedirs(fake_bin)
        java = os.path.join(fake_bin, "java")
        write(java, "#!/usr/bin/env bash\n" + java_body)
        os.chmod(java, os.stat(java).st_mode | stat.S_IXUSR)
        jar = os.path.join(work, "Serenity.jar")
        write(jar, "not a jar\n")
        bench = os.path.join(work, "bench")
        os.makedirs(bench)
        for name in ("bench-laptop.sh", "bench-lib.sh"):
            with open(os.path.join(BENCH, name), encoding="utf-8") as source:
                write(os.path.join(bench, name), source.read())
        write(os.path.join(bench, "lorem-bench.txt"), "lorem\n")
        env = dict(os.environ, PATH=fake_bin + os.pathsep + os.environ["PATH"], BENCH_RUN_PAUSE="0", **(extra_env or {}))
        subprocess.run(
            ["bash", os.path.join(bench, "bench-laptop.sh"), jar, "t"], capture_output=True, text=True, env=env, check=False
        )
        return os.path.join(bench, "bench-results")

    def test_passes_bench_java_opts_to_the_jvm_and_records_them(self):
        with tempfile.TemporaryDirectory() as work:
            args_file = os.path.join(work, "args.txt")
            results = self.run_script(
                work,
                f'if [[ "$1" == "-version" ]]; then echo "openjdk 25" >&2; exit 0; fi\nprintf "%s\\n" "$@" > "{args_file}"\nexit 1\n',
                {"BENCH_JAVA_OPTS": "-Xlog:gc:file=/tmp/gc.log -Dskiko.fps.longFrames.show=true"},
            )
            with open(args_file, encoding="utf-8") as handle:
                args = handle.read().splitlines()
            self.assertIn("-Xlog:gc:file=/tmp/gc.log", args)
            self.assertIn("-Dskiko.fps.longFrames.show=true", args)
            self.assertLess(args.index("-Xlog:gc:file=/tmp/gc.log"), args.index("-jar"))
            with open(os.path.join(results, "t-conditions.txt"), encoding="utf-8") as handle:
                self.assertIn("Java options: -Xlog:gc:file=/tmp/gc.log -Dskiko.fps.longFrames.show=true", handle.read())

    def test_keeps_stdout_of_a_launch_that_died(self):
        with tempfile.TemporaryDirectory() as work:
            results = self.run_script(
                work,
                'if [[ "$1" == "-version" ]]; then echo "openjdk 25" >&2; exit 0; fi\necho "skiko says hello"\nexit 1\n',
            )
            with open(os.path.join(results, "t-run1.stdout"), encoding="utf-8") as handle:
                self.assertIn("skiko says hello", handle.read())


class DrivenRunTests(unittest.TestCase):
    """bench-laptop.sh run whole against a pretend JVM and a pretend xdotool, with `sleep` cut short."""

    APP = (
        'printf "%s\\n" "$@" > "$WORK/java.args"\n'
        'home=""\n'
        'for arg in "$@"; do case "$arg" in -Duser.home=*) home="${arg#-Duser.home=}";; esac; done\n'
        'mkdir -p "$home/.local/state/serenity"\n'
        'echo "Initial render completed, starting main loop" > "$home/.local/state/serenity/serenity.log"\n'
        'echo "[FRAME] window=5.0s full=10 (2.0/s) cursor=0 (0.0/s) | render p50=2.00 p95=3.00 max=4.00 n=10 ms | '
        'input-to-paint p50=1.00 p95=2.00 max=3.00 n=10 ms" >> "$home/.local/state/serenity/serenity.log"\n'
        # Each key wtype types is painted and traced, less any FAKE_LOST_KEYS.
        'while [[ ! -e "$WORK/typed" ]]; do /bin/sleep 0.02; done\n'
        'for ((i = 0; i < $(cat "$WORK/typed") - ${FAKE_LOST_KEYS:-0}; i++)); do echo "[LATENCY] seq=$i when_to_edt=0 total=9.00 ms"; '
        'done >> "$home/.local/state/serenity/serenity.log"\n'
        'rm "$WORK/typed"\n'
        "exec /bin/sleep 600\n"
    )

    def run_script(self, work, env=None, java_version=JDK25, java_name="java", backend="skia"):
        fake_bin = os.path.join(work, "bin")
        os.makedirs(fake_bin)
        fake_java(os.path.join(fake_bin, java_name), java_version, self.APP)
        state = os.path.join(work, "geometry")
        write(state, "1480x1852")
        xdotool = (
            "#!/usr/bin/env bash\n"
            f'state="{state}"\n'
            f'echo "$*" >> "{work}/xdotool.calls"\n'
            'case "$1" in\n'
            "  search) echo 4194311 ;;\n"
            "  getwindowname) echo Serenity ;;\n"
            '  getwindowgeometry) echo "Window 4194311"; echo "  Position: 10,64 (screen: 0)"; echo "  Geometry: $(cat "$state")" ;;\n'
            '  windowsize) if [[ -n "${FAKE_XDOTOOL_RESIZES:-}" ]]; then echo "$3x$4" > "$state"; fi ;;\n'
            "esac\n"
        )
        wtype = (
            "#!/usr/bin/env bash\n"
            f'echo "$*" >> "{work}/wtype.calls"\n'
            f'text="${{@: -1}}"; echo "${{#text}}" > "{work}/typed.new"; mv "{work}/typed.new" "{work}/typed"\n'
            "/bin/sleep 0.5\n"
        )
        hyprctl = (
            "#!/usr/bin/env bash\n"
            'if [[ "$1" == monitors ]]; then echo \'[{"id": 1, "scale": 1.0}, {"id": 0, "scale": 2.0}]\'; exit; fi\n'
            'echo "{\\"title\\": \\"${FAKE_FOCUSED:-Serenity}\\", \\"size\\": [740, 926], \\"monitor\\": 0}"\n'
        )
        for name, body in (
            ("xdotool", xdotool),
            ("wtype", wtype),
            ("hyprctl", hyprctl),
            ("wmctrl", "#!/usr/bin/env bash\n"),
            ("sleep", "#!/usr/bin/env bash\nexec /bin/sleep 0.01\n"),
        ):
            path = os.path.join(fake_bin, name)
            write(path, body)
            os.chmod(path, os.stat(path).st_mode | stat.S_IXUSR)
        jar = os.path.join(work, "Serenity.jar")
        write(jar, "not a jar\n")
        bench = os.path.join(work, "bench")
        os.makedirs(bench)
        for name in ("bench-laptop.sh", "bench-lib.sh"):
            with open(os.path.join(BENCH, name), encoding="utf-8") as source:
                write(os.path.join(bench, name), source.read())
        write(os.path.join(bench, "lorem-bench.txt"), "lorem\n")
        merged = dict(
            os.environ, WORK=work, PATH=fake_bin + os.pathsep + os.environ["PATH"], BENCH_RUN_PAUSE="0", BENCH_QUIT_GRACE="5", BENCH_JCMD="/nonexistent/jcmd"
        )
        merged.update(env or {})
        result = subprocess.run(
            ["bash", os.path.join(bench, "bench-laptop.sh"), jar, "t", backend], capture_output=True, text=True, env=merged, check=False
        )
        return result, os.path.join(bench, "bench-results")

    def read(self, path):
        with open(path, encoding="utf-8") as handle:
            return handle.read()

    def test_each_run_file_says_what_window_the_run_had(self):
        with tempfile.TemporaryDirectory() as work:
            result, results = self.run_script(work)
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            for run in (1, 2, 3):
                self.assertIn(
                    "[WINDOW] arm=swing backend=skia window=1480x1852px source=xdotool",
                    self.read(os.path.join(results, f"t-run{run}.txt")),
                )
            self.assertNotIn("size_mismatch", self.read(os.path.join(results, "t-run1.txt")))
            self.assertNotIn("windowsize", self.read(os.path.join(work, "xdotool.calls")))

    def test_a_window_size_asked_for_is_asked_of_the_window_manager_and_the_result_reported(self):
        with tempfile.TemporaryDirectory() as work:
            result, results = self.run_script(work, {"BENCH_WINDOW_PX": "1600x1000", "FAKE_XDOTOOL_RESIZES": "1"})
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertIn("windowsize 4194311 1600 1000", self.read(os.path.join(work, "xdotool.calls")))
            run = self.read(os.path.join(results, "t-run1.txt"))
            self.assertIn("[WINDOW] arm=swing backend=skia window=1600x1000px", run)
            self.assertNotIn("size_mismatch", run)
            self.assertIn("Window size asked for: 1600x1000", self.read(os.path.join(results, "t-conditions.txt")))

    def test_a_window_manager_that_keeps_its_own_size_is_reported_as_a_mismatch(self):
        with tempfile.TemporaryDirectory() as work:
            result, results = self.run_script(work, {"BENCH_WINDOW_PX": "3000x2000"})
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            run = self.read(os.path.join(results, "t-run1.txt"))
            self.assertIn("[WINDOW] arm=swing backend=skia window=1480x1852px", run)
            self.assertIn("size_mismatch: window is 1480x1852px, 3000x2000px was asked for", run)

    def test_a_strict_size_stops_everything_at_the_first_wrong_window_before_any_key(self):
        with tempfile.TemporaryDirectory() as work:
            result, results = self.run_script(work, {"BENCH_WINDOW_PX": "3000x1946", "BENCH_WINDOW_STRICT": "1"})
            self.assertEqual(result.returncode, 3, result.stdout + result.stderr)
            self.assertIn("size_mismatch: window is 1480x1852px, 3000x1946px was asked for", result.stdout)
            self.assertFalse(os.path.exists(os.path.join(results, "t-run2.txt")))
            calls = self.read(os.path.join(work, "xdotool.calls"))
            self.assertNotIn("type ", calls)
            self.assertNotIn("click", calls)

    def test_a_size_only_run_reports_the_window_of_one_launch_and_types_nothing(self):
        with tempfile.TemporaryDirectory() as work:
            result, results = self.run_script(work, {"BENCH_SIZE_ONLY": "1"})
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertIn("[WINDOW] arm=swing backend=skia window=1480x1852px", self.read(os.path.join(results, "t-run1.txt")))
            self.assertFalse(os.path.exists(os.path.join(results, "t-run2.txt")))
            self.assertNotIn("type ", self.read(os.path.join(work, "xdotool.calls")))

    def test_bench_runs_sets_how_many_launches_there_are(self):
        with tempfile.TemporaryDirectory() as work:
            result, results = self.run_script(work, {"BENCH_RUNS": "1"})
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertTrue(os.path.exists(os.path.join(results, "t-run1.txt")))
            self.assertFalse(os.path.exists(os.path.join(results, "t-run2.txt")))

    def test_a_steady_run_types_the_sdl3_arms_keys_the_same_way_and_nothing_else(self):
        with tempfile.TemporaryDirectory() as work:
            result, results = self.run_script(work, {"BENCH_STEADY": "1", "BENCH_RUNS": "1"})
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            typed = self.read(os.path.join(work, "wtype.calls"))
            self.assertRegex(typed, r"^-s 1000 -d 100 -- the quick brown fox [a-z ]*\n$")
            self.assertEqual(len(typed.split(" -- ")[1].rstrip("\n")), 241)
            calls = self.read(os.path.join(work, "xdotool.calls"))
            self.assertNotIn("type ", calls)
            self.assertNotIn("key ", calls)
            run = self.read(os.path.join(results, "t-run1.txt"))
            self.assertIn("[STEADY] backend=skia keys=200 warmup=40 flush=1 spacing_ms=100 driver=wtype", run)
            self.assertEqual(run.count("[LATENCY] seq="), 241)

    def run_sdl(self, work, **env):
        os.makedirs(os.path.join(work, "sdl"))
        write(os.path.join(work, "sdl", "libSDL3.so.0"), "")
        settings = {"SDL3_LIB_DIR": os.path.join(work, "sdl"), "BENCH_STEADY": "1", "BENCH_RUNS": "1"}
        settings["FAKE_FOCUSED"] = "lorem-bench.txt \u2014 Serenity"
        return self.run_script(work, {**settings, **env}, backend="sdl3")

    def test_the_sdl_window_is_typed_into_like_the_swing_one_without_an_x_tool(self):
        with tempfile.TemporaryDirectory() as work:
            result, results = self.run_sdl(work)
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertFalse(os.path.exists(os.path.join(work, "xdotool.calls")))
            run = self.read(os.path.join(results, "t-run1.txt"))
            # Hyprland gives the window in logical pixels: 740x926 on a monitor at scale 2.
            self.assertIn("[WINDOW] arm=app backend=sdl3 window=1480x1852px source=compositor", run)
            self.assertIn("[STEADY] backend=sdl3 keys=200 warmup=40 flush=1 spacing_ms=100 driver=wtype", run)
            self.assertEqual(run.count("[LATENCY] seq="), 241)
            launched = self.read(os.path.join(work, "java.args"))
            self.assertIn("--window-host=sdl3", launched)
            self.assertIn(f"-Dserenity.sdl3.library.path={os.path.join(work, 'sdl')}", launched)
            self.assertNotIn("--renderer", launched)

    def test_the_sdl_window_must_have_the_size_asked_for_when_that_is_strict(self):
        with tempfile.TemporaryDirectory() as work:
            result, results = self.run_sdl(work, BENCH_WINDOW_PX="3000x1946", BENCH_WINDOW_STRICT="1")
            self.assertEqual(result.returncode, 3, result.stdout + result.stderr)
            self.assertIn("size_mismatch: window is 1480x1852px", self.read(os.path.join(results, "t-run1.txt")))
            self.assertFalse(os.path.exists(os.path.join(work, "wtype.calls")))

    def test_nothing_is_typed_when_the_sdl_window_does_not_have_the_focus(self):
        with tempfile.TemporaryDirectory() as work:
            result, _ = self.run_sdl(work, FAKE_FOCUSED="a terminal")
            self.assertNotEqual(result.returncode, 0, result.stdout)
            self.assertIn("the focused window is 'a terminal'", result.stdout)
            self.assertFalse(os.path.exists(os.path.join(work, "wtype.calls")))

    def test_the_sdl_window_is_refused_what_only_x_tools_can_do_or_no_library(self):
        for env, message in (({"BENCH_STEADY": ""}, "BENCH_STEADY"), ({"SDL3_LIB_DIR": "/nonexistent"}, "SDL3_LIB_DIR")):
            with self.subTest(env=env), tempfile.TemporaryDirectory() as work:
                result, _ = self.run_sdl(work, **env)
                self.assertEqual(result.returncode, 1, result.stdout)
                self.assertIn(message, result.stderr)
                self.assertFalse(os.path.exists(os.path.join(work, "java.args")))

    def test_a_steady_run_that_lost_a_key_fails_and_says_so(self):
        with tempfile.TemporaryDirectory() as work:
            result, _ = self.run_script(work, {"BENCH_STEADY": "1", "BENCH_RUNS": "1", "FAKE_LOST_KEYS": "1"})
            self.assertNotEqual(result.returncode, 0, result.stdout)
            self.assertIn("240 of 241", result.stdout)

    def test_a_steady_run_types_nothing_into_another_window(self):
        with tempfile.TemporaryDirectory() as work:
            result, _ = self.run_script(work, {"BENCH_STEADY": "1", "BENCH_RUNS": "1", "FAKE_FOCUSED": "a terminal"})
            self.assertNotEqual(result.returncode, 0, result.stdout)
            self.assertIn("a terminal", result.stdout)
            self.assertFalse(os.path.exists(os.path.join(work, "wtype.calls")))

    def test_a_window_size_it_cannot_read_stops_the_script_before_any_launch(self):
        with tempfile.TemporaryDirectory() as work:
            result, results = self.run_script(work, {"BENCH_WINDOW_PX": "big"})
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("BENCH_WINDOW_PX", result.stderr)
            self.assertFalse(os.path.exists(os.path.join(results, "t-run1.txt")))

    def test_a_jdk_older_than_25_stops_the_script_before_any_launch(self):
        with tempfile.TemporaryDirectory() as work:
            result, results = self.run_script(work, java_version=JDK21)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("needs JDK 25", result.stderr)
            self.assertIn("BENCH_JAVA=", result.stderr)
            self.assertFalse(os.path.exists(os.path.join(results, "t-run1.txt")))

    def test_bench_java_names_the_jvm_that_is_launched_and_recorded(self):
        with tempfile.TemporaryDirectory() as work:
            older = os.path.join(work, "older")
            os.makedirs(older)
            fake_java(os.path.join(older, "java"), JDK21)
            jdk25 = os.path.join(work, "bin", "java25")
            result, results = self.run_script(
                work, {"BENCH_JAVA": jdk25, "PATH": older + os.pathsep + os.path.join(work, "bin") + os.pathsep + os.environ["PATH"]}, java_name="java25"
            )
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            conditions = self.read(os.path.join(results, "t-conditions.txt"))
            self.assertIn(f"Java: {jdk25}", conditions)
            self.assertIn('version "25.0.4.1"', conditions)
            self.assertIn("[WINDOW] arm=swing", self.read(os.path.join(results, "t-run1.txt")))


if __name__ == "__main__":
    unittest.main()
