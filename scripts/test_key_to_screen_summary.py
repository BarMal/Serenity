import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "bench")
sys.path.insert(0, HERE)

import key_to_screen_summary as summary  # noqa: E402


def latency_line(backend, keys, p50, p95, unpainted=0, presented=None, key_to_screen=None):
    presented = presented or ("draw-cycle-end" if backend == "skia" else "paint-end")
    tail = "" if key_to_screen is None else f" | key_to_screen p50={key_to_screen[0]:.2f} p95={key_to_screen[1]:.2f}"
    return (
        f"[LATENCY] summary backend={backend} presented={presented} window=5.0s keys={keys} unpainted={unpainted} | "
        f"when_to_edt p50=1.00 p95=2.00 | total p50={p50:.2f} p95={p95:.2f}{tail} ms"
    )


def frame_line(backend, p50, p95):
    return (
        f"[FRAME] backend={backend} presented=paint-end window=5.0s full=10 (2.0/s) cursor=0 (0.0/s) | "
        f"render p50=2.00 p95=3.00 max=4.00 n=10 ms | input-to-paint p50={p50:.2f} p95={p95:.2f} max=9.00 n=10 ms"
    )


# The two shapes of the summary line `LatencyWindow.summaryLine` writes since it names what painted the keystrokes
# (#2489): the raster's, and the Skia layer's, which counts two sources.
STAGES = (
    "when_to_edt p50=0.00 p95=1.00 | edt_to_enqueue p50=0.02 p95=0.04 | queue p50=0.68 p95=1.16 | "
    "dispatch p50=0.26 p95=0.48 | apply p50=3.51 p95=7.49 | damage p50=1.14 p95=2.20 | frame_wait p50=2.10 p95=22.55 | "
    "pacing_wait p50=0.13 p95=0.22 | pre_render p50=0.09 p95=0.16 | render p50=8.98 p95=36.25 | "
    "publish_to_paint p50=0.03 p95=0.06 | paint p50=0.61 p95=2.47 | total p50=17.62 p95=81.35 | "
    "key_to_screen p50=18.10 p95=82.00 | apply_decode p50=0.12 p95=0.20 | apply_typed_step p50=1.53 p95=2.56 | "
    "apply_typed_commit p50=1.30 p95=2.23 | render_layout p50=0.40 p95=0.90 | render_draw p50=6.42 p95=43.27 | "
    "render_flush p50=1.78 p95=15.16 ms"
)
RASTER_PAINTED_BY = (
    "[LATENCY] summary backend=skia-raster presented=paint-end window=5.0s keys=48 unpainted=0 painted_by canvas=48 | "
    + STAGES
)
LAYER_PAINTED_BY = (
    "[LATENCY] summary backend=skia presented=draw-cycle-end window=5.0s keys=47 unpainted=1 "
    "painted_by layer=47 canvas-under-layer=3 | " + STAGES
)

# From the Stage A3 laptop run of 4 Dec (#2380, comment 7418299714), as sbt printed them.
SDL_HEADER = (
    "[info] [sdl3-key] header driver=wayland renderer=Mesa Intel(R) UHD Graphics 620 (KBL GT2) window=1480x1852px "
    "scale=2.0 injector=compositor keys=200 warmup=40 spacing_ms=5 vsync_at_open=true"
)
SDL_ROWS = [
    "[info] [sdl3-key] swap_interval=1 keys sent=200 shown=200 unpainted=0 frames=201 render_fps_target=60",
    "[info] [sdl3-key] swap_interval=1 key_to_swap p50=33.63 p95=49.26 max=59.89 n=200",
    "[info] [sdl3-key] swap_interval=1 event_pickup p50=0.63 p95=1.22 max=4.54 n=200",
    "[info] [sdl3-key] swap_interval=1 draw p50=22.04 p95=33.38 max=46.17 n=201",
    "[info] [sdl3-key] swap_interval=1 frame_wait p50=0.95 p95=1.80 max=4.05 n=200",
    "[info] [sdl3-key] swap_interval=1 render p50=22.51 p95=34.12 max=46.89 n=200",
    "[info] [sdl3-key] swap_interval=1 key_to_screen p50=33.24 p95=48.72 max=59.04 n=200",
]
SDL_SPLIT_ROWS = [
    "[info] [sdl3-key] swap_interval=1 render_layout p50=1.25 p95=2.50 max=3.00 n=200",
    "[info] [sdl3-key] swap_interval=1 render_draw p50=15.00 p95=24.00 max=30.00 n=200",
    "[info] [sdl3-key] swap_interval=1 render_flush p50=4.00 p95=6.00 max=9.00 n=200",
    "[info] [sdl3-key] swap_interval=1 render_other p50=2.00 p95=3.50 max=5.00 n=200",
]


def window_line(backend, width, height):
    return f"[WINDOW] arm=swing backend={backend} window={width}x{height}px source=xdotool"


def sdl_log(width=1480, height=1852, rows=None):
    header = SDL_HEADER.replace("window=1480x1852px", f"window={width}x{height}px")
    return [header] + (SDL_ROWS + SDL_SPLIT_ROWS if rows is None else rows)


class ParseTests(unittest.TestCase):
    def test_reads_the_total_of_a_tagged_latency_summary(self):
        window = summary.parse_latency(latency_line("skia", 12, 8.5, 14.25, unpainted=2))
        self.assertEqual(window.backend, "skia")
        self.assertEqual(window.presented, "draw-cycle-end")
        self.assertEqual((window.keys, window.unpainted), (12, 2))
        self.assertEqual((window.p50, window.p95), (8.5, 14.25))

    def test_reads_key_to_screen_when_the_summary_has_it(self):
        window = summary.parse_latency(latency_line("skia", 12, 8.5, 14.25, key_to_screen=(20.0, 50.0)))
        self.assertEqual((window.p50, window.p95), (8.5, 14.25))
        self.assertEqual((window.key_to_screen_p50, window.key_to_screen_p95), (20.0, 50.0))

    def test_an_older_summary_without_key_to_screen_is_still_read(self):
        window = summary.parse_latency(latency_line("skia", 12, 8.5, 14.25))
        self.assertEqual((window.p50, window.p95), (8.5, 14.25))
        self.assertEqual((window.key_to_screen_p50, window.key_to_screen_p95), (None, None))

    def test_ignores_a_window_without_keystrokes(self):
        line = "[LATENCY] summary backend=skia presented=draw-cycle-end window=5.0s keys=0 unpainted=0 | no keystrokes"
        self.assertIsNone(summary.parse_latency(line))

    def test_ignores_per_keystroke_lines_and_untagged_summaries(self):
        self.assertIsNone(summary.parse_latency("[LATENCY] seq=7 when_to_edt=4 total=53.00 ms"))
        untagged = "[LATENCY] summary window=5.0s keys=3 unpainted=0 | total p50=1.00 p95=2.00 ms"
        self.assertIsNone(summary.parse_latency(untagged))

    def test_reads_a_raster_summary_that_says_what_painted_its_keystrokes(self):
        window = summary.parse_latency(RASTER_PAINTED_BY)
        self.assertEqual((window.backend, window.presented), ("skia-raster", "paint-end"))
        self.assertEqual((window.keys, window.unpainted), (48, 0))
        self.assertEqual((window.p50, window.p95), (17.62, 81.35))
        self.assertEqual((window.key_to_screen_p50, window.key_to_screen_p95), (18.10, 82.00))

    def test_reads_a_layer_summary_that_names_two_paint_sources(self):
        window = summary.parse_latency(LAYER_PAINTED_BY)
        self.assertEqual((window.backend, window.presented), ("skia", "draw-cycle-end"))
        self.assertEqual((window.keys, window.unpainted), (47, 1))
        self.assertEqual((window.p50, window.p95), (17.62, 81.35))

    def test_keeps_render_and_its_split_from_a_summary(self):
        window = summary.parse_latency(RASTER_PAINTED_BY)
        self.assertEqual(window.stages["render"], (8.98, 36.25))
        self.assertEqual(window.stages["render_layout"], (0.40, 0.90))
        self.assertEqual(window.stages["render_draw"], (6.42, 43.27))
        self.assertEqual(window.stages["render_flush"], (1.78, 15.16))

    def test_reads_the_window_line_the_swing_harness_prints(self):
        self.assertEqual(summary.parse_window(window_line("skia", 1480, 1852)), ("skia", (1480, 1852)))
        self.assertIsNone(summary.parse_window("[WINDOW] arm=swing backend=skia window=unknown source=xdotool"))
        self.assertIsNone(summary.parse_window("Window ID: 123 (0x0000007b Serenity)"))

    def test_reads_an_sdl3_log_with_its_window_and_rows(self):
        run = summary.parse_sdl_log(sdl_log())
        self.assertEqual(run.window, (1480, 1852))
        self.assertEqual(run.scale, 2.0)
        self.assertEqual(run.injector, "compositor")
        self.assertEqual(run.rows[1]["key_to_swap"], (33.63, 49.26))
        self.assertEqual(run.rows[1]["render"], (22.51, 34.12))
        self.assertEqual(run.rows[1]["render_draw"], (15.00, 24.00))
        self.assertEqual(run.keys[1], (200, 200, 0))

    def test_a_file_with_no_sdl3_header_is_not_an_sdl3_log(self):
        self.assertIsNone(summary.parse_sdl_log([RASTER_PAINTED_BY, frame_line("skia", 5.0, 8.0)]))
        self.assertIsNone(summary.parse_sdl_log(SDL_ROWS))

    def test_reads_input_to_paint_of_a_tagged_frame_line(self):
        window = summary.parse_frame(frame_line("java2d", 7.5, 11.0))
        self.assertEqual((window.backend, window.p50, window.p95), ("java2d", 7.5, 11.0))

    def test_a_frame_line_without_input_to_paint_is_ignored(self):
        line = "[FRAME] backend=java2d presented=paint-end window=5.0s full=0 (0.0/s) cursor=0 (0.0/s) | no samples"
        self.assertIsNone(summary.parse_frame(line))


class SummaryTests(unittest.TestCase):
    def test_takes_the_median_of_each_runs_windows_then_the_median_of_the_runs_per_backend(self):
        run1 = [latency_line("java2d", 10, 6.0, 9.0), latency_line("java2d", 10, 8.0, 11.0), latency_line("java2d", 10, 7.0, 10.0)]
        run2 = [latency_line("java2d", 10, 9.0, 12.0)]
        run3 = [latency_line("skia", 10, 4.0, 6.0), latency_line("skia", 10, 5.0, 7.0)]
        result = summary.summarise({"a-run1": run1, "a-run2": run2, "b-run1": run3})
        java2d = result["java2d"]
        self.assertEqual((java2d.p50, java2d.p95), (8.0, 11.0))  # runs' medians 7.0 and 9.0; the median of two is 8.0
        self.assertEqual(java2d.runs, 2)
        skia = result["skia"]
        self.assertEqual((skia.p50, skia.p95), (4.5, 6.5))
        self.assertEqual(skia.presented, "draw-cycle-end")

    def test_counts_the_keystrokes_and_the_unpainted_ones(self):
        result = summary.summarise({"r": [latency_line("skia", 10, 4.0, 6.0, unpainted=1), latency_line("skia", 5, 4.0, 6.0, unpainted=2)]})
        self.assertEqual((result["skia"].keys, result["skia"].unpainted), (15, 3))

    def test_a_backend_with_no_keystroke_windows_is_not_reported(self):
        empty = "[LATENCY] summary backend=skia presented=draw-cycle-end window=5.0s keys=0 unpainted=0 | no keystrokes"
        self.assertEqual(summary.summarise({"r": [empty]}), {})

    def test_takes_key_to_screen_the_same_way_and_leaves_it_empty_for_runs_that_lack_it(self):
        with_gap = [
            latency_line("skia", 10, 4.0, 6.0, key_to_screen=(30.0, 60.0)),
            latency_line("skia", 10, 4.0, 6.0, key_to_screen=(40.0, 70.0)),
        ]
        result = summary.summarise({"a": with_gap, "b": [latency_line("java2d", 10, 6.0, 9.0)]})
        self.assertEqual((result["skia"].key_to_screen_p50, result["skia"].key_to_screen_p95), (35.0, 65.0))
        self.assertEqual((result["java2d"].key_to_screen_p50, result["java2d"].key_to_screen_p95), (None, None))

    def test_the_table_shows_key_to_screen_beside_the_total_and_dashes_where_it_is_missing(self):
        result = summary.summarise(
            {
                "a": [latency_line("skia", 10, 4.0, 6.0, key_to_screen=(30.0, 60.0))],
                "b": [latency_line("java2d", 10, 6.0, 9.0)],
            }
        )
        table = summary.table(result)
        self.assertIn("key-to-screen p50", table)
        skia_row = next(line for line in table.splitlines() if line.startswith("skia"))
        java2d_row = next(line for line in table.splitlines() if line.startswith("java2d"))
        self.assertIn("30.00", skia_row)
        self.assertIn("60.00", skia_row)
        self.assertNotIn("30.00", java2d_row)
        self.assertIn("-", java2d_row)

    def test_the_table_names_what_presented_means_for_each_backend(self):
        result = summary.summarise({"a": [latency_line("java2d", 10, 6.0, 9.0)], "b": [latency_line("skia", 10, 4.0, 6.0)]})
        table = summary.table(result)
        self.assertIn("java2d", table)
        self.assertIn("paint-end", table)
        self.assertIn("draw-cycle-end", table)
        self.assertIn("replay", table)
        self.assertIn("swap", table)
        self.assertIn("not GPU completion", table)
        self.assertNotIn("render callback", table)


class ArmTests(unittest.TestCase):
    """Both arms side by side: only at one window size, and with render split the same way for each (#2380)."""

    def swing(self, backend, size):
        line = RASTER_PAINTED_BY if backend == "skia-raster" else LAYER_PAINTED_BY
        return ([] if size is None else [window_line(backend, *size)]) + [line]

    def test_a_swing_arm_carries_its_window_and_its_render_split(self):
        arms = summary.arms({"a-run1.txt": self.swing("skia-raster", (1480, 1852))})
        self.assertEqual(len(arms), 1)
        arm = arms[0]
        self.assertEqual(arm.name, "swing skia-raster")
        self.assertEqual(arm.windows, {(1480, 1852)})
        self.assertEqual(arm.key_metric, "key_to_screen")
        self.assertEqual(arm.rows["key"], (18.10, 82.00))
        self.assertEqual(arm.rows["render"], (8.98, 36.25))
        self.assertEqual(arm.rows["render_layout"], (0.40, 0.90))
        self.assertEqual(arm.rows["render_flush"], (1.78, 15.16))

    def test_an_sdl3_arm_is_one_swap_interval_of_one_injector(self):
        arms = summary.arms({"typed-swap1.log": sdl_log()})
        self.assertEqual(len(arms), 1)
        arm = arms[0]
        self.assertEqual(arm.name, "sdl3 compositor swap=1")
        self.assertEqual(arm.windows, {(1480, 1852)})
        self.assertEqual(arm.key_metric, "key_to_swap")
        self.assertEqual(arm.rows["key"], (33.63, 49.26))
        self.assertEqual(arm.rows["render_other"], (2.00, 3.50))

    def test_sdl3_logs_of_the_same_interval_are_reduced_by_their_median(self):
        second = [row.replace("key_to_swap p50=33.63 p95=49.26", "key_to_swap p50=31.63 p95=45.26") for row in SDL_ROWS]
        arms = summary.arms({"a.log": sdl_log(), "b.log": sdl_log(rows=second)})
        self.assertEqual(len(arms), 1)
        self.assertAlmostEqual(arms[0].rows["key"][0], 32.63)
        self.assertAlmostEqual(arms[0].rows["key"][1], 47.26)

    def test_arms_at_one_size_match_to_within_a_pixel(self):
        arms = summary.arms({"s-run1.txt": self.swing("skia", (1480, 1851)), "typed.log": sdl_log()})
        check = summary.size_check(arms)
        self.assertTrue(check.matched)
        self.assertIn("1480x185", "\n".join(check.lines))
        self.assertNotIn("size_mismatch", "\n".join(check.lines))

    def test_arms_at_different_sizes_are_a_size_mismatch_that_names_each(self):
        arms = summary.arms({"s-run1.txt": self.swing("skia", (2960, 1852)), "typed.log": sdl_log()})
        check = summary.size_check(arms)
        self.assertFalse(check.matched)
        text = "\n".join(check.lines)
        self.assertIn("size_mismatch", text)
        self.assertIn("swing skia 2960x1852px", text)
        self.assertIn("sdl3 compositor swap=1 1480x1852px", text)

    def test_runs_of_one_arm_at_different_sizes_are_a_mismatch_too(self):
        runs = {"s-run1.txt": self.swing("skia", (1480, 1852)), "s-run2.txt": self.swing("skia", (1600, 1852))}
        check = summary.size_check(summary.arms(runs))
        self.assertFalse(check.matched)
        self.assertIn("size_mismatch", "\n".join(check.lines))

    def test_an_arm_whose_size_was_not_recorded_cannot_be_matched(self):
        arms = summary.arms({"s-run1.txt": self.swing("skia", None), "typed.log": sdl_log()})
        check = summary.size_check(arms)
        self.assertFalse(check.matched)
        text = "\n".join(check.lines)
        self.assertIn("size_unknown", text)
        self.assertIn("swing skia", text)
        self.assertNotIn("size_mismatch", text)

    def test_the_comparison_shows_each_arms_key_latency_and_render_split(self):
        arms = summary.arms({"s-run1.txt": self.swing("skia-raster", (1480, 1852)), "typed.log": sdl_log()})
        table = summary.comparison(arms)
        self.assertIn("render_layout", table)
        self.assertIn("render_draw", table)
        self.assertIn("render_flush", table)
        self.assertIn("render_other", table)
        swing_row = next(line for line in table.splitlines() if line.startswith("swing skia-raster"))
        sdl_row = next(line for line in table.splitlines() if line.startswith("sdl3 compositor swap=1"))
        for value in ("key_to_screen", "18.10", "82.00", "8.98", "0.40", "6.42", "1.78"):
            self.assertIn(value, swing_row)
        for value in ("key_to_swap", "33.63", "49.26", "22.51", "1.25", "15.00", "4.00", "2.00"):
            self.assertIn(value, sdl_row)

    def test_the_comparison_leaves_a_dash_where_an_arm_has_no_such_row(self):
        arms = summary.arms({"typed.log": sdl_log(rows=SDL_ROWS)})
        row = next(line for line in summary.comparison(arms).splitlines() if line.startswith("sdl3"))
        self.assertIn("22.51", row)
        self.assertIn("-", row.split("22.51", 1)[1])

    def test_the_comparison_does_not_rule_on_the_pass_bar(self):
        arms = summary.arms({"s-run1.txt": self.swing("skia", (1480, 1852)), "typed.log": sdl_log()})
        text = summary.comparison(arms).lower()
        self.assertIn("no verdict", text)
        self.assertNotIn("pass:", text)
        self.assertNotIn("fail:", text)


def key_line(seq, total, when_to_edt=0, render=10.0):
    return (
        f"2026-12-22 12:16:28.000 [io-compute-1] INFO  Main - [LATENCY] seq={seq} when_to_edt={when_to_edt} "
        f"edt_to_enqueue=0.06 queue=0.75 render={render:.2f} publish_to_paint=0.91 paint=2.00 total={total:.2f} "
        f"render_layout=1.00 render_draw=6.00 render_flush=0.50 ms"
    )


def steady_run(totals, warmup=2, backend="skia", width=1480, height=1852):
    """A steady-typing run file: `warmup` slow keys, the measured `totals`, and one slow flush key."""
    keys = [900.0] * warmup + list(totals) + [900.0]
    return [
        window_line(backend, width, height),
        f"[STEADY] backend={backend} keys={len(totals)} warmup={warmup} flush=1 spacing_ms=100 driver=wtype",
        *[key_line(seq, total) for seq, total in enumerate(keys)],
        latency_line(backend, len(keys), 500.0, 900.0, key_to_screen=(500.0, 900.0)),
    ]


class SteadyTypingTests(unittest.TestCase):
    """The Swing arm's steady-typing runs, reduced over one pool of keys as the SDL3 benchmark reduces its own."""

    def steady(self, runs):
        return [arm for arm in summary.arms(runs) if arm.steady]

    def test_pools_the_measured_keys_and_leaves_out_the_warm_up_and_the_flush(self):
        [arm] = self.steady({"a": steady_run([float(n) for n in range(1, 201)])})
        self.assertEqual(arm.name, "swing skia steady")
        self.assertEqual(arm.key_metric, "key_to_screen")
        self.assertEqual(arm.windows, {(1480, 1852)})
        self.assertEqual(arm.rows["key"], (100.0, 190.0))

    def test_takes_the_nearest_rank_as_the_apps_own_percentiles_do(self):
        [arm] = self.steady({"a": steady_run([30.0, 10.0, 20.0])})
        self.assertEqual(arm.rows["key"], (20.0, 30.0))

    def test_a_keys_latency_includes_its_way_to_the_event_thread(self):
        lines = steady_run([10.0])
        lines[4] = key_line(2, 10.0, when_to_edt=3)
        [arm] = self.steady({"a": lines})
        self.assertEqual(arm.rows["key"], (13.0, 13.0))

    def test_takes_what_render_spent_elsewhere_per_key(self):
        [arm] = self.steady({"a": steady_run([20.0])})
        self.assertEqual(arm.rows["render"], (10.0, 10.0))
        self.assertEqual(arm.rows["render_other"], (2.5, 2.5))

    def test_keeps_a_frames_hand_over_out_of_what_render_spent_elsewhere(self):
        lines = [line.replace(" render_flush=0.50 ms", " render_flush=0.50 render_hand_over=1.50 ms")
                 for line in steady_run([20.0])]
        [arm] = self.steady({"a": lines})
        self.assertEqual(arm.rows["render_hand_over"], (1.5, 1.5))
        self.assertEqual(arm.rows["render_other"], (1.0, 1.0))

    def test_reduces_several_runs_by_their_median(self):
        [arm] = self.steady({name: steady_run([total]) for name, total in (("a", 10.0), ("b", 30.0), ("c", 11.0))})
        self.assertEqual(arm.rows["key"], (11.0, 11.0))

    def test_keeps_a_steady_run_out_of_the_mixed_script_figures(self):
        mixed = {"m": [window_line("skia", 1480, 1852), latency_line("skia", 48, 17.0, 58.0, key_to_screen=(18.0, 60.0))]}
        both = {**mixed, "s": steady_run([10.0])}
        self.assertEqual(summary.summarise(both), summary.summarise(mixed))
        self.assertEqual([arm for arm in summary.arms(both) if not arm.steady], summary.arms(mixed))

    def test_the_apps_sdl_window_is_an_arm_of_its_own_set_against_the_swing_one(self):
        sdl = steady_run([20.0], backend="sdl3")
        sdl[0] = "[WINDOW] arm=app backend=sdl3 window=1480x1852px source=compositor"
        found = summary.arms({"a": sdl, "b": steady_run([25.0])})
        self.assertEqual([arm.name for arm in found if arm.steady], ["app in the SDL3 window", "swing skia steady"])
        self.assertEqual({size for arm in found for size in arm.windows}, {(1480, 1852)})
        self.assertIn(
            "app in the SDL3 window against swing skia steady: p50 -20.0%, p95 -20.0%", summary.steady_comparison(found)
        )

    def test_a_run_that_did_not_paint_every_key_is_unusable(self):
        short = steady_run([10.0, 11.0])
        del short[3]
        [fault] = summary.unusable({"s": short})
        self.assertIn("4 of 5", fault)
        self.assertEqual(summary.unusable({"s": steady_run([10.0, 11.0])}), [])


class CommandLineTests(unittest.TestCase):
    def test_prints_the_table_for_run_files(self):
        with tempfile.TemporaryDirectory() as directory:
            path = os.path.join(directory, "x-run1.txt")
            with open(path, "w") as handle:
                handle.write("\n".join([latency_line("skia", 10, 4.0, 6.0), frame_line("skia", 5.0, 8.0)]) + "\n")
            done = subprocess.run(
                [sys.executable, "-I", os.path.join(HERE, "key_to_screen_summary.py"), path],
                capture_output=True,
                text=True,
            )
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertIn("skia", done.stdout)
        self.assertIn("4.00", done.stdout)

    def run_summary(self, files):
        with tempfile.TemporaryDirectory() as directory:
            paths = []
            for name, lines in files.items():
                path = os.path.join(directory, name)
                with open(path, "w") as handle:
                    handle.write("\n".join(lines) + "\n")
                paths.append(path)
            return subprocess.run(
                [sys.executable, "-I", os.path.join(HERE, "key_to_screen_summary.py"), *paths],
                capture_output=True,
                text=True,
            )

    def test_prints_the_table_for_run_files_whose_summaries_say_what_painted(self):
        done = self.run_summary(
            {
                "x-skia-raster-1-run1.txt": [window_line("skia-raster", 1480, 1852), RASTER_PAINTED_BY],
                "x-skia-1-run1.txt": [window_line("skia", 1480, 1852), LAYER_PAINTED_BY],
            }
        )
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertIn("skia-raster", done.stdout)
        self.assertIn("17.62", done.stdout)
        self.assertIn("1480x1852px", done.stdout)

    def test_compares_the_two_arms_when_their_windows_match(self):
        done = self.run_summary(
            {"x-skia-1-run1.txt": [window_line("skia", 1480, 1852), LAYER_PAINTED_BY], "typed-swap1.log": sdl_log()}
        )
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertIn("sdl3 compositor swap=1", done.stdout)
        self.assertIn("render_layout", done.stdout)
        self.assertNotIn("size_mismatch", done.stdout)

    def test_reports_a_size_mismatch_and_does_not_compare_the_arms(self):
        done = self.run_summary(
            {"x-skia-1-run1.txt": [window_line("skia", 2960, 1852), LAYER_PAINTED_BY], "typed-swap1.log": sdl_log()}
        )
        self.assertEqual(done.returncode, 2, done.stdout + done.stderr)
        self.assertIn("size_mismatch", done.stdout)
        self.assertIn("not compared", done.stdout)
        self.assertNotIn("render_layout", done.stdout)

    def test_does_not_compare_an_sdl3_arm_with_a_swing_arm_of_unrecorded_size(self):
        done = self.run_summary({"x-skia-1-run1.txt": [LAYER_PAINTED_BY], "typed-swap1.log": sdl_log()})
        self.assertEqual(done.returncode, 2, done.stdout + done.stderr)
        self.assertIn("size_unknown", done.stdout)
        self.assertNotIn("render_layout", done.stdout)

    def test_refuses_an_sdl3_log_whose_rows_are_not_a_full_run_at_one_size(self):
        faults = [
            "[sdl3-key] swap_interval=1 keys_lost: 1 typed key(s) never arrived; these rows are not a full run",
            "[sdl3-key] size_changed: window was 3000x2000px when the run began and is 3000x1946px now; the rows are for neither",
            "[sdl3-key] swap_interval=0 failed: no presenter",
        ]
        for fault in faults:
            with self.subTest(fault=fault):
                result = self.run_summary(
                    {"x-skia-1-run1.txt": [window_line("skia", 1480, 1852), LAYER_PAINTED_BY], "sdl.log": sdl_log() + [fault]}
                )
                self.assertEqual(result.returncode, 2, result.stdout)
                self.assertIn(fault, result.stdout)
                self.assertNotIn("Arms side by side", result.stdout)

    def test_compares_steady_typing_with_steady_typing_apart_from_the_mixed_script(self):
        done = self.run_summary(
            {
                "x-skia-1-run1.txt": [window_line("skia", 1480, 1852), LAYER_PAINTED_BY],
                "x-steady-skia-1-run1.txt": steady_run([50.0, 40.0]),
                "typed-swap1.log": sdl_log(),
            }
        )
        self.assertEqual(done.returncode, 0, done.stdout + done.stderr)
        mixed, steady = done.stdout.split("Steady typing only")
        self.assertNotIn("swing skia steady", mixed.split("Arms side by side")[1])
        self.assertIn("swing skia steady", steady)
        self.assertIn("sdl3 compositor swap=1", steady)
        # 33.63 against 40, and 49.26 against 50.
        self.assertIn("sdl3 compositor swap=1 against swing skia steady: p50 -15.9%, p95 -1.5%", steady)
        self.assertNotIn("PASS", steady.upper().replace("PASS BAR", ""))

    def test_refuses_a_steady_run_that_lost_keys(self):
        short = steady_run([10.0, 11.0])
        del short[3]
        done = self.run_summary({"x-steady-skia-1-run1.txt": short, "typed-swap1.log": sdl_log()})
        self.assertEqual(done.returncode, 2, done.stdout + done.stderr)
        self.assertIn("unusable: ", done.stdout)
        self.assertNotIn("Steady typing only", done.stdout)

    def test_reads_sdl3_logs_alone(self):
        done = self.run_summary({"typed-swap1.log": sdl_log(), "typed-swap0.log": sdl_log()})
        self.assertEqual(done.returncode, 0, done.stdout + done.stderr)
        self.assertIn("sdl3 compositor swap=1", done.stdout)

    def test_fails_when_no_file_has_a_keystroke_window(self):
        with tempfile.TemporaryDirectory() as directory:
            path = os.path.join(directory, "x-run1.txt")
            with open(path, "w") as handle:
                handle.write("nothing here\n")
            done = subprocess.run(
                [sys.executable, "-I", os.path.join(HERE, "key_to_screen_summary.py"), path],
                capture_output=True,
                text=True,
            )
        self.assertNotEqual(done.returncode, 0)


if __name__ == "__main__":
    unittest.main()
