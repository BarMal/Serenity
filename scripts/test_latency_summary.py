import contextlib
import importlib.util
import io
import os
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
SPEC = importlib.util.spec_from_file_location("latency_summary", os.path.join(HERE, "..", "bench", "latency-summary.py"))
latency_summary = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(latency_summary)

STAGES = (
    "when_to_edt=0 edt_to_enqueue=1.00 queue=1.00 dispatch=1.00 apply=6.00 damage=1.00 frame_wait=1.00 "
    "pacing_wait=1.00 pre_render=1.00 render=12.00 publish_to_paint=1.00 paint=1.00 total=27.00"
)
SPLITS = "apply_decode=1.00 apply_typed_step=2.00 apply_placement=2.50 apply_typed_commit=3.00 render_layout=4.00 render_draw=5.00 render_flush=2.00"


def summary(lines):
    with tempfile.TemporaryDirectory() as folder:
        path = os.path.join(folder, "serenity.log")
        with open(path, "w", encoding="utf-8") as log:
            for index, line in enumerate(lines):
                log.write(f"[LATENCY] seq={index} {line} ms\n")
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            status = latency_summary.main([path])
        return status, out.getvalue()


class SplitTests(unittest.TestCase):
    def test_lists_the_split_stages_under_the_stages_and_leaves_them_out_of_the_shares(self):
        status, text = summary([f"{STAGES} {SPLITS}"] * 3)
        self.assertEqual(status, 0)
        rows = text.splitlines()
        names = [row.split()[0] for row in rows[2:]]
        self.assertEqual(names[-7:], ["apply_decode", "apply_typed_step", "apply_placement", "apply_typed_commit",
                                      "render_layout", "render_draw", "render_flush"])
        shares = [float(row.split()[-1].rstrip("%")) for row in rows[2:] if row.split()[0] in
                  ("edt_to_enqueue", "queue", "dispatch", "apply", "damage", "frame_wait", "pacing_wait",
                   "pre_render", "render", "publish_to_paint", "paint")]
        self.assertAlmostEqual(sum(shares), 100.0, delta=0.5)
        split_row = [row for row in rows if "apply_decode" in row][0]
        self.assertFalse(split_row.rstrip().endswith("%"))

    def test_lists_the_hand_over_of_a_frame_drawn_on_a_thread_of_its_own_with_the_render_splits(self):
        status, text = summary([f"{STAGES} render_flush=2.00 render_hand_over=0.40 paint_cycle=0.70"] * 3)
        self.assertEqual(status, 0)
        self.assertEqual([row.split()[0] for row in text.splitlines()[-3:]],
                         ["render_flush", "render_hand_over", "paint_cycle"])

    def test_lists_the_paint_split_under_the_stages_and_leaves_it_out_of_the_shares(self):
        status, text = summary([f"{STAGES} paint_cycle=0.70 paint_hop=0.30"] * 3)
        self.assertEqual(status, 0)
        rows = text.splitlines()
        names = [row.split()[0] for row in rows[2:]]
        self.assertEqual(names[-2:], ["paint_cycle", "paint_hop"])
        for name in ("paint_cycle", "paint_hop"):
            row = [row for row in rows if row.split()[0] == name][0]
            self.assertFalse(row.rstrip().endswith("%"))

    def test_counts_a_split_a_keystroke_does_not_carry_as_zero_so_it_shares_its_parent_s_population(self):
        # Only a batch that applied a non-typed event carries apply_event (#2794): one slow batch among twenty
        # keystrokes must not become the whole population of the split, or its p95 would exceed its parent's.
        slow = STAGES.replace("apply=6.00", "apply=20.00") + " apply_event=19.00"
        status, text = summary([STAGES] * 19 + [slow])
        self.assertEqual(status, 0)
        rows = {row.split()[0]: row.split() for row in text.splitlines()[2:]}
        apply_p95, event_p95 = float(rows["apply"][2]), float(rows["apply_event"][2])
        self.assertEqual(event_p95, 0.0)
        self.assertLessEqual(event_p95, apply_p95)
        self.assertEqual(float(rows["apply_event"][3]), 19.0)

    def test_reads_lines_without_split_fields_as_before(self):
        status, text = summary([STAGES] * 2)
        self.assertEqual(status, 0)
        self.assertNotIn("apply_decode", text)
        self.assertIn("render", text)


if __name__ == "__main__":
    unittest.main()
