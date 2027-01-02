#!/usr/bin/env python3
"""Unit tests for first_check_order.py:

    python3 -m unittest scripts.test_first_check_order -v
"""

from __future__ import annotations

import importlib.util
import sys
import unittest
from pathlib import Path

_SCRIPTS = Path(__file__).resolve().parent
sys.path.insert(0, str(_SCRIPTS))


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, _SCRIPTS / f"{name}.py")
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


order = _load("first_check_order")


class VerdictTest(unittest.TestCase):
    def test_ranges_that_share_a_point_overlap(self) -> None:
        self.assertTrue(order.verdict([18.0, 20.0, 25.0], [14.0, 16.0, 18.0]).overlaps)

    def test_a_row_always_slower_alone_does_not_overlap(self) -> None:
        self.assertFalse(order.verdict([28.7, 35.4, 44.7], [17.6, 21.6, 25.9]).overlaps)

    def test_a_row_always_faster_alone_does_not_overlap_either(self) -> None:
        self.assertFalse(order.verdict([10.0, 11.0], [12.0, 13.0]).overlaps)

    def test_medians_are_reported_for_each_order(self) -> None:
        result = order.verdict([15.5, 18.7, 20.1], [13.4, 15.8, 17.8])
        self.assertEqual((result.alone_median, result.after_median), (18.7, 15.8))
        self.assertIn("+2.90 ms", result.describe("row"))

    def test_an_order_with_no_launches_is_refused(self) -> None:
        with self.assertRaises(ValueError):
            order.verdict([], [1.0])


class ArgumentsTest(unittest.TestCase):
    def test_one_launch_a_side_is_refused(self) -> None:
        with self.assertRaises(SystemExit):
            order.main(["--jar", "x.jar", "--launches", "1", "--out", "/tmp/unused"])


if __name__ == "__main__":
    unittest.main()
