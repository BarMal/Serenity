#!/usr/bin/env python3
"""Tests for scripts/skia_exposure.py on synthetic pages of the Chrome Releases feed:

    python3 -m unittest scripts.test_skia_exposure -v
"""

from __future__ import annotations

import datetime
import io
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path
from typing import Any

from scripts import skia_exposure as exposure

_SNAPSHOT = datetime.datetime(2026, 11, 17, 15, 57, 19, tzinfo=datetime.timezone(datetime.timedelta(hours=1)))


def _fix(severity: str, cve: str, what: str) -> str:
    # Shaped like the posts: the bounty and the bug number in brackets, spaced, then severity and CVE.
    return f"<li>[ N/A ][ 4{cve[-5:]} ] {severity} {cve}: {what}. Reported by Google on 2026-10-29</li>"


def _post(published: str, version: str, *fixes: str, title: str = "Stable Channel Update for Desktop") -> dict[str, Any]:
    body = f"<p>The Stable channel has been updated to {version} for Linux.</p><ul>{''.join(fixes)}</ul>"
    return {
        "title": {"$t": title},
        "published": {"$t": published},
        "content": {"$t": body},
        "link": [{"rel": "alternate", "href": f"https://chromereleases.googleblog.com/{published[:10]}.html"}],
    }


def _page(*posts: dict[str, Any]) -> dict[str, Any]:
    return {"feed": {"entry": list(posts)}}


_FIRST_158 = _post("2026-11-17T10:00:00.000-08:00", "158.0.8127.107", _fix("High", "CVE-2026-131013", "Buffer overflow in Skia"))
_RESPIN_158 = _post(
    "2026-12-01T10:00:00.000-08:00",
    "158.0.8127.150",
    _fix("Critical", "CVE-2026-141877", "Integer overflow in Skia"),
    _fix("High", "CVE-2026-141732", "Use after free in Skia"),
    _fix("High", "CVE-2026-141250", "Use after free in DOM"),
)
_FIRST_159 = _post("2026-12-08T10:00:00.000-08:00", "159.0.8154.60", _fix("Medium", "CVE-2026-148076", "Out of bounds read in Skia"))
_ANDROID = _post(
    "2026-12-02T10:00:00.000-08:00",
    "158.0.8127.151",
    _fix("High", "CVE-2026-149999", "Use after free in Skia"),
    title="Chrome for Android Update",
)
_OLD = _post("2026-11-03T10:00:00.000-08:00", "157.0.8100.50", _fix("High", "CVE-2026-121086", "Buffer overflow in Skia"))


class ParseTest(unittest.TestCase):
    def test_reads_the_skia_fixes_of_a_desktop_post(self) -> None:
        (post,) = exposure.posts(_page(_RESPIN_158))
        self.assertEqual(158, post.milestone)
        self.assertEqual(
            [("CVE-2026-141877", "Critical"), ("CVE-2026-141732", "High")],
            [(fix.cve, fix.severity) for fix in post.fixes],
        )

    def test_ignores_posts_that_are_not_desktop_stable_updates(self) -> None:
        self.assertEqual([], exposure.posts(_page(_ANDROID)))

    def test_a_page_without_entries_has_no_posts(self) -> None:
        self.assertEqual([], exposure.posts({"feed": {}}))


class ExposureTest(unittest.TestCase):
    def test_counts_fixes_shipped_after_the_snapshot(self) -> None:
        found = exposure.exposure(exposure.posts(_page(_FIRST_159, _RESPIN_158, _FIRST_158, _OLD)), 158, _SNAPSHOT)
        self.assertEqual({"CVE-2026-141877", "CVE-2026-141732", "CVE-2026-148076"}, {fix.cve for fix in found})

    def test_leaves_out_the_first_stable_post_of_the_snapshots_own_milestone(self) -> None:
        # Its fixes were on the release branch the snapshot merged, even when the post is dated after the snapshot.
        later_first = _post("2026-11-18T10:00:00.000-08:00", "158.0.8127.107", _fix("High", "CVE-2026-131013", "Buffer overflow in Skia"))
        found = exposure.exposure(exposure.posts(_page(later_first, _OLD)), 158, _SNAPSHOT)
        self.assertEqual([], found)

    def test_a_cve_listed_twice_counts_once(self) -> None:
        again = _post("2026-12-03T10:00:00.000-08:00", "158.0.8127.160", _fix("Critical", "CVE-2026-141877", "Integer overflow in Skia"))
        found = exposure.exposure(exposure.posts(_page(_RESPIN_158, again, _FIRST_158)), 158, _SNAPSHOT)
        self.assertEqual(2, len(found))


class FetchTest(unittest.TestCase):
    def test_pages_back_until_a_post_predates_the_snapshot(self) -> None:
        pages = {1: _page(_FIRST_159, _RESPIN_158), 3: _page(_FIRST_158, _OLD), 5: _page()}
        asked: list[int] = []

        def fetch(start: int) -> dict[str, Any]:
            asked.append(start)
            return pages[start]

        posts, reached = exposure.fetch_posts(fetch, _SNAPSHOT, max_pages=10)
        self.assertEqual([1, 3], asked)
        self.assertEqual(4, len(posts))
        self.assertTrue(reached)

    def test_says_when_it_ran_out_of_pages_before_the_snapshot(self) -> None:
        posts, reached = exposure.fetch_posts(lambda start: _page(_FIRST_159), _SNAPSHOT, max_pages=2)
        self.assertFalse(reached)
        self.assertEqual(2, len(posts))

    def test_stops_at_an_empty_page(self) -> None:
        posts, reached = exposure.fetch_posts(lambda start: _page(), _SNAPSHOT, max_pages=5)
        self.assertEqual(([], False), (posts, reached))


class SummaryTest(unittest.TestCase):
    def test_names_the_snapshot_the_count_and_the_severities(self) -> None:
        found = exposure.exposure(exposure.posts(_page(_FIRST_159, _RESPIN_158, _FIRST_158, _OLD)), 158, _SNAPSHOT)
        line = exposure.summary("m158-d136e95b7c", _SNAPSHOT, found, reached=True)
        self.assertIn("3 Skia fixes", line)
        self.assertIn("`m158-d136e95b7c`", line)
        self.assertIn("2026-11-17", line)
        self.assertIn("1 Critical, 1 High, 1 Medium", line)
        self.assertIn("not a gate", line)

    def test_says_at_least_when_the_feed_did_not_reach_back(self) -> None:
        line = exposure.summary("m158-d136e95b7c", _SNAPSHOT, [], reached=False)
        self.assertIn("at least 0", line)


class MainTest(unittest.TestCase):
    def _run(self, argv: list[str], fetch: Any) -> tuple[int, str]:
        with tempfile.TemporaryDirectory() as tmp:
            pins, out = Path(tmp) / "pins.env", Path(tmp) / "skia-exposure.md"
            pins.write_text("SKIA_TAG=m158-d136e95b7c\n")
            with redirect_stderr(io.StringIO()):
                code = exposure.main([str(pins), "--markdown", str(out), *argv], fetch=fetch)
            return code, out.read_text()

    def test_writes_the_count(self) -> None:
        pages = {1: _page(_FIRST_159, _RESPIN_158, _FIRST_158, _OLD)}
        code, text = self._run(["--snapshot-date", "2026-11-17T15:57:19+01:00"], pages.__getitem__)
        self.assertEqual(0, code)
        self.assertIn("3 Skia fixes", text)

    def test_an_unknown_snapshot_date_is_reported_not_failed(self) -> None:
        code, text = self._run(["--snapshot-date", ""], lambda start: _page())
        self.assertEqual(0, code)
        self.assertIn("Skia exposure: unknown", text)
        self.assertIn("commit date", text)

    def test_a_feed_that_cannot_be_read_is_reported_not_failed(self) -> None:
        def broken(start: int) -> dict[str, Any]:
            raise OSError("connection refused")

        code, text = self._run(["--snapshot-date", "2026-11-17T15:57:19+01:00"], broken)
        self.assertEqual(0, code)
        self.assertIn("Skia exposure: unknown", text)
        self.assertIn("connection refused", text)

    def test_a_feed_page_that_is_not_json_is_reported_not_failed(self) -> None:
        def garbled(start: int) -> dict[str, Any]:
            raise ValueError("Expecting value: line 1 column 1")

        code, text = self._run(["--snapshot-date", "2026-11-17T15:57:19+01:00"], garbled)
        self.assertEqual(0, code)
        self.assertIn("Skia exposure: unknown", text)


if __name__ == "__main__":
    unittest.main()
