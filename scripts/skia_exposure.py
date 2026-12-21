#!/usr/bin/env python3
"""Count the Skia fixes Chrome has shipped since Serenity's Skia snapshot, for the dependency scan's findings (#2417).

    python3 scripts/skia_exposure.py ci/skiko/pins.env --snapshot-date "$date" --markdown skia-exposure.md

The scan's Skia gate is the milestone lag (scripts/skia_age.py): it fails only when Skiko offers a release we could move
to. It passes at a lag of 0 to 2 even when many Skia fixes are missing, since JetBrains snapshots a milestone once,
around its first stable release, and seldom re-cuts it after Chrome's security updates. This counts what that gate cannot
see: the "... in Skia" fixes listed in Chrome's official desktop stable posts dated after the snapshot's commit
(`--snapshot-date`, the date of `SKIA_TAG` on JetBrains/skia).

It is information, not a gate: every snapshot JetBrains publishes has some such fixes almost all the time, so a gate on
it could never pass. For the same reason it never fails the scan: if the date or the feed cannot be read, the line says
the exposure is unknown, and why.

The first stable post of the snapshot's own milestone is left out: its fixes were on the release branch the snapshot
merged. That is an assumption, not traced per commit.
"""

from __future__ import annotations

import argparse
import collections
import datetime
import html
import json
import re
import sys
import urllib.request
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Callable, Sequence

FEED = "https://chromereleases.googleblog.com/feeds/posts/default/-/Stable%20updates?alt=json&max-results=20&start-index={start}"
MAX_PAGES = 30
SEVERITIES = ("Critical", "High", "Medium", "Low")

_TAG = re.compile(r"<[^>]+>")
_VERSION = re.compile(r"\b(\d{3})\.0\.\d+\.\d+")
_FIX = re.compile(
    r"\[\s*(?:\$[\d,]+|TBD|N/A|NA)\s*\]\s*\[\s*\d+\s*\]\s*(Critical|High|Medium|Low)\s*(CVE-\d{4}-\d+):\s*([^.]*?\bSkia\b[^.]*?)\."
)
_PINNED_SKIA = re.compile(r"^SKIA_TAG=(\S+)$", re.MULTILINE)

Fetch = Callable[[int], dict[str, Any]]


@dataclass(frozen=True)
class Fix:
    cve: str
    severity: str
    description: str


@dataclass(frozen=True)
class Post:
    milestone: int
    published: datetime.datetime
    url: str
    fixes: tuple[Fix, ...]


def _text(entry: dict[str, Any]) -> str:
    return re.sub(r"\s+", " ", html.unescape(_TAG.sub(" ", entry.get("content", {}).get("$t", ""))))


def posts(page: dict[str, Any]) -> list[Post]:
    found = []
    for entry in page.get("feed", {}).get("entry", []):
        if "Desktop" not in entry.get("title", {}).get("$t", ""):
            continue
        body = _text(entry)
        version = _VERSION.search(body)
        if version is None:
            continue
        url = next((link.get("href", "") for link in entry.get("link", []) if link.get("rel") == "alternate"), "")
        fixes = tuple(Fix(m.group(2), m.group(1), m.group(3).strip()) for m in _FIX.finditer(body))
        found.append(Post(int(version.group(1)), datetime.datetime.fromisoformat(entry["published"]["$t"]), url, fixes))
    return found


def exposure(all_posts: list[Post], milestone: int, snapshot: datetime.datetime) -> list[Fix]:
    own = [post.published for post in all_posts if post.milestone == milestone]
    first_own = min(own, default=None)
    found: dict[str, Fix] = {}
    for post in sorted(all_posts, key=lambda post: post.published):
        if post.published <= snapshot or (post.milestone == milestone and post.published == first_own):
            continue
        for fix in post.fixes:
            found.setdefault(fix.cve, fix)
    return list(found.values())


def fetch_posts(fetch: Fetch, snapshot: datetime.datetime, max_pages: int = MAX_PAGES) -> tuple[list[Post], bool]:
    """Pages back through the feed until a post predates the snapshot. The flag says whether it got that far."""
    collected: list[Post] = []
    start = 1
    for _ in range(max_pages):
        page = fetch(start)
        entries = page.get("feed", {}).get("entry", [])
        if not entries:
            return collected, False
        collected.extend(posts(page))
        if any(datetime.datetime.fromisoformat(entry["published"]["$t"]) < snapshot for entry in entries):
            return collected, True
        start += len(entries)
    return collected, False


def summary(tag: str, snapshot: datetime.datetime, fixes: list[Fix], reached: bool) -> str:
    counts = collections.Counter(fix.severity for fix in fixes)
    by_severity = ", ".join(f"{counts[s]} {s}" for s in SEVERITIES if counts[s])
    count = f"{'' if reached else 'at least '}{len(fixes)} Skia fix{'' if len(fixes) == 1 else 'es'}"
    detail = f": {by_severity}" if by_severity else ""
    reach = "" if reached else " The feed read did not reach back to the snapshot, so older posts were not counted."
    return (
        f"Skia exposure (information, not a gate): {count} shipped in Chrome stable updates after our Skia snapshot "
        f"`{tag}` of {snapshot.date().isoformat()}{detail}, from the Chrome Releases blog.{reach}\n"
    )


def _fetch_feed(start: int) -> dict[str, Any]:
    with urllib.request.urlopen(FEED.format(start=start), timeout=30) as response:
        return json.load(response)


def main(argv: Sequence[str] | None = None, fetch: Fetch = _fetch_feed) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("pins", type=Path, help="ci/skiko/pins.env")
    parser.add_argument("--snapshot-date", required=True, help="commit date of SKIA_TAG (ISO 8601); empty if unknown")
    parser.add_argument("--markdown", type=Path, required=True, help="where to write the one-line summary")
    args = parser.parse_args(argv)
    pinned = _PINNED_SKIA.search(args.pins.read_text(encoding="utf-8"))
    tag = pinned.group(1) if pinned else "unknown"
    line = _line(tag, args.snapshot_date, fetch)
    args.markdown.write_text(line, encoding="utf-8")
    print(line, end="", file=sys.stderr)
    return 0


def _line(tag: str, snapshot_date: str, fetch: Fetch) -> str:
    milestone = re.match(r"^m(\d+)-", tag)
    if milestone is None:
        return f"Skia exposure: unknown, since `{tag}` in ci/skiko/pins.env is not a Skia milestone tag.\n"
    try:
        snapshot = datetime.datetime.fromisoformat(snapshot_date)
    except ValueError:
        return f"Skia exposure: unknown, since the commit date of `{tag}` could not be read from JetBrains/skia.\n"
    if snapshot.tzinfo is None:
        return f"Skia exposure: unknown, since the commit date of `{tag}` ({snapshot_date}) has no time zone.\n"
    try:
        found, reached = fetch_posts(fetch, snapshot)
    except (OSError, ValueError, KeyError, TypeError) as error:
        return f"Skia exposure: unknown, since the Chrome Releases feed could not be read ({error}).\n"
    return summary(tag, snapshot, exposure(found, int(milestone.group(1)), snapshot), reached)


if __name__ == "__main__":
    sys.exit(main())
