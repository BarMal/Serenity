#!/usr/bin/env python3
"""Fail the weekly dependency scan when Serenity's Skia is more than two milestones behind Skiko's (#2417).

    git ls-remote --tags --refs https://github.com/JetBrains/skiko > skiko-tags.txt
    tag="$(python3 scripts/skia_age.py newest-release skiko-tags.txt)"
    curl -sSfL "https://raw.githubusercontent.com/JetBrains/skiko/$tag/skiko/gradle.properties" > skiko.properties
    python3 scripts/skia_age.py check ci/skiko/pins.env skiko.properties --release "$tag" --markdown skia.md

No advisory database tracks Skia's own CVEs in a usable way (OSV's Skia data stops in 2022), so its age is the signal
instead. The baseline is the Skia milestone of the newest Skiko release, which is the newest Serenity could move to, not
the newest JetBrains/skia tag (owner decision, #2417). `check` exits 1 when `SKIA_TAG` in `ci/skiko/pins.env` is more than
`MAX_LAG` milestones behind it, 2 on input it cannot read.
"""

from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path
from typing import Sequence

MAX_LAG = 2

_MILESTONE = re.compile(r"^m(\d+)-")
_RELEASE_TAG = re.compile(r"refs/tags/(v\d+(?:\.\d+)+)$")
_SKIKO_SKIA = re.compile(r"^dependencies\.skia=(\S+)$", re.MULTILINE)
_PINNED_SKIA = re.compile(r"^SKIA_TAG=(\S+)$", re.MULTILINE)


def milestone(tag: str) -> int:
    match = _MILESTONE.match(tag)
    if match is None:
        raise ValueError(f"{tag!r} is not a Skia milestone tag (m<N>-<commit>)")
    return int(match.group(1))


def newest_release(ls_remote: str) -> str:
    tags = [match.group(1) for line in ls_remote.splitlines() if (match := _RELEASE_TAG.search(line.strip()))]
    if not tags:
        raise ValueError("no vX.Y.Z release tag in the Skiko tag list")
    return max(tags, key=lambda tag: tuple(int(part) for part in tag[1:].split(".")))


def skiko_skia(properties: str) -> str:
    match = _SKIKO_SKIA.search(properties)
    if match is None:
        raise ValueError("Skiko's gradle.properties has no dependencies.skia")
    return match.group(1)


def pinned_skia(pins: str) -> str:
    match = _PINNED_SKIA.search(pins)
    if match is None:
        raise ValueError("the pins set no SKIA_TAG")
    return match.group(1)


def too_old(ours: int, skikos: int) -> bool:
    return skikos - ours > MAX_LAG


def _summary(ours: str, skikos: str, release: str) -> str:
    lag = milestone(skikos) - milestone(ours)
    verdict = f"{lag} milestones behind" if lag > 0 else "level with or ahead of it"
    return (
        f"Skia: Serenity pins `{ours}` (ci/skiko/pins.env); the newest Skiko release, {release}, uses `{skikos}`. "
        f"That is {verdict}; more than {MAX_LAG} fails the scan. Upgrading Skiko clears it.\n"
    )


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    commands = parser.add_subparsers(dest="command", required=True)
    newest = commands.add_parser("newest-release", help="print the newest Skiko release tag")
    newest.add_argument("tags", type=Path, help="`git ls-remote --tags --refs` output for JetBrains/skiko")
    check = commands.add_parser("check", help="compare the pinned Skia milestone with Skiko's")
    check.add_argument("pins", type=Path, help="ci/skiko/pins.env")
    check.add_argument("properties", type=Path, help="skiko/gradle.properties at the newest Skiko release")
    check.add_argument("--release", required=True, help="the Skiko release tag the properties come from")
    check.add_argument("--markdown", type=Path, help="write a one-paragraph summary here")
    args = parser.parse_args(argv)
    try:
        if args.command == "newest-release":
            print(newest_release(args.tags.read_text(encoding="utf-8")))
            return 0
        ours = pinned_skia(args.pins.read_text(encoding="utf-8"))
        skikos = skiko_skia(args.properties.read_text(encoding="utf-8"))
        stale = too_old(milestone(ours), milestone(skikos))
        summary = _summary(ours, skikos, args.release)
    except ValueError as error:
        print(f"skia_age: {error}", file=sys.stderr)
        return 2
    if args.markdown:
        args.markdown.write_text(summary, encoding="utf-8")
    print(summary, end="", file=sys.stderr)
    return 1 if stale else 0


if __name__ == "__main__":
    sys.exit(main())
