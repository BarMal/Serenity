#!/usr/bin/env python3
"""Pick the published app images whose bundled Java runtime the weekly dependency scan checks (#2417).

    gh api "repos/$GITHUB_REPOSITORY/releases?per_page=100" > releases.json
    python3 scripts/release_images.py releases.json > images.tsv   # tag <TAB> asset name <TAB> download URL

Takes every `Serenity-*.zip` of the `desktop-latest` nightly, which must exist, and of the newest stable release (not a
draft or pre-release) once there is one. The scan downloads them from their public URLs, so it needs no token beyond
the one that lists the releases. A missing nightly, or one without app images, is an error that names the releases the
token could see: the first run of the scan failed on "release not found" from `gh release download`, and said nothing
more.
"""

from __future__ import annotations

import argparse
import fnmatch
import json
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Sequence

NIGHTLY_TAG = "desktop-latest"
IMAGE_PATTERN = "Serenity-*.zip"


@dataclass(frozen=True)
class Image:
    tag: str
    name: str
    url: str


def _images_of(release: dict[str, Any]) -> list[Image]:
    return [
        Image(release["tag_name"], asset["name"], asset["browser_download_url"])
        for asset in release.get("assets", [])
        if fnmatch.fnmatchcase(asset["name"], IMAGE_PATTERN)
    ]


def images(releases: list[dict[str, Any]]) -> list[Image]:
    if not releases:
        raise ValueError(f"no releases are visible, so there is no {NIGHTLY_TAG} release to read")
    nightly = next((release for release in releases if release.get("tag_name") == NIGHTLY_TAG), None)
    if nightly is None:
        seen = ", ".join(sorted(str(release.get("tag_name")) for release in releases))
        raise ValueError(f"no {NIGHTLY_TAG} release among the visible releases ({seen})")
    found = _images_of(nightly)
    if not found:
        raise ValueError(f"the {NIGHTLY_TAG} release has no {IMAGE_PATTERN} app images")
    stable = [
        release
        for release in releases
        if not release.get("draft") and not release.get("prerelease") and release.get("tag_name") != NIGHTLY_TAG
    ]
    newest = max(stable, key=lambda release: release.get("published_at") or "", default=None)
    return found + (_images_of(newest) if newest is not None else [])


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("releases", type=Path, help="JSON from GET /repos/{owner}/{repo}/releases")
    args = parser.parse_args(argv)
    payload = json.loads(args.releases.read_text(encoding="utf-8"))
    if not isinstance(payload, list):
        print(f"release_images: expected a list of releases, got {json.dumps(payload)[:300]}", file=sys.stderr)
        return 2
    try:
        found = images(payload)
    except ValueError as error:
        print(f"release_images: {error}", file=sys.stderr)
        return 2
    for image in found:
        print(f"{image.tag}\t{image.name}\t{image.url}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
