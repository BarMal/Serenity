#!/usr/bin/env python3
"""Whether a pull request changes how the app image is packaged, for Desktop Package Check, which builds the image for
every such pull request and leaves out the rest of those from claude/ branches:

    python3 -m scripts.packaging_changes HEAD^1 HEAD     prints packaging=true or packaging=false

#2916 took Skiko to a version with three native libraries, its package check was skipped, and the nightly was the first
to find that the packaged editor did not start.
"""

from __future__ import annotations

import re
import subprocess
import sys
from collections.abc import Iterable, Sequence
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_PACKAGE_CHECK = _ROOT / ".github" / "workflows" / "desktop-release.yml"

_PACKAGED_FROM = re.compile(
    r"packaging/.*|\.github/workflows/desktop-.*\.yml|\.github/actions/build-sdl3/.*|ci/macos\.entitlements"
    r"|src/main/resources/icons/.*"
)
_BUILD = re.compile(r"build\.sbt|project/.*")
_PACKAGING_SETTING = re.compile(r"skiko|assembl", re.IGNORECASE)


def scripts_used(workflow: str) -> set[str]:
    return set(re.findall(r"\bscripts/[\w-]+(?:\.[\w-]+)+", workflow))


def changes_packaging(files: Iterable[str], build_lines: Iterable[str], scripts: set[str]) -> bool:
    """`build_lines` are the lines the build definition gained or lost, which mostly have nothing to do with packaging."""
    return any(file in scripts or _PACKAGED_FROM.fullmatch(file) for file in files) or any(
        _PACKAGING_SETTING.search(line) for line in build_lines
    )


def _git(*command: str) -> list[str]:
    return subprocess.run(["git", *command], check=True, capture_output=True, text=True).stdout.splitlines()


def _changed_lines(diff: Iterable[str]) -> list[str]:
    return [line[1:] for line in diff if line[:1] in "+-" and not line.startswith(("+++ ", "--- "))]


def main(argv: Sequence[str] | None = None) -> int:
    base, head = sys.argv[1:] if argv is None else argv
    files = _git("diff", "--name-only", "--no-renames", base, head)
    build = [file for file in files if _BUILD.fullmatch(file)]
    lines = _changed_lines(_git("diff", "--unified=0", "--no-renames", base, head, "--", *build)) if build else []
    packaging = changes_packaging(files, lines, scripts_used(_PACKAGE_CHECK.read_text()))
    print(f"packaging={str(packaging).lower()}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
