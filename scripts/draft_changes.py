#!/usr/bin/env python3
"""Which of CI's costlier jobs a draft pull request's changes call for. A worker pushes a draft many times while it
iterates, and each push paid for the SDL3 binding job and the script tests whatever it changed; the merge train runs
both on every batch, as do master and a ready pull request, so a draft only needs them when it changes what they test:

    python3 -m scripts.draft_changes HEAD^1 HEAD     prints sdl=true|false and scripts=true|false
"""

from __future__ import annotations

import re
import subprocess
import sys
from collections.abc import Iterable, Sequence
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent

# The SDL3 binding and the GL host on it, the specs' resources, and what builds the library or runs the job.
_SDL = re.compile(
    r"src/(main|test)/scala/com/serenity/ui/(sdl|skia)/.*"
    r"|src/test/resources/sdl3/.*"
    r"|ci/(sdl3|apt)/.*"
    r"|\.github/actions/(build-sdl3|sbt-cache)/.*"
    r"|\.github/workflows/ci\.yml"
    r"|scripts/draft_changes\.py"
    r"|build\.sbt|project/.*"
)

# The specs the job runs are those carrying its tags; the tags' own definitions are not specs.
_JOB_TAGS = re.compile(r"\b(SdlNativeTest|HeadlessAwtTest)\b")
_TAG_DEFINITIONS = {"SdlNativeTest.scala", "HeadlessAwtTest.scala"}

_SOURCE_PATH = re.compile(r"[\"'](src/[\w./-]+)[\"']")


def tagged_specs(root: Path = _ROOT) -> frozenset[str]:
    specs = root / "src" / "test" / "scala"
    return frozenset(
        str(path.relative_to(root))
        for path in specs.rglob("*.scala")
        if path.name not in _TAG_DEFINITIONS and _JOB_TAGS.search(path.read_text(encoding="utf-8"))
    )


def sources_read_by_scripts(root: Path = _ROOT) -> frozenset[str]:
    """Every source path a script or its tests names: naming one more than it reads only runs the tests once more."""
    return frozenset(
        path for script in (root / "scripts").glob("*.py") for path in _SOURCE_PATH.findall(script.read_text("utf-8"))
    )


def needs_sdl(files: Iterable[str], tagged_specs: frozenset[str]) -> bool:
    return any(_SDL.fullmatch(file) or file in tagged_specs for file in files)


def needs_script_tests(files: Iterable[str], read_sources: frozenset[str]) -> bool:
    """The script tests read workflows, scripts, benchmarks, packaging and the build, but only the sources they name."""
    return any(not file.startswith("src/") or file in read_sources for file in files)


def main(argv: Sequence[str] | None = None, root: Path = _ROOT) -> int:
    base, head = sys.argv[1:] if argv is None else argv
    files = subprocess.run(
        ["git", "diff", "--name-only", "--no-renames", base, head], cwd=root, check=True, capture_output=True, text=True
    ).stdout.splitlines()
    print(f"sdl={str(needs_sdl(files, tagged_specs(root))).lower()}")
    print(f"scripts={str(needs_script_tests(files, sources_read_by_scripts(root))).lower()}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
