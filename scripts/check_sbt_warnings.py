#!/usr/bin/env python3
"""Fails when an sbt log holds a warning (the owner's ask: nothing to fix or ignore when building).

    python3 -m scripts.check_sbt_warnings LOG [--allowlist FILE]

Scalac already fails on its own warnings (-Werror) and sbt's task linter on its findings (LinterLevel.Abort). What is
left is everything else sbt prints at [warn], and a build definition's `file:line: warning:` lines. Each warning is
named once, by its first line; sbt continues a warning on further [warn] lines, which are not counted again. A line
matching a pattern in the allowlist (one regular expression per line, `#` for comments) comes from the machine the
build ran on rather than from the build, and does not count.

Exit codes: 0 no warning, 1 at least one.
"""

from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

DEFAULT_ALLOWLIST = Path(__file__).resolve().parent / "sbt-warning-allowlist.txt"

_COLOUR = re.compile(r"\x1b\[[0-9;]*m")
_SBT_WARNING = re.compile(r"^\[warn\]")
_DEFINITION_WARNING = re.compile(r"^\S+:\d+: warning: ")
# The lines sbt continues a warning on are indented after the tag, or blank.
_CONTINUATION = re.compile(r"^\[warn\](?:\s{2,}|\s*$)")


def allowlist(text: str) -> list[re.Pattern[str]]:
    return [re.compile(line) for line in (raw.strip() for raw in text.splitlines()) if line and not line.startswith("#")]


def warnings(log: str, allowed: list[re.Pattern[str]]) -> list[str]:
    """The distinct warnings in `log`, by first line, in the order they first appear."""
    found: list[str] = []
    for raw in log.splitlines():
        line = _COLOUR.sub("", raw).rstrip()
        is_warning = _SBT_WARNING.match(line) and not _CONTINUATION.match(line) or _DEFINITION_WARNING.match(line)
        if is_warning and not any(pattern.search(line) for pattern in allowed) and line not in found:
            found.append(line)
    return found


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("log", type=Path)
    parser.add_argument("--allowlist", type=Path, default=DEFAULT_ALLOWLIST)
    args = parser.parse_args(argv)
    found = warnings(args.log.read_text(errors="replace"), allowlist(args.allowlist.read_text()))
    for line in found:
        print(f"::error::sbt printed a warning: {line}")
    if found:
        print(f"{len(found)} warning(s) in {args.log}. Fix the cause; list a line in {args.allowlist} only if it comes "
              "from the machine the build ran on.")
    return 1 if found else 0


if __name__ == "__main__":
    sys.exit(main())
