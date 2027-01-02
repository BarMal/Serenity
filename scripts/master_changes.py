#!/usr/bin/env python3
"""Whether a push to master changes anything the benchmarks measure or run. Master is pushed to by hand merges, which
are mostly workflow and script changes (all four on 2027-01-01), and each benchmarked unchanged code for about four
runner-hours; merge trains raise no push, and the nightly benchmarks master whatever changed:

    python3 -m scripts.master_changes BEFORE AFTER     prints perf=true or perf=false
"""

from __future__ import annotations

import re
import subprocess
import sys
from collections.abc import Iterable, Sequence
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_CI = _ROOT / ".github" / "workflows" / "ci.yml"

# What is built and benchmarked, and the harness around the benchmark jobs. ci.yml holds every job, so it counts only
# when its benchmark jobs, or what all its jobs share, changed (benchmark_workflow_changed).
_MEASURED = re.compile(r"src/.*|modules/.*|project/.*|[^/]*\.sbt|bench/.*|scripts/[^/]*perf[^/]*")
_WORKFLOW = ".github/workflows/ci.yml"

_BENCHMARK_JOBS = ("perf-compile", "perf", "perf-2x")


def _job(workflow: str, name: str) -> str:
    lines = workflow.split("\njobs:\n", 1)[1].splitlines()
    start = lines.index(f"  {name}:")
    end = next((i for i in range(start + 1, len(lines)) if re.match(r"^  [A-Za-z0-9_-]+:\s*$", lines[i])), len(lines))
    return "\n".join(lines[start:end])


def files_the_benchmarks_use(workflow: str) -> frozenset[str]:
    """Every script, CI helper and action the benchmark jobs name."""
    return frozenset(
        path
        for name in _BENCHMARK_JOBS
        for path in re.findall(r"(?:scripts|ci|\.github/actions)/[\w./-]*[\w-]", _job(workflow, name))
    )


def benchmark_workflow_changed(before: str, after: str) -> bool:
    """Whether ci.yml changed its benchmark jobs or what every job shares: its triggers, settings and environment. A
    side that cannot be read, or lacks a benchmark job, counts as changed."""
    try:
        return before.split("\njobs:\n", 1)[0] != after.split("\njobs:\n", 1)[0] or any(
            _job(before, name) != _job(after, name) for name in _BENCHMARK_JOBS
        )
    except (IndexError, ValueError):
        return True


def needs_perf(files: Iterable[str], used: frozenset[str], workflow_changed: bool = False) -> bool:
    return workflow_changed or any(_MEASURED.fullmatch(file) or file in used for file in files)


def _show(root: Path, commit: str, path: str) -> str:
    shown = subprocess.run(["git", "show", f"{commit}:{path}"], cwd=root, capture_output=True, text=True)
    return shown.stdout if shown.returncode == 0 else ""


def main(argv: Sequence[str] | None = None, root: Path = _ROOT, workflow: str | None = None) -> int:
    before, after = sys.argv[1:] if argv is None else argv
    files = subprocess.run(
        ["git", "diff", "--name-only", "--no-renames", before, after], cwd=root, check=True, capture_output=True, text=True
    ).stdout.splitlines()
    after_workflow = _CI.read_text() if workflow is None else workflow
    used = files_the_benchmarks_use(after_workflow)
    changed = _WORKFLOW in files and benchmark_workflow_changed(_show(root, before, _WORKFLOW), _show(root, after, _WORKFLOW))
    print(f"perf={str(needs_perf(files, used, changed)).lower()}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
