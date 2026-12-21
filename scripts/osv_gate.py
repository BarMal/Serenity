#!/usr/bin/env python3
"""Fail the weekly dependency scan on a high or critical advisory (#2417).

    osv-scanner scan source --config ci/osv-scanner.toml --lockfile target/Serenity.cdx.json --format json > osv.json
    python3 scripts/osv_gate.py osv.json --markdown findings.md

OSV-Scanner exits 1 on any advisory and has no severity threshold, so this reads its JSON instead. Each advisory group
blocks when its CVSS `max_severity` is 7.0 or above, or when it has no score at all: an unscored advisory is not known
to be harmless (owner decision, #2417). Exits 1 when anything blocks, 2 when the input is not an OSV-Scanner report.

Ignored advisories never reach the report; OSV-Scanner drops them using `ci/osv-scanner.toml`. Every entry there needs a
`reason` and an `effectiveUntil` date no more than 30 days away, which `ignore_problems` checks and the tests enforce on
the committed file.
"""

from __future__ import annotations

import argparse
import datetime
import json
import sys
import tomllib
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Sequence

THRESHOLD = 7.0
MAX_IGNORE_DAYS = 30


@dataclass(frozen=True)
class Finding:
    id: str
    package: str
    version: str
    score: float | None
    aliases: tuple[str, ...]
    fixed: tuple[str, ...]


def _score(group: dict[str, Any]) -> float | None:
    raw = group.get("max_severity") or ""
    try:
        return float(raw)
    except ValueError:
        return None


def _fixed_versions(package: dict[str, Any], ids: list[str]) -> tuple[str, ...]:
    name = package["package"]["name"]
    return tuple(
        sorted(
            {
                event["fixed"]
                for vuln in package.get("vulnerabilities", [])
                if vuln.get("id") in ids
                for affected in vuln.get("affected", [])
                if affected.get("package", {}).get("name") == name
                for range_ in affected.get("ranges", [])
                for event in range_.get("events", [])
                if "fixed" in event
            }
        )
    )


def findings(report: dict[str, Any]) -> list[Finding]:
    if not isinstance(report.get("results"), list):
        raise ValueError("no `results` list")
    return [
        Finding(
            id=group["ids"][0],
            package=package["package"]["name"],
            version=package["package"].get("version", ""),
            score=_score(group),
            aliases=tuple(group.get("aliases", [])),
            fixed=_fixed_versions(package, group["ids"]),
        )
        for result in report["results"]
        for package in result.get("packages", [])
        for group in package.get("groups", [])
        if group.get("ids")
    ]


def is_blocking(finding: Finding) -> bool:
    return finding.score is None or finding.score >= THRESHOLD


def blocking(all_findings: list[Finding]) -> list[Finding]:
    return [finding for finding in all_findings if is_blocking(finding)]


def markdown(all_findings: list[Finding]) -> str:
    rows = [
        f"| [{f.id}](https://osv.dev/{f.id}) | `{f.package}` | {f.version} | "
        f"{'unscored' if f.score is None else f'{f.score:.1f}'} | {', '.join(f.fixed) or 'none listed'} |"
        for f in blocking(all_findings)
    ]
    if not rows:
        return f"No advisories at CVSS {THRESHOLD} or above, or unscored.\n"
    header = "| Advisory | Package | Version | CVSS | Fixed in |\n|---|---|---|---|---|"
    return "\n".join([header, *rows]) + "\n"


def ignore_problems(config_text: str, today: datetime.date) -> list[str]:
    problems = []
    for entry in tomllib.loads(config_text).get("IgnoredVulns", []):
        vuln_id = entry.get("id", "<no id>")
        if not str(entry.get("reason", "")).strip():
            problems.append(f"{vuln_id}: no reason")
        until = entry.get("effectiveUntil")
        if not isinstance(until, datetime.date) or isinstance(until, datetime.datetime):
            problems.append(f"{vuln_id}: no effectiveUntil date")
        elif until > today + datetime.timedelta(days=MAX_IGNORE_DAYS):
            problems.append(f"{vuln_id}: effectiveUntil {until} is more than {MAX_IGNORE_DAYS} days away")
    return problems


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("report", type=Path, help="OSV-Scanner JSON output")
    parser.add_argument("--markdown", type=Path, help="write the blocking findings here as a Markdown table")
    args = parser.parse_args(argv)
    try:
        all_findings = findings(json.loads(args.report.read_text(encoding="utf-8")))
    except (json.JSONDecodeError, ValueError, KeyError, IndexError, TypeError) as error:
        print(f"OSV gate: {args.report} is not an OSV-Scanner report ({error})", file=sys.stderr)
        return 2
    found = blocking(all_findings)
    if args.markdown:
        args.markdown.write_text(markdown(all_findings), encoding="utf-8")
    below = len(all_findings) - len(found)
    print(f"OSV gate: {len(found)} blocking, {below} below CVSS {THRESHOLD}", file=sys.stderr)
    if found:
        print(markdown(all_findings), end="")
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
