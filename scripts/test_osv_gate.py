#!/usr/bin/env python3
"""Tests for scripts/osv_gate.py on OSV-Scanner JSON shaped like v2.8.0's output, and on the committed ignore list:

    python3 -m unittest scripts.test_osv_gate -v
"""

from __future__ import annotations

import datetime
import io
import json
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from typing import Any

from scripts import osv_gate as gate

_ROOT = Path(__file__).resolve().parent.parent
_TODAY = datetime.date(2026, 12, 18)


def _vuln(vuln_id: str, package: str, *fixed: str) -> dict[str, Any]:
    events: list[dict[str, str]] = [{"introduced": "0"}, *({"fixed": version} for version in fixed)]
    return {
        "id": vuln_id,
        "affected": [{"package": {"ecosystem": "Maven", "name": package}, "ranges": [{"type": "ECOSYSTEM", "events": events}]}],
    }


def _package(name: str, version: str, groups: list[dict[str, Any]], vulns: list[dict[str, Any]]) -> dict[str, Any]:
    return {
        "package": {"name": name, "version": version, "ecosystem": "Maven"},
        "groups": groups,
        "vulnerabilities": vulns,
    }


def _report(*packages: dict[str, Any]) -> dict[str, Any]:
    return {"results": [{"source": {"path": "Serenity.cdx.json", "type": "sbom"}, "packages": list(packages)}]}


_LOG4J = "org.apache.logging.log4j:log4j-core"
_CRITICAL = _package(
    _LOG4J,
    "2.14.1",
    [{"ids": ["GHSA-jfh8-c2jp-5v3q"], "aliases": ["CVE-2021-44228", "GHSA-jfh8-c2jp-5v3q"], "max_severity": "10.0"}],
    [_vuln("GHSA-jfh8-c2jp-5v3q", _LOG4J, "2.15.0")],
)
_MEDIUM = _package(
    _LOG4J,
    "2.14.1",
    [{"ids": ["GHSA-8489-44mv-ggj8"], "aliases": ["CVE-2021-44832"], "max_severity": "6.6"}],
    [_vuln("GHSA-8489-44mv-ggj8", _LOG4J, "2.17.1")],
)
_UNSCORED = _package(
    "jre",
    "25.0.3",
    [{"ids": ["BIT-jre-2026-91463"], "aliases": [], "max_severity": ""}],
    [_vuln("BIT-jre-2026-91463", "jre")],
)


class FindingsTest(unittest.TestCase):
    def test_reads_one_finding_per_group_with_its_package_and_score(self) -> None:
        (finding,) = gate.findings(_report(_CRITICAL))
        self.assertEqual("GHSA-jfh8-c2jp-5v3q", finding.id)
        self.assertEqual(_LOG4J, finding.package)
        self.assertEqual("2.14.1", finding.version)
        self.assertEqual(10.0, finding.score)
        self.assertIn("CVE-2021-44228", finding.aliases)

    def test_reads_the_fixed_versions_of_the_matching_advisory(self) -> None:
        (finding,) = gate.findings(_report(_CRITICAL))
        self.assertEqual(("2.15.0",), finding.fixed)

    def test_an_empty_severity_is_unscored_not_zero(self) -> None:
        (finding,) = gate.findings(_report(_UNSCORED))
        self.assertIsNone(finding.score)

    def test_a_clean_report_has_no_findings(self) -> None:
        self.assertEqual([], gate.findings({"results": []}))

    def test_a_report_without_results_is_rejected(self) -> None:
        with self.assertRaises(ValueError):
            gate.findings({"unexpected": True})


class BlockingTest(unittest.TestCase):
    def test_high_and_critical_block(self) -> None:
        self.assertEqual(1, len(gate.blocking(gate.findings(_report(_CRITICAL)))))

    def test_seven_exactly_blocks(self) -> None:
        (finding,) = gate.findings(_report(_CRITICAL))
        self.assertTrue(gate.is_blocking(gate.Finding(finding.id, finding.package, finding.version, 7.0, (), ())))

    def test_below_seven_does_not_block(self) -> None:
        self.assertEqual([], gate.blocking(gate.findings(_report(_MEDIUM))))

    def test_unscored_advisories_block(self) -> None:
        self.assertEqual(1, len(gate.blocking(gate.findings(_report(_UNSCORED)))))


class MarkdownTest(unittest.TestCase):
    def test_lists_each_blocking_finding_with_a_link_and_its_fix(self) -> None:
        text = gate.markdown(gate.findings(_report(_CRITICAL, _UNSCORED)))
        self.assertIn("[GHSA-jfh8-c2jp-5v3q](https://osv.dev/GHSA-jfh8-c2jp-5v3q)", text)
        self.assertIn("2.15.0", text)
        self.assertIn("unscored", text)

    def test_says_so_when_nothing_blocks_instead_of_printing_an_empty_table(self) -> None:
        # A run can block on Skia alone; its tracking issue must not show an empty advisory table.
        text = gate.markdown(gate.findings(_report(_MEDIUM)))
        self.assertEqual("No advisories at CVSS 7.0 or above, or unscored.\n", text)

    def test_leaves_out_findings_below_the_threshold(self) -> None:
        self.assertNotIn("GHSA-8489-44mv-ggj8", gate.markdown(gate.findings(_report(_CRITICAL, _MEDIUM))))


class MainTest(unittest.TestCase):
    def _run(self, report: dict[str, Any]) -> tuple[int, str, str]:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "osv.json"
            path.write_text(json.dumps(report))
            out, err = io.StringIO(), io.StringIO()
            with redirect_stdout(out), redirect_stderr(err):
                code = gate.main([str(path)])
            return code, out.getvalue(), err.getvalue()

    def test_fails_on_a_blocking_finding(self) -> None:
        code, out, _ = self._run(_report(_CRITICAL))
        self.assertEqual(1, code)
        self.assertIn("GHSA-jfh8-c2jp-5v3q", out)

    def test_passes_when_only_medium_findings_remain(self) -> None:
        self.assertEqual(0, self._run(_report(_MEDIUM))[0])

    def test_passes_a_clean_report(self) -> None:
        self.assertEqual(0, self._run({"results": []})[0])

    def test_rejects_input_that_is_not_a_report(self) -> None:
        code, _, err = self._run({"unexpected": True})
        self.assertEqual(2, code)
        self.assertIn("OSV gate", err)

    def test_writes_the_markdown_summary_when_asked(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            report, summary = Path(tmp) / "osv.json", Path(tmp) / "findings.md"
            report.write_text(json.dumps(_report(_CRITICAL)))
            with redirect_stdout(io.StringIO()), redirect_stderr(io.StringIO()):
                gate.main([str(report), "--markdown", str(summary)])
            self.assertIn("GHSA-jfh8-c2jp-5v3q", summary.read_text())


class IgnoreRuleTest(unittest.TestCase):
    def test_an_ignore_with_a_reason_and_a_near_expiry_is_accepted(self) -> None:
        config = '[[IgnoredVulns]]\nid = "CVE-1"\nreason = "not reachable"\neffectiveUntil = 2027-01-17\n'
        self.assertEqual([], gate.ignore_problems(config, _TODAY))

    def test_an_ignore_needs_a_reason(self) -> None:
        config = '[[IgnoredVulns]]\nid = "CVE-1"\neffectiveUntil = 2027-01-01\n'
        self.assertEqual(["CVE-1: no reason"], gate.ignore_problems(config, _TODAY))

    def test_a_blank_reason_is_no_reason(self) -> None:
        config = '[[IgnoredVulns]]\nid = "CVE-1"\nreason = "  "\neffectiveUntil = 2027-01-01\n'
        self.assertEqual(["CVE-1: no reason"], gate.ignore_problems(config, _TODAY))

    def test_an_ignore_needs_an_expiry(self) -> None:
        config = '[[IgnoredVulns]]\nid = "CVE-1"\nreason = "not reachable"\n'
        self.assertEqual(["CVE-1: no effectiveUntil date"], gate.ignore_problems(config, _TODAY))

    def test_an_expiry_more_than_thirty_days_away_is_refused(self) -> None:
        config = '[[IgnoredVulns]]\nid = "CVE-1"\nreason = "not reachable"\neffectiveUntil = 2027-01-18\n'
        (problem,) = gate.ignore_problems(config, _TODAY)
        self.assertIn("more than 30 days", problem)

    def test_a_timestamp_is_not_a_date(self) -> None:
        config = '[[IgnoredVulns]]\nid = "CVE-1"\nreason = "not reachable"\neffectiveUntil = "soon"\n'
        self.assertEqual(["CVE-1: no effectiveUntil date"], gate.ignore_problems(config, _TODAY))

    def test_the_committed_ignore_list_follows_the_rule(self) -> None:
        config = (_ROOT / "ci" / "osv-scanner.toml").read_text()
        self.assertEqual([], gate.ignore_problems(config, datetime.date.today()))


if __name__ == "__main__":
    unittest.main()
