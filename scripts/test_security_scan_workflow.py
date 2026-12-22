#!/usr/bin/env python3
"""Checks the weekly dependency scan workflow (#2417):

    python3 -m unittest scripts.test_security_scan_workflow -v

The scan reads the SBOM the release ships, runs a pinned and checksummed OSV-Scanner over it, and lets
scripts/osv_gate.py decide. Only the job that files the tracking issue may write, and only to issues.
"""

from __future__ import annotations

import re
import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_WORKFLOW = (_ROOT / ".github" / "workflows" / "security-scan.yml").read_text()


def _job(name: str) -> str:
    lines = _WORKFLOW.splitlines()
    start = next(i for i, line in enumerate(lines) if line == f"  {name}:")
    end = next((i for i in range(start + 1, len(lines)) if re.match(r"^  [A-Za-z0-9_-]+:\s*$", lines[i])), len(lines))
    return "\n".join(lines[start:end])


def _step(job: str, name: str) -> str:
    return next(step for step in re.split(r"(?m)^      - name: ", job)[1:] if step.startswith(name))


def _header() -> str:
    return _WORKFLOW.split("\njobs:")[0]


class TriggerTests(unittest.TestCase):
    def test_runs_weekly(self) -> None:
        cron = re.search(r"\n  schedule:\n    - cron: '([^']+)'\n", _header())
        assert cron is not None, "no schedule"
        minute, hour, day_of_month, month, day_of_week = cron.group(1).split()
        self.assertEqual(("*", "*"), (day_of_month, month))
        self.assertRegex(day_of_week, r"^[0-6]$")
        self.assertRegex(minute + hour, r"^\d+$")

    def test_can_be_run_by_hand(self) -> None:
        self.assertIn("\n  workflow_dispatch:\n", _header())

    def test_never_runs_on_pull_requests(self) -> None:
        self.assertNotIn("pull_request", _header())


class PermissionTests(unittest.TestCase):
    def test_the_workflow_reads_contents_and_nothing_else(self) -> None:
        self.assertIn("\npermissions:\n  contents: read\n\n", _header() + "\n")

    def test_the_scan_job_adds_no_permissions(self) -> None:
        self.assertNotIn("permissions:", _job("scan"))

    def test_the_report_job_writes_issues_only(self) -> None:
        self.assertIn("    permissions:\n      issues: write\n\n", _job("report") + "\n")

    def test_nothing_else_writes(self) -> None:
        writes = re.findall(r"^\s+[a-z-]+: write$", _WORKFLOW, re.MULTILINE)
        self.assertEqual(["      issues: write"], writes)


class ScanJobTests(unittest.TestCase):
    def test_builds_the_sbom_the_release_ships(self) -> None:
        self.assertIn("sbt -v makeBom", _step(_job("scan"), "Generate the SBOM"))

    def test_installs_a_pinned_scanner_and_checks_its_checksum(self) -> None:
        step = _step(_job("scan"), "Install OSV-Scanner")
        self.assertRegex(step, r"OSV_SCANNER_VERSION: v\d+\.\d+\.\d+\n")
        self.assertRegex(step, r"OSV_SCANNER_SHA256: [0-9a-f]{64}\n")
        self.assertIn("sha256sum --check --strict", step)

    def test_maps_the_forked_skiko_runtime_onto_upstream(self) -> None:
        step = _step(_job("scan"), "Map the forked Skiko runtime onto upstream")
        self.assertIn("python3 scripts/scan_sbom.py target/Serenity.cdx.json ci/skiko/pins.env target/scan.cdx.json", step)

    def test_reads_the_runtime_bundled_in_each_published_app_image(self) -> None:
        step = _step(_job("scan"), "Read the runtimes bundled in the published app images")
        self.assertIn("GH_TOKEN: ${{ github.token }}", step)
        self.assertIn('gh api "repos/$GITHUB_REPOSITORY/releases?per_page=100" > releases.json', step)
        self.assertIn("python3 scripts/release_images.py releases.json > images.tsv", step)
        self.assertIn('curl -sSfL --retry 3 -o "assets/$tag/$name" "$url"', step)
        self.assertIn("python3 scripts/release_jre.py target/jre.cdx.json --markdown jre.md assets/*/Serenity-*.zip", step)

    def test_does_not_rely_on_gh_porcelain_to_find_releases(self) -> None:
        # `gh release download` guesses the repository from git remotes and reported only "release not found" on the
        # first run of this step; the REST listing names the repository and the selector says what it could see.
        self.assertNotIn("gh release download", _job("scan"))

    def test_scans_both_sboms_with_the_ignore_list(self) -> None:
        step = _step(_job("scan"), "Scan the SBOM")
        self.assertIn("--config ci/osv-scanner.toml", step)
        self.assertIn("--lockfile target/scan.cdx.json", step)
        self.assertIn("--lockfile target/jre.cdx.json", step)
        self.assertIn("--format json > osv.json", step)

    def test_checks_the_skia_milestone_against_the_newest_skiko_release(self) -> None:
        step = _step(_job("scan"), "Check the Skia milestone against Skiko's")
        self.assertIn("id: skia", step)
        self.assertIn("git ls-remote --tags --refs https://github.com/JetBrains/skiko > skiko-tags.txt", step)
        self.assertIn('tag="$(python3 scripts/skia_age.py newest-release skiko-tags.txt)"', step)
        self.assertIn('https://raw.githubusercontent.com/JetBrains/skiko/$tag/skiko/gradle.properties', step)
        self.assertIn(
            'python3 scripts/skia_age.py check ci/skiko/pins.env skiko.properties --release "$tag" --markdown skia.md',
            step,
        )
        self.assertIn('echo "too_old=true" >> "$GITHUB_OUTPUT"', step)
        self.assertIn('if [ "$rc" -gt 1 ]; then', step)

    def test_a_stale_skia_blocks_like_an_advisory(self) -> None:
        step = _step(_job("scan"), "Gate on high, critical and unscored advisories")
        self.assertIn("SKIA_TOO_OLD: ${{ steps.skia.outputs.too_old }}", step)
        self.assertIn('[ "$SKIA_TOO_OLD" = true ]', step)
        self.assertIn("cat skia.md", step)

    def test_counts_the_skia_fixes_shipped_since_our_snapshot_without_ever_failing(self) -> None:
        step = _step(_job("scan"), "Count the Skia fixes shipped since our snapshot")
        self.assertIn("continue-on-error: true", step)
        self.assertIn('git -C "$RUNNER_TEMP/skia" fetch -q --depth=1 --filter=blob:none https://github.com/JetBrains/skia', step)
        self.assertIn('git -C "$RUNNER_TEMP/skia" log -1 --format=%cI FETCH_HEAD', step)
        self.assertIn(
            'python3 scripts/skia_exposure.py ci/skiko/pins.env --snapshot-date "$date" --markdown skia-exposure.md', step
        )

    def test_the_findings_carry_the_exposure_even_when_its_step_did_not_run(self) -> None:
        step = _step(_job("scan"), "Gate on high, critical and unscored advisories")
        self.assertIn("cat skia-exposure.md 2>/dev/null || echo 'Skia exposure: unknown, since its step did not run.'", step)

    def test_the_exposure_never_decides_the_verdict(self) -> None:
        step = _step(_job("scan"), "Gate on high, critical and unscored advisories")
        self.assertNotIn("EXPOSURE", step)
        self.assertNotIn("steps.exposure", step)

    def test_the_findings_say_which_runtime_each_app_image_carries(self) -> None:
        step = _step(_job("scan"), "Gate on high, critical and unscored advisories")
        self.assertIn("cat jre.md", step)
        self.assertIn(">> findings.md", step)

    def test_a_scanner_error_fails_the_run_but_advisories_go_to_the_gate(self) -> None:
        self.assertIn('if [ "$rc" -gt 1 ]; then', _step(_job("scan"), "Scan the SBOM"))

    def test_the_gate_judges_the_report_and_exports_its_verdict(self) -> None:
        step = _step(_job("scan"), "Gate on high, critical and unscored advisories")
        self.assertIn("id: gate", step)
        self.assertIn("python3 scripts/osv_gate.py osv.json --markdown findings.md", step)
        self.assertIn('>> "$GITHUB_OUTPUT"', step)
        self.assertIn("blocking: ${{ steps.gate.outputs.blocking }}", _job("scan"))

    def test_blocking_advisories_fail_the_run(self) -> None:
        step = _step(_job("scan"), "Fail on blocking advisories")
        self.assertIn("if: steps.gate.outputs.blocking == 'true'", step)
        self.assertIn("exit 1", step)

    def test_the_results_are_kept_even_when_the_run_fails(self) -> None:
        step = _step(_job("scan"), "Upload the scan results")
        self.assertIn("if: always()", step)
        for path in (
            "osv.json",
            "findings.md",
            "jre.md",
            "skia.md",
            "skia-exposure.md",
            "target/scan.cdx.json",
            "target/jre.cdx.json",
        ):
            with self.subTest(path=path):
                self.assertIn(path, step)


class ReportJobTests(unittest.TestCase):
    def test_runs_on_blocking_advisories_and_whenever_the_scan_did_not_finish(self) -> None:
        job = _job("report")
        self.assertIn("    needs: scan\n", job)
        self.assertIn(
            "    if: always() && (needs.scan.outputs.blocking == 'true' || needs.scan.result == 'failure'"
            " || needs.scan.result == 'cancelled')\n",
            job,
        )

    def test_only_fetches_the_findings_when_there_are_findings(self) -> None:
        step = _step(_job("report"), "Download the scan results")
        self.assertIn("if: needs.scan.outputs.blocking == 'true'", step)

    def test_a_scan_that_did_not_finish_gets_its_own_issue(self) -> None:
        step = _step(_job("report"), "Open or update the tracking issue")
        self.assertIn("BLOCKING: ${{ needs.scan.outputs.blocking }}", step)
        self.assertIn("SCAN_RESULT: ${{ needs.scan.result }}", step)
        self.assertIn("TITLE='Dependency scan: blocking advisories'", step)
        self.assertIn("TITLE='Dependency scan: the scan did not complete'", step)
        self.assertIn("export TITLE", step)

    def test_updates_the_one_open_tracking_issue_or_opens_it(self) -> None:
        step = _step(_job("report"), "Open or update the tracking issue")
        self.assertIn("gh issue list --state open", step)
        self.assertIn("gh issue edit", step)
        self.assertIn("gh issue comment", step)
        self.assertIn("gh issue create", step)
        self.assertIn("select(.title == env.TITLE)", step)

    def test_the_issue_says_a_stale_skia_can_be_the_cause(self) -> None:
        self.assertIn("Skia", _step(_job("report"), "Open or update the tracking issue"))

    def test_needs_no_checkout(self) -> None:
        self.assertNotIn("actions/checkout", _job("report"))


if __name__ == "__main__":
    unittest.main()
