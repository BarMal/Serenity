#!/usr/bin/env python3
"""Checks that Desktop Publish gates nightly builds on the Cross-OS nightly instead of re-running the suite (#2557):

    python3 -m unittest scripts.test_desktop_publish_workflow -v
"""

from __future__ import annotations

import re
import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_WORKFLOW = (_ROOT / ".github" / "workflows" / "desktop-publish.yml").read_text()
_CI = (_ROOT / ".github" / "workflows" / "ci.yml").read_text()


def _job(text: str, name: str) -> str:
    lines = text.splitlines()
    start = next(i for i, line in enumerate(lines) if line == f"  {name}:")
    end = next((i for i in range(start + 1, len(lines)) if re.match(r"^  [A-Za-z0-9_-]+:\s*$", lines[i])), len(lines))
    return "\n".join(lines[start:end])


def _steps(job: str) -> list[str]:
    return re.split(r"(?m)^      - name: ", job)[1:]


def _step(job: str, name: str) -> str:
    return next(step for step in _steps(job) if step.startswith(name))


class GateJobTests(unittest.TestCase):
    def test_workflow_can_read_actions_runs(self) -> None:
        self.assertIn("  actions: read\n", _WORKFLOW.split("jobs:")[0])

    def test_gate_job_queries_the_scheduled_master_runs_of_cross_os_tests(self) -> None:
        job = _job(_WORKFLOW, "gate")
        self.assertIn("actions/workflows/cross-os-tests.yml/runs?branch=master&event=schedule", job)
        self.assertIn("gh api", job)
        self.assertIn("GH_TOKEN: ${{ github.token }}", job)

    def test_gate_job_pipes_the_runs_to_the_script_and_exports_the_sha_it_prints(self) -> None:
        job = _job(_WORKFLOW, "gate")
        step = _step(job, "Require a green Cross-OS nightly")
        self.assertIn("python3 scripts/cross_os_nightly_gate.py", step)
        self.assertNotIn("--sha", step)
        self.assertIn("set -euo pipefail", step)
        self.assertIn('echo "sha=$SHA" >> "$GITHUB_OUTPUT"', step)
        self.assertIn("sha: ${{ steps.nightly.outputs.sha }}", job)

    def test_gate_job_does_not_resolve_master_head(self) -> None:
        job = _job(_WORKFLOW, "gate")
        self.assertNotIn("rev-parse", job)

    def test_gate_only_applies_to_master_builds(self) -> None:
        step = _step(_job(_WORKFLOW, "gate"), "Require a green Cross-OS nightly")
        self.assertIn("if: github.ref == 'refs/heads/master'", step)

    def test_build_and_publish_wait_for_the_gate(self) -> None:
        self.assertIn("    needs: gate\n", _job(_WORKFLOW, "build") + "\n")
        self.assertIn("    needs: [gate, build]\n", _job(_WORKFLOW, "publish") + "\n")

    def test_build_and_publish_use_the_sha_the_gate_checked(self) -> None:
        for name in ("build", "publish"):
            with self.subTest(job=name):
                self.assertIn("ref: ${{ needs.gate.outputs.sha || github.ref }}", _job(_WORKFLOW, name))


class TestStepTests(unittest.TestCase):
    def test_master_builds_do_not_run_the_suite(self) -> None:
        step = _step(_job(_WORKFLOW, "build"), "Build runnable JAR")
        self.assertIn("if: github.ref == 'refs/heads/master'", step)
        self.assertIn("sbt -v assembly writePackageVersion", step)

    def test_every_other_build_keeps_the_suite(self) -> None:
        step = _step(_job(_WORKFLOW, "build"), "Test and build runnable JAR")
        self.assertIn("if: github.ref != 'refs/heads/master'", step)
        self.assertIn("sbt -v test assembly writePackageVersion", step)

    def test_linux_runs_the_suite_under_a_virtual_display(self) -> None:
        step = _step(_job(_WORKFLOW, "build"), "Test and build runnable JAR")
        self.assertIn("apt-get install -y xvfb", step)
        self.assertIn('xvfb-run -a -s "-screen 0 1920x1200x24" sbt -v test assembly writePackageVersion', step)

    def test_no_step_runs_the_suite_on_a_master_build(self) -> None:
        for step in _steps(_job(_WORKFLOW, "build")):
            if "sbt -v test" in step:
                self.assertIn("if: github.ref != 'refs/heads/master'", step)


_RELEASE = (_ROOT / ".github" / "workflows" / "desktop-release.yml").read_text()


class ArchivableLambdasTests(unittest.TestCase):
    """Packaging builds with archivable lambdas unless its environment turns them off (#2422)."""

    def test_the_rewrite_is_on_unless_the_packaging_environment_turns_it_off(self) -> None:
        for name, text in (("desktop-publish", _WORKFLOW), ("desktop-release", _RELEASE)):
            with self.subTest(workflow=name):
                self.assertIn("      SERENITY_ARCHIVABLE_LAMBDAS: 'on'\n", _job(text, "build"))


class ProvenanceTests(unittest.TestCase):
    """Every file a release or nightly publishes from this run is attested before it is published (#2417)."""

    def _publish_step_names(self) -> list[str]:
        return [step.splitlines()[0] for step in _steps(_job(_WORKFLOW, "publish"))]

    def test_only_the_publish_job_can_mint_an_attestation(self) -> None:
        publish = _job(_WORKFLOW, "publish")
        self.assertIn(
            "    permissions:\n      contents: write\n      actions: read\n      id-token: write\n      attestations: write\n",
            publish + "\n",
        )
        self.assertEqual(1, _WORKFLOW.count("id-token: write"))
        self.assertEqual(1, _WORKFLOW.count("attestations: write"))
        self.assertNotIn("id-token", _WORKFLOW.split("\njobs:")[0])

    def test_the_subjects_are_the_files_this_run_built_not_the_carried_ones(self) -> None:
        step = _step(_job(_WORKFLOW, "publish"), "Write SHA256SUMS")
        fresh = step.index("cp SHA256SUMS ../attest-subjects.sha256")
        self.assertLess(step.index('sha256sum "${ASSETS[@]}" > SHA256SUMS'), fresh)
        self.assertLess(fresh, step.index("carry_checksums.py"))

    def test_the_final_checksums_file_is_attested_too(self) -> None:
        step = _step(_job(_WORKFLOW, "publish"), "Write SHA256SUMS")
        self.assertLess(step.index("carry_checksums.py"), step.index("sha256sum SHA256SUMS >> ../attest-subjects.sha256"))

    def test_attests_with_the_pinned_action_from_the_subjects_file(self) -> None:
        step = _step(_job(_WORKFLOW, "publish"), "Attest build provenance")
        self.assertIn("uses: actions/attest-build-provenance@v4", step)
        self.assertIn("subject-checksums: attest-subjects.sha256", step)
        self.assertIn("if: github.ref_type == 'tag' || github.ref == 'refs/heads/master'", step)

    def test_nothing_is_published_before_it_is_attested(self) -> None:
        names = self._publish_step_names()
        attest = names.index("Attest build provenance")
        self.assertLess(names.index("Write SHA256SUMS"), attest)
        self.assertLess(attest, names.index("Publish versioned release"))
        self.assertLess(attest, names.index("Publish nightly desktop build"))


class StartupJobTests(unittest.TestCase):
    """No workflow ran bench/startup.py, so start-up gains went untracked between nights. The nightly times the Linux
    image its build job just packaged and trained, on a runner of its own, without holding up the publish."""

    def setUp(self) -> None:
        self.job = _job(_WORKFLOW, "startup")

    def test_it_waits_for_the_build_and_runs_on_master_builds_only(self) -> None:
        self.assertIn("    needs: [gate, build]\n", self.job + "\n")
        self.assertIn("    if: github.ref == 'refs/heads/master'\n", self.job + "\n")
        self.assertIn("    runs-on: ubuntu-latest\n", self.job + "\n")

    def test_the_publish_does_not_wait_for_it(self) -> None:
        self.assertNotIn("startup", _job(_WORKFLOW, "publish").split("steps:")[0])

    def test_its_tooling_comes_from_the_workflows_own_commit(self) -> None:
        # The workflow definition is always master's head, but the gate's commit can predate it: checking that out would
        # leave out the scripts its own steps call (scripts/startup_history.py) whenever the Cross-OS gate is on.
        checkout = _step(self.job, "Check out the tooling")
        self.assertIn("ref: ${{ github.sha }}\n", checkout)
        self.assertNotIn("needs.gate.outputs.sha", checkout)

    def test_it_times_this_runs_trained_linux_image(self) -> None:
        download = _step(self.job, "Download the Linux app image")
        self.assertIn("uses: actions/download-artifact@v8", download)
        self.assertIn("name: Serenity-linux-x64\n", download)
        self.assertNotIn("run-id:", download)
        self.assertIn("unzip -q image/Serenity-linux-x64.zip -d image", self.job)

    def test_it_times_warm_cold_normal_and_returning_launches_under_a_virtual_display(self) -> None:
        run = _step(self.job, "Time start-up")
        self.assertIn("ci/apt/ensure-xvfb.sh", self.job)
        self.assertRegex(
            run, r"xvfb-run -a -s \"-screen 0 1280x800x24\" python3 bench/startup\.py image/Serenity/bin/Serenity \d+ "
            r"--normal --session --configured --csv startup\.csv"
        )

    def test_the_system_font_cache_is_built_before_timing(self) -> None:
        # A normal or returning launch has a fresh home and no user font cache, so a stale system cache would be rebuilt
        # on every one of them, which a real user's launch does not do.
        refresh = _step(self.job, "Build the system font cache")
        self.assertIn("sudo fc-cache -s", refresh)
        self.assertLess(self.job.index("- name: Build the system font cache"), self.job.index("- name: Time start-up"))

    def test_the_previous_nights_history_is_fetched_from_the_newest_run_that_kept_one(self) -> None:
        fetch = _step(self.job, "Fetch the start-up history")
        self.assertIn("GH_TOKEN: ${{ github.token }}", fetch)
        self.assertIn("actions/workflows/desktop-publish.yml/runs?branch=master&status=success", fetch)
        self.assertIn("startup-nightly", fetch)
        self.assertIn("history.csv", fetch)
        self.assertLess(self.job.index("- name: Fetch the start-up history"), self.job.index("- name: Report start-up"))

    # The 2026-12-25 night found no history and said nothing about why: a failed run listing vanished inside
    # `for run in $(...)` and unzip's error went to /dev/null.
    # A failed call is an error on the run but must not fail the step: the report after it keeps the night's numbers.
    def test_a_failed_api_call_is_an_error_that_keeps_the_night(self) -> None:
        fetch = _step(self.job, "Fetch the start-up history")
        self.assertNotIn("in $(gh api", fetch)
        self.assertIn('if ! runs="$(gh api', fetch)
        self.assertIn('if ! artifact="$(gh api', fetch)
        self.assertIn("if ! gh api", fetch)
        self.assertGreaterEqual(fetch.count("::error::"), 3)

    def test_the_fetch_logs_what_each_earlier_run_gave(self) -> None:
        fetch = _step(self.job, "Fetch the start-up history")
        self.assertNotIn("2>/dev/null", fetch)
        self.assertIn("no startup-nightly artifact", fetch)
        self.assertIn("no history.csv in its artifact", fetch)

    def test_a_night_that_starts_the_history_afresh_warns(self) -> None:
        fetch = _step(self.job, "Fetch the start-up history")
        self.assertIn("::warning::", fetch)

    def test_the_report_appends_tonight_for_the_commit_measured_and_fills_the_summary(self) -> None:
        report = _step(self.job, "Report start-up")
        self.assertIn("python3 scripts/startup_history.py --tonight startup.csv", report)
        self.assertIn("--sha ${{ needs.gate.outputs.sha || github.sha }}", report)
        self.assertIn("--run-id ${{ github.run_id }}", report)
        self.assertIn('cat summary.md >> "$GITHUB_STEP_SUMMARY"', report)

    def test_the_weekly_comment_goes_to_2575_from_scheduled_runs_only(self) -> None:
        report = _step(self.job, "Report start-up")
        self.assertIn("--comment-out comment.md", report)
        self.assertIn("issues/2575/comments", report)
        self.assertIn("github.event_name }}\" = schedule", report)
        self.assertIn("      issues: write\n", self.job)

    def test_the_rows_and_the_history_are_kept_for_ninety_days(self) -> None:
        upload = _step(self.job, "Upload the start-up rows")
        self.assertIn("uses: actions/upload-artifact@v7", upload)
        self.assertIn("name: startup-nightly\n", upload)
        self.assertIn("startup.csv\n", upload)
        self.assertIn("history.csv\n", upload)
        self.assertIn("retention-days: 90\n", upload)


class DebianPackageTests(unittest.TestCase):
    """The .deb and the menu entry (#2025), in the publish build and in the check pull requests get."""

    def test_the_menu_entry_goes_in_before_the_zip_and_the_package_is_checked_before_it_is_uploaded(self) -> None:
        for name in ("desktop-publish.yml", "desktop-release.yml"):
            text = (_ROOT / ".github" / "workflows" / name).read_text()
            with self.subTest(workflow=name):
                steps = [
                    "Train and check Linux AOT cache",
                    "Add the Linux menu entry and build the Debian package",
                    "Check the Debian package",
                    "Archive Unix app image",
                    "Upload Debian package artifact",
                ]
                places = [text.index(f"- name: {step}\n") for step in steps]
                self.assertEqual(sorted(places), places)
                build = _step(text, steps[1])
                self.assertLess(build.index("build_deb.py menu-entry"), build.index("build_deb.py package"))

    def test_the_window_is_tried_with_the_library_the_arm64_skia_links_to_and_its_runner_lacks(self) -> None:
        for name in ("desktop-publish.yml", "desktop-release.yml"):
            with self.subTest(workflow=name):
                text = (_ROOT / ".github" / "workflows" / name).read_text()
                self.assertIn("apt-get install -y xvfb libegl1\n", _step(text, "Smoke-test Linux app image"))

    def test_only_the_linux_build_makes_one(self) -> None:
        for step in (
            "Add the Linux menu entry and build the Debian package",
            "Check the Debian package",
            "Upload Debian package artifact",
        ):
            with self.subTest(step=step):
                self.assertIn("if: runner.os == 'Linux'\n", _step(_WORKFLOW, step))

    def test_the_package_check_runs_when_the_packaging_files_change(self) -> None:
        release = (_ROOT / ".github" / "workflows" / "desktop-release.yml").read_text()
        self.assertIn("      - packaging/**\n", release)


class CiWiringTests(unittest.TestCase):
    def test_ci_runs_the_new_script_tests(self) -> None:
        for module in ("scripts.test_cross_os_nightly_gate", "scripts.test_desktop_publish_workflow"):
            with self.subTest(module=module):
                self.assertIn(module, _CI)


if __name__ == "__main__":
    unittest.main()
