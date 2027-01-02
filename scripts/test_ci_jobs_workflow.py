#!/usr/bin/env python3
"""Checks on how ci.yml groups its Linux checks (#2553 item 6):

    python3 -m unittest scripts.test_ci_jobs_workflow -v

Every job pays for its own runner, checkout, JDK and sbt boot, and under the shared runner cap a job slot is the scarce
thing. So the cheap source checks share one job, and the specs `sbt test` excludes run in the Test job after it, reusing
its compiled classes. Each check is still its own step and runs even when an earlier one failed, so one red check never
hides another.
"""

from __future__ import annotations

import re
import unittest
from pathlib import Path

_CI = (Path(__file__).resolve().parent.parent / ".github" / "workflows" / "ci.yml").read_text()


def _jobs() -> list[str]:
    return re.findall(r"^  ([A-Za-z0-9_-]+):\s*$", _CI.split("\njobs:\n", 1)[1], re.M)


def _job(name: str) -> str:
    body = _CI.split("\njobs:\n", 1)[1]
    lines = body.splitlines()
    start = lines.index(f"  {name}:")
    end = next((i for i in range(start + 1, len(lines)) if re.match(r"^  [A-Za-z0-9_-]+:\s*$", lines[i])), len(lines))
    return "\n".join(lines[start:end])


def _steps(job: str) -> list[str]:
    return re.split(r"\n      - ", job)[1:]


def _step_running(job: str, command: str) -> str:
    return next(step for step in _steps(job) if command in step)


class JobLayoutTests(unittest.TestCase):
    def test_the_sbt_check_jobs_are_folded_into_one(self) -> None:
        # wake-train is not a check: it only dispatches the next merge train step on a train branch. sdl-native is the
        # SDL3 binding's own job (a built libSDL3 and the specs tagged SdlNativeTest), kept apart from Test.
        # aot-cache trains the start-up cache from the assembled jar, which no other job builds (#3271).
        # master-changes says whether a push to master changes anything the benchmarks measure, and draft-changes
        # which of the costlier jobs a draft's changes call for.
        self.assertEqual(["master-changes", "draft-changes", "checks", "scripts", "aot-cache", "test", "test-gate", "sdl-native", "perf-compile", "perf", "perf-2x", "wake-train"], _jobs())

    def test_the_aot_cache_job_trains_from_the_jar_it_assembles(self) -> None:
        job = _job("aot-cache")
        steps = _steps(job)
        assemble = next(i for i, step in enumerate(steps) if "sbt -v assembly" in step)
        train = next(i for i, step in enumerate(steps) if "scripts/check-aot-trains.sh target/scala-*/Serenity.jar" in step)
        self.assertLess(assemble, train)
        self.assertIn("xvfb-run", steps[train])

    def test_only_a_push_to_master_asks_whether_it_changes_what_the_benchmarks_measure(self) -> None:
        job = _job("master-changes")
        self.assertIn("\n    if: github.event_name == 'push'\n", job)
        self.assertIn('python3 -m scripts.master_changes "${BEFORE}" HEAD', job)
        self.assertIn("BEFORE: ${{ github.event.before }}", job)

    def test_the_benchmarks_skip_a_master_push_that_changes_nothing_they_measure(self) -> None:
        # perf and perf-2x need perf-compile, so skipping it skips them; every other event leaves the answer empty.
        job = _job("perf-compile")
        self.assertIn("\n    needs: master-changes\n", job)
        self.assertIn("\n    if: \"!cancelled() && needs.master-changes.outputs.perf != 'false' && (", job)

    def test_only_a_draft_pull_request_asks_which_costlier_jobs_its_changes_call_for(self) -> None:
        job = _job("draft-changes")
        self.assertIn("\n    if: github.event_name == 'pull_request' && github.event.pull_request.draft\n", job)
        self.assertIn("python3 -m scripts.draft_changes HEAD^1 HEAD", job)
        self.assertIn("fetch-depth: 2", job)

    def test_a_draft_runs_the_sdl_and_script_jobs_only_when_its_changes_call_for_them(self) -> None:
        # Anything but an explicit "false" runs the job: a ready pull request, a train, master, or a failed answer.
        for name, output in (("sdl-native", "sdl"), ("scripts", "scripts")):
            with self.subTest(job=name):
                job = _job(name)
                self.assertIn("\n    needs: draft-changes\n", job)
                self.assertIn(f"\n    if: \"!cancelled() && needs.draft-changes.outputs.{output} != 'false'\"\n", job)

    def test_the_aot_cache_job_skips_draft_pull_requests_and_runs_everywhere_else(self) -> None:
        # A draft push is paid for many times over while a worker iterates; the AOT trains still run on a ready pull
        # request, on the merge train that tests it and on master, so a broken cache is caught before it merges.
        self.assertIn(
            "\n    if: github.event_name != 'pull_request' || !github.event.pull_request.draft\n",
            _job("aot-cache"),
        )

    def test_every_job_has_a_time_limit_so_a_hang_cannot_hold_a_runner_for_six_hours(self) -> None:
        for name in _jobs():
            with self.subTest(job=name):
                self.assertRegex(_job(name), r"\n    timeout-minutes: \d+\n")

    def test_every_source_check_still_runs_in_the_checks_job(self) -> None:
        job = _job("checks")
        for command in (
            'scalafmtAll "Compile / scalafix" "Test / scalafix"',
            "sbt -v checkTestShards",
            "git diff --exit-code",
            "sbt -v architectureCheck",
            "project/architecture-baseline.tsv",
            "'^+# paydown:'",
            "sbt -v checkThirdPartyNotices",
        ):
            with self.subTest(command=command):
                self.assertIn(command, job)

    def test_a_failed_check_does_not_hide_the_ones_after_it(self) -> None:
        steps = _steps(_job("checks"))
        first_check = next(i for i, step in enumerate(steps) if "scalafmtAll" in step)
        for step in steps[first_check + 1 :]:
            with self.subTest(step=step.splitlines()[0]):
                self.assertRegex(step, r"\n        if: (\$\{\{ !cancelled\(\) \}\}|github.event_name == 'pull_request' && !cancelled\(\))\n")

    def test_the_excluded_specs_run_after_the_suite_on_its_compiled_classes(self) -> None:
        job = _job("test")
        steps = _steps(job)
        suite = next(i for i, step in enumerate(steps) if "sbt -v test" in step)
        for command in ("sbt -v realBoundaryTest", "sbt -v heapMeasurementTest"):
            with self.subTest(command=command):
                step = _step_running(job, command)
                self.assertGreater(steps.index(step), suite)
                self.assertNotIn("clean", step)
                # On one shard only (#2464 item 5), and even when that shard's suite failed.
                self.assertIn("        if: ${{ !cancelled() && matrix.shard == 2 }}\n", step + "\n")

    def test_they_run_after_the_suite_diagnostics_are_uploaded_so_their_jvm_cannot_overwrite_the_gc_log(self) -> None:
        steps = _steps(_job("test"))
        upload = next(i for i, step in enumerate(steps) if "name: jvm-diag-linux" in step)
        boundary = next(i for i, step in enumerate(steps) if "realBoundaryTest" in step)
        self.assertGreater(boundary, upload)

    def test_the_test_job_records_the_machine_paging_before_the_suite_starts(self) -> None:
        steps = _steps(_job("test"))
        sampler = next(i for i, step in enumerate(steps) if "sample-linux-memory.sh" in step)
        suite = next(i for i, step in enumerate(steps) if "sbt -v test" in step)
        self.assertLess(sampler, suite)
        line = next(l for l in steps[sampler].splitlines() if "sample-linux-memory.sh" in l)
        self.assertIn("nohup bash .github/scripts/sample-linux-memory.sh loop jvm-diag 5", line)
        # In the background, so the sampler can neither hold the step open nor fail it.
        self.assertTrue(line.rstrip().endswith("&"))

    def test_the_test_job_warms_the_gl_stack_before_the_suite_without_being_able_to_fail_it(self) -> None:
        steps = _steps(_job("test"))
        warm = next(i for i, step in enumerate(steps) if "warm-page-cache.sh gl" in step)
        suite = next(i for i, step in enumerate(steps) if "sbt -v test" in step)
        self.assertLess(warm, suite)
        self.assertIn("continue-on-error: true", steps[warm])

    def test_the_warm_up_runs_beside_the_compile_not_before_it_and_keeps_its_log(self) -> None:
        # It took a median of 9.5 s a job on its own (#3435); the compile `sbt -v test` starts with takes minutes, and
        # the first GL context comes only once the suite runs.
        line = next(l for l in _step_running(_job("test"), "warm-page-cache.sh gl").splitlines() if "warm-page-cache.sh" in l)
        self.assertIn("nohup bash .github/scripts/warm-page-cache.sh gl > jvm-diag/warm-page-cache.log", line)
        self.assertTrue(line.rstrip().endswith("&"))

    def test_the_warm_up_tests_run_with_the_other_script_tests(self) -> None:
        self.assertIn("scripts.test_warm_page_cache", _CI)

    def test_the_linux_sampler_tests_run_with_the_other_script_tests(self) -> None:
        self.assertIn("scripts.test_sample_linux_memory", _CI)


if __name__ == "__main__":
    unittest.main()
