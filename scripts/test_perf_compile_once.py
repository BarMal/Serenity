#!/usr/bin/env python3
"""Checks that the benchmark shards restore one compile instead of each compiling both sides (#2464 item 3):

    python3 -m unittest scripts.test_perf_compile_once -v

Each 1x and 2x shard compiled the base and the head side by side on its own 4-vCPU runner, about 11 minutes of a
40-minute job (train run 50848508924), where one compile alone takes about 400 s (#2618). A `perf-compile` job now
compiles each side once, on its own runner, at the same paths the shards use, and the shards restore both outputs the
way Cross-OS Test Shards does (download, extract, then a `Test/compile` that is a no-op when the restore matched).

The sbt cache is keyed on a hash of the checkout's build definition, which is the head's. The base side resolved
only the base's dependencies and then saved them under the head's key; master run 51206338158 did so, and #2970's Test
shard 2 restored that cache without asm 9.8 and was refused by Maven Central with a 429 fetching it. So the base side
keys its cache on the base's own build definition, copied into the workspace (hashFiles reads only workspace files)
before the cache step runs.
"""

from __future__ import annotations

import re
import subprocess
import tempfile
import unittest
from pathlib import Path

from scripts.test_ci_workflow import _PERF_2X_GATE, _PERF_GATE, _job

_ROOT = Path(__file__).resolve().parent.parent
_CI = (_ROOT / ".github" / "workflows" / "ci.yml").read_text()
_COPY = _ROOT / "ci" / "sbt" / "copy-build-definition.sh"


def _step(job: str, name: str) -> str:
    match = re.search(rf"      - name: {re.escape(name)}\n((?:        .*\n|\s*\n)+)", job + "\n")
    assert match is not None, f"no step named {name!r}"
    return match.group(1)


class PerfCompileJobTests(unittest.TestCase):
    def test_one_job_compiles_each_side_on_its_own_runner(self) -> None:
        job = _job("perf-compile")
        self.assertRegex(job, r"side: \[base, head\]")
        self.assertIn("Test/compile", job)

    def test_it_runs_whenever_either_benchmark_job_would(self) -> None:
        gate = f"({_PERF_GATE} || {_PERF_2X_GATE})"
        self.assertIn(
            f"    if: \"!cancelled() && needs.master-changes.outputs.perf != 'false' && {gate}\"\n", _job("perf-compile") + "\n"
        )

    def test_the_base_is_compiled_where_the_shards_benchmark_it(self) -> None:
        job = _job("perf-compile")
        self.assertIn('git worktree add --detach "$RUNNER_TEMP/base"', job)
        self.assertIn('-C "$RUNNER_TEMP/base" target project/target', job)

    def test_each_side_is_uploaded_as_one_archive(self) -> None:
        job = _job("perf-compile")
        self.assertIn("uses: actions/upload-artifact@v7", job)
        self.assertIn("name: perf-compiled-${{ matrix.side }}", job)


class PerfCompileCacheKeyTests(unittest.TestCase):
    def test_the_base_is_checked_out_before_the_cache_key_is_computed(self) -> None:
        job = _job("perf-compile")
        self.assertLess(job.index("- name: Check out the base commit"), job.index("- name: Restore the sbt cache"))

    def test_the_base_side_keys_its_cache_on_the_base_build_definition(self) -> None:
        job = _job("perf-compile")
        checkout = _step(job, "Check out the base commit")
        self.assertIn('ci/sbt/copy-build-definition.sh "$RUNNER_TEMP/base" .perf-base-build', checkout)
        cache = _step(job, "Restore the sbt cache")
        self.assertIn("uses: ./.github/actions/sbt-cache\n", cache)
        self.assertIn("root: ${{ matrix.side == 'base' && '.perf-base-build/' || '' }}\n", cache)


class CopyBuildDefinitionTests(unittest.TestCase):
    """The copy holds what setup-java's sbt key hashes by default: **/*.sbt, **/project/build.properties,
    **/project/**.scala and **/project/**.sbt. Like those patterns, it takes any directory named project."""

    def setUp(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        self.source = self.root / "source"
        files = {
            "build.sbt": "lazy val root = project",
            "modules/app/build.sbt": "name := \"app\"",
            "project/build.properties": "sbt.version=1.11.7",
            "project/plugins.sbt": "addSbtPlugin(\"a\" % \"b\" % \"1\")",
            "project/Dependencies.scala": "object Dependencies",
            "project/project/metals.sbt": "// metals",
            "src/main/scala/com/serenity/project/Model.scala": "object Model",
            "README.md": "readme",
        }
        for name, text in files.items():
            path = self.source / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text)
        (self.source / "project" / "target").mkdir()
        (self.source / "project" / "target" / "Generated.scala").write_text("untracked")
        git = ["git", "-C", str(self.source), "-c", "user.name=t", "-c", "user.email=t@t"]
        subprocess.run(["git", "init", "-q", str(self.source)], check=True)
        subprocess.run([*git, "add", *files], check=True)
        subprocess.run([*git, "commit", "-q", "-m", "build"], check=True)

    def _copy(self) -> set[str]:
        destination = self.root / "workspace" / ".perf-base-build"
        subprocess.run(["bash", str(_COPY), str(self.source), str(destination)], check=True, timeout=60)
        return {str(path.relative_to(destination)) for path in destination.rglob("*") if path.is_file()}

    def test_it_copies_the_tracked_build_definition_with_its_paths(self) -> None:
        self.assertEqual(
            {
                "build.sbt",
                "modules/app/build.sbt",
                "project/build.properties",
                "project/plugins.sbt",
                "project/Dependencies.scala",
                "project/project/metals.sbt",
                "src/main/scala/com/serenity/project/Model.scala",
            },
            self._copy(),
        )

    def test_the_copies_keep_their_contents(self) -> None:
        self._copy()
        copied = self.root / "workspace" / ".perf-base-build" / "project" / "build.properties"
        self.assertEqual("sbt.version=1.11.7", copied.read_text())


class PerfShardRestoreTests(unittest.TestCase):
    def test_the_shards_wait_for_the_compile_and_no_longer_compile_side_by_side(self) -> None:
        for name in ("perf", "perf-2x"):
            with self.subTest(job=name):
                job = _job(name)
                self.assertIn("    needs: perf-compile\n", job + "\n")
                self.assertNotIn("Compile base and head side by side", job)

    def test_the_shards_restore_both_sides_where_they_were_compiled(self) -> None:
        for name in ("perf", "perf-2x"):
            with self.subTest(job=name):
                restore = _step(_job(name), "Restore the compiled base and head")
                self.assertIn('tar xf perf-compiled-base/compiled-base.tar -C "$RUNNER_TEMP/base"', restore)
                self.assertIn("tar xf perf-compiled-head/compiled-head.tar", restore)

    def test_a_restore_that_did_not_match_is_recompiled_and_named(self) -> None:
        for name in ("perf", "perf-2x"):
            with self.subTest(job=name):
                check = _step(_job(name), "Check the restored build output")
                self.assertIn("Test/compile", check)
                self.assertIn("::warning::", check)

    def test_the_restore_happens_before_any_benchmark_runs(self) -> None:
        for name in ("perf", "perf-2x"):
            with self.subTest(job=name):
                job = _job(name)
                self.assertLess(
                    job.index("- name: Check the restored build output"),
                    job.index("- name: Run performance benchmarks on base and head"),
                )


if __name__ == "__main__":
    unittest.main()
