#!/usr/bin/env python3
"""Checks which of CI's costlier jobs a draft pull request's changes call for:

    python3 -m unittest scripts.test_draft_changes -v
"""

from __future__ import annotations

import contextlib
import io
import subprocess
import tempfile
import unittest
from pathlib import Path

from scripts import draft_changes

_ROOT = Path(__file__).resolve().parent.parent


class SdlJobTests(unittest.TestCase):
    def test_the_binding_the_gl_host_and_what_builds_or_runs_them_count(self) -> None:
        for file in (
            "src/main/scala/com/serenity/ui/sdl/SdlGlWindow.scala",
            "src/main/scala/com/serenity/ui/skia/SkiaGlPresenter.scala",
            "src/test/resources/sdl3/layout.txt",
            "ci/sdl3/layout.c",
            "ci/apt/install-packages.sh",
            ".github/actions/build-sdl3/action.yml",
            ".github/workflows/ci.yml",
            "build.sbt",
            "project/Dependencies.scala",
        ):
            with self.subTest(file):
                self.assertTrue(draft_changes.needs_sdl([file], tagged_specs=frozenset()))

    def test_a_spec_the_job_runs_counts(self) -> None:
        spec = "src/test/scala/com/serenity/ui/terminal/AwtScreenInfoSpec.scala"
        self.assertTrue(draft_changes.needs_sdl([spec], tagged_specs=frozenset({spec})))

    def test_prose_code_elsewhere_and_documents_do_not_count(self) -> None:
        files = ["src/main/scala/com/serenity/richtext/HeadingReformat.scala", "README.md", "docs/user/guide.md"]
        self.assertFalse(draft_changes.needs_sdl(files, tagged_specs=frozenset()))

    def test_the_specs_the_job_runs_are_found_by_their_tags(self) -> None:
        tagged = draft_changes.tagged_specs(_ROOT)
        self.assertIn("src/test/scala/com/serenity/ui/sdl/SdlBindingSpec.scala", tagged)
        self.assertIn("src/test/scala/com/serenity/ui/terminal/AwtScreenInfoSpec.scala", tagged)
        self.assertNotIn("src/test/scala/com/serenity/testkit/SdlNativeTest.scala", tagged)


class ScriptTestsJobTests(unittest.TestCase):
    def test_anything_outside_the_sources_counts(self) -> None:
        for file in ("scripts/merge_train.py", ".github/workflows/ci.yml", "bench/ci/perf-assembly-app.sbt", "README.md"):
            with self.subTest(file):
                self.assertTrue(draft_changes.needs_script_tests([file], read_sources=frozenset()))

    def test_a_source_a_script_reads_counts(self) -> None:
        source = "src/main/scala/com/serenity/input/ClipboardFailure.scala"
        self.assertTrue(draft_changes.needs_script_tests([source], read_sources=frozenset({source})))

    def test_other_sources_do_not_count(self) -> None:
        files = ["src/main/scala/com/serenity/richtext/HeadingReformat.scala", "src/test/scala/com/serenity/XSpec.scala"]
        self.assertFalse(draft_changes.needs_script_tests(files, read_sources=frozenset()))

    def test_the_sources_scripts_read_are_found_in_the_scripts(self) -> None:
        self.assertIn(
            "src/main/scala/com/serenity/input/ClipboardFailure.scala", draft_changes.sources_read_by_scripts(_ROOT)
        )


class CommandTests(unittest.TestCase):
    def test_it_prints_both_answers_for_the_changes_between_two_commits(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            git = ["git", "-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "commit.gpgsign=false"]

            def commit(path: str) -> None:
                file = root / path
                file.parent.mkdir(parents=True, exist_ok=True)
                file.write_text(path)
                subprocess.run([*git, "add", "."], cwd=root, check=True)
                subprocess.run([*git, "commit", "-qm", path], cwd=root, check=True)

            subprocess.run(["git", "init", "-q"], cwd=root, check=True)
            commit("README.md")
            commit("src/main/scala/com/serenity/richtext/Prose.scala")
            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                draft_changes.main(["HEAD^1", "HEAD"], root=root)

        self.assertEqual("sdl=false\nscripts=false\n", out.getvalue())


if __name__ == "__main__":
    unittest.main()
