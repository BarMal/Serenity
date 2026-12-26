#!/usr/bin/env python3
"""Checks that CI's sbt cache holds everything sbt-scalafmt downloads before it formats (#2464):

    python3 -m unittest scripts.test_scalafmt_core_cached -v

sbt-scalafmt loads the scalafmt core that .scalafmt.conf names through scalafmt-dynamic, which resolves it with its own
coursier, apart from sbt. Resolving the core in the meta-build (#2935) was not enough: sbt pins scala-reflect to its own
2.12 version, so the scala-reflect 2.12.18 POM the core declares, which scalafmt-dynamic reads, never reached the cache.
Every Style run whose cache another job had saved fetched it from Maven Central, and on a runner Maven Central was
refusing that failed on every attempt within seconds ("failed to download [.scalafmt.conf]", ten times in the week to
2026-12-26). Offline, scalafmt fails with that message without the POM and passes with it.

So every CI build load resolves the core through scalafmt-dynamic itself, with sbt-scalafmt's repositories and
credentials, and whichever job saves the cache saves what formatting needs; the cache key covers .scalafmt.conf, so a
new scalafmt version starts a new cache.
"""

from __future__ import annotations

import re
import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_BUILD = (_ROOT / "build.sbt").read_text()
_PLUGINS = (_ROOT / "project" / "plugins.sbt").read_text()
_WARMUP = (_ROOT / "project" / "ScalafmtWarmup.scala").read_text()
_CACHE = (_ROOT / ".github" / "actions" / "sbt-cache" / "action.yml").read_text()


class WarmupTests(unittest.TestCase):
    def test_resolves_through_scalafmt_dynamic_itself(self) -> None:
        self.assertRegex(_WARMUP, r"Scalafmt\n\s+\.create\(loader\)")
        self.assertIn(".withMavenRepositories(repositories: _*)", _WARMUP)
        self.assertIn(".withRepositoryCredentials(credentials: _*)", _WARMUP)
        self.assertIn(".format(", _WARMUP)

    def test_uses_the_repositories_and_credentials_sbt_scalafmt_passes(self) -> None:
        # sbt-scalafmt 2.5.2's FormatSession: fullResolvers' Maven roots, and credentials made direct.
        task = re.search(r"scalafmtWarmup := \{(.*?)\n    \},", _BUILD, re.S)
        assert task is not None, "build.sbt defines no scalafmtWarmup task in the app project"
        body = task.group(1)
        self.assertIn("(Compile / fullResolvers).value.collect { case r: MavenRepository => r.root }", body)
        self.assertIn("Credentials.toDirect", body)
        self.assertIn('".scalafmt.conf"', body)

    def test_a_failed_warmup_warns_instead_of_failing_the_build(self) -> None:
        task = re.search(r"scalafmtWarmup := \{(.*?)\n    \},", _BUILD, re.S).group(1)
        self.assertIn("log.warn(", task)
        self.assertNotIn("sys.error", task)

    def test_a_thrown_download_error_is_caught_too(self) -> None:
        # scalafmt-dynamic 3.7.13 throws ScalafmtDynamicError.CannotDownload out of format() as well as reporting it:
        # offline, that failed the whole build load until it was caught here.
        self.assertRegex(_WARMUP, r"try \{\n\s+Scalafmt")
        self.assertIn("case NonFatal(e) => errors += causes(e)", _WARMUP)

    def test_its_warning_cannot_set_off_the_fetch_retry(self) -> None:
        # ci/sbt/retry-on-fetch-failure.sh reruns a failed command whose output says "failed to download"; a warning
        # from a warmup that the command went on without must not make a real test failure run four times.
        self.assertIn('.replace("failed to download", "could not download")', _WARMUP)


class WiringTests(unittest.TestCase):
    def test_every_ci_build_load_runs_it_first(self) -> None:
        self.assertRegex(_BUILD, r'if \(sys\.env\.get\("CI"\)\.contains\("true"\)\) "app/scalafmtWarmup" :: \w+ else \w+')

    def test_sbt_scalafmt_says_why_it_failed_on_ci(self) -> None:
        self.assertIn('Global / scalafmtDetailedError := sys.env.get("CI").contains("true")', _BUILD)

    def test_the_meta_build_no_longer_resolves_the_core_itself(self) -> None:
        # sbt's own resolution of the core can never fetch what scalafmt-dynamic reads, so it only hid the gap.
        self.assertNotIn("scalafmt-core_2.12", _PLUGINS)
        self.assertNotIn('config("scalafmt-core")', _PLUGINS)

    def test_the_cache_key_covers_the_scalafmt_version(self) -> None:
        self.assertIn("format('{0}.scalafmt.conf', inputs.root)", _CACHE)


if __name__ == "__main__":
    unittest.main()
