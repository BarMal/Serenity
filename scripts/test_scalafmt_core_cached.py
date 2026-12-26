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
credentials. A failed warm-up fails the build: actions/cache saves at the end of any job that succeeds, so a job that went
on without the core would save an incomplete cache under a new key, and every later run would restore it exactly. The
Style job then resolves the core again with the network cut, which fails if the cache it restored lacks anything
formatting reads. The cache key covers .scalafmt.conf, so a new scalafmt version starts a new cache.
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
_CI = (_ROOT / ".github" / "workflows" / "ci.yml").read_text()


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

    def test_a_failed_warmup_fails_the_build(self) -> None:
        # A job that went on without the core would still save the cache, without what formatting reads.
        task = re.search(r"scalafmtWarmup := \{(.*?)\n    \},", _BUILD, re.S).group(1)
        self.assertIn("sys.error(", task)
        self.assertNotIn("log.warn(", task)

    def test_a_thrown_download_error_is_caught_too(self) -> None:
        # scalafmt-dynamic 3.7.13 throws ScalafmtDynamicError.CannotDownload out of format() as well as reporting it:
        # offline, that failed the whole build load until it was caught here.
        self.assertRegex(_WARMUP, r"try \{\n\s+Scalafmt")
        self.assertIn("case NonFatal(e) => errors += causes(e)", _WARMUP)

    def test_a_refused_download_is_retried_like_any_other(self) -> None:
        # scalafmt-dynamic says "failed to download", which ci/sbt/retry-on-fetch-failure.sh retries; the warm-up passes
        # it on unchanged.
        self.assertNotIn('.replace("failed to download"', _WARMUP)


class WiringTests(unittest.TestCase):
    def test_every_ci_build_load_runs_the_warmups_first(self) -> None:
        self.assertIn('lazy val styleToolWarmups = List("app/scalafmtWarmup", "app/scalafix --version")', _BUILD)
        self.assertRegex(_BUILD, r'if \(sys\.env\.get\("CI"\)\.contains\("true"\)\) styleToolWarmups ::: \w+ else \w+')

    def test_the_scalafix_cli_is_warmed_through_sbt_scalafix_itself(self) -> None:
        # sbt-scalafix 0.12.1 fetches scalafix-cli with its own coursier, apart from sbt, the first time a scalafix
        # task runs; --version takes that path (ScalafixInterface.apply) without running a rule. A Style run that
        # restored a cache saved by a job that never ran scalafix fetched it from Maven Central and got HTTP 429 on all
        # four attempts (job 160378434789).
        self.assertIn('"app/scalafix --version"', _BUILD)

    def test_sbt_scalafmt_says_why_it_failed_on_ci(self) -> None:
        self.assertIn('Global / scalafmtDetailedError := sys.env.get("CI").contains("true")', _BUILD)

    def test_the_meta_build_no_longer_resolves_the_core_itself(self) -> None:
        # sbt's own resolution of the core can never fetch what scalafmt-dynamic reads, so it only hid the gap.
        self.assertNotIn("scalafmt-core_2.12", _PLUGINS)
        self.assertNotIn('config("scalafmt-core")', _PLUGINS)

    def test_the_cache_key_covers_the_scalafmt_version(self) -> None:
        self.assertIn("format('{0}.scalafmt.conf', inputs.root)", _CACHE)


class OfflineCheckTests(unittest.TestCase):
    """The Style job runs the warm-ups again with the network cut, after a build load has run them and before the style
    tasks can fetch anything themselves. Under #2935 this failed: the scala-reflect 2.12.18 POM was never cached."""

    _STEP = re.search(r"      - name: Check the style tools resolve offline\n(.*?)\n\n", _CI, re.S)

    def test_the_style_job_has_it(self) -> None:
        self.assertIsNotNone(self._STEP, "ci.yml has no 'Check the style tools resolve offline' step")

    def test_it_runs_the_warmup_with_every_proxy_pointing_nowhere(self) -> None:
        step = self._STEP.group(1)
        for prop in ("-Dhttp.proxyHost=127.0.0.1", "-Dhttp.proxyPort=9", "-Dhttps.proxyHost=127.0.0.1", "-Dhttps.proxyPort=9"):
            self.assertIn(prop, step)
        self.assertIn("JAVA_TOOL_OPTIONS:", step)
        self.assertRegex(step, r'run: ci/sbt/retry-on-fetch-failure\.sh sbt -v app/scalafmtWarmup "app/scalafix --version"$')

    def test_its_retries_do_not_wait(self) -> None:
        # Every sbt run in CI goes through the retry (test_retry_on_fetch_failure), but offline a retry can only fail the
        # same way, so it must not sleep the 60 s, 120 s and 240 s between attempts.
        self.assertIn("FETCH_RETRY_SLEEP: '0'", self._STEP.group(1))

    def test_it_runs_after_a_warming_build_load_and_before_formatting(self) -> None:
        offline = _CI.index("- name: Check the style tools resolve offline")
        self.assertLess(_CI.index("sbt -v checkTestShards"), offline)
        self.assertLess(offline, _CI.index("sbt -v scalafmtAll"))


if __name__ == "__main__":
    unittest.main()
