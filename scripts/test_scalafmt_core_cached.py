#!/usr/bin/env python3
"""Checks that the build resolves the scalafmt core .scalafmt.conf names, so CI's sbt cache holds it (#2464):

    python3 -m unittest scripts.test_scalafmt_core_cached -v

sbt-scalafmt downloads that core the first time it formats, and no other task fetched it, so the cache CI restores never
held it and every Style run went to Maven Central for it. On 2026-12-21 and 2026-12-22 that fetch failed on every
attempt within a second (runs 50830952469 and 51009933607, the second through #2906's three retries). Resolving the core
in a meta-build configuration nothing compiles against fetches it with the rest of the build's dependencies, and a change
to project/plugins.sbt gives the cache a new key, so it is saved with the core in it.
"""

from __future__ import annotations

import re
import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_PLUGINS = (_ROOT / "project" / "plugins.sbt").read_text()
_SCALAFMT_CONF = (_ROOT / ".scalafmt.conf").read_text()


class ScalafmtCoreResolvedByTheBuildTests(unittest.TestCase):
    def test_the_meta_build_resolves_the_scalafmt_core_sbt_scalafmt_loads(self) -> None:
        # sbt-scalafmt loads the core built for the meta-build's Scala, 2.12.
        self.assertIn('"org.scalameta" % "scalafmt-core_2.12"', _PLUGINS)

    def test_it_resolves_in_a_hidden_configuration_so_nothing_compiles_against_it(self) -> None:
        self.assertRegex(_PLUGINS, r'val (\w+) = config\("scalafmt-core"\)\.hide\n')
        config = re.search(r'val (\w+) = config\("scalafmt-core"\)\.hide', _PLUGINS).group(1)
        self.assertIn(f"ivyConfigurations += {config}", _PLUGINS)
        self.assertRegex(_PLUGINS, rf'"scalafmt-core_2\.12" % \w+ % {config}\b')

    def test_the_version_is_read_from_the_scalafmt_conf_so_the_two_cannot_drift(self) -> None:
        self.assertIn('".scalafmt.conf"', _PLUGINS)
        self.assertRegex(_SCALAFMT_CONF, r"(?m)^version\s*=\s*\S+")
        self.assertNotRegex(_PLUGINS, r'"scalafmt-core_2\.12" % "\d')


if __name__ == "__main__":
    unittest.main()
