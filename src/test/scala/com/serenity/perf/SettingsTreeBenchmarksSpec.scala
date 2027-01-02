package com.serenity.perf

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SettingsTreeBenchmarksSpec extends AnyFlatSpec with Matchers:

  "The settings tree benchmarks" should "cover opening Settings and changing a value, and pass their own checks" in {
    val benchmarks = SettingsTreeBenchmarks.benchmarks()

    benchmarks.map(_.name) shouldBe
      List("command_runner.settings_tree.open", "command_runner.settings_tree.value_changed")
    benchmarks.foreach(_.verify())
  }
