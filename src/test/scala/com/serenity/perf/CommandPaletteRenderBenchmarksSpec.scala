package com.serenity.perf

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CommandPaletteRenderBenchmarksSpec extends AnyFlatSpec with Matchers:

  "The command palette render benchmarks" should "paint the palette's and the command picker's rows as two-line and as one-line rows" in {
    CommandPaletteRenderBenchmarks.benchmarks().map(_.name) shouldBe List(
      "command_runner.palette.render_two_line",
      "command_runner.palette.render_one_line",
      "command_runner.picker.render_two_line",
      "command_runner.picker.render_one_line"
    )
  }

  they should "each paint visible rows" in
    CommandPaletteRenderBenchmarks.benchmarks().foreach(_.verify())
