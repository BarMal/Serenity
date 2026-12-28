package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The rows that ask how performance scales with many open buffers and split panes (#2478). */
class ScalingBenchmarksSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private def rows = ScalingBenchmarks.benchmarks()

  private val expectedNames: Set[String] =
    (for
      open <- List(1, 20)
      kind <- List("code", "prose")
    yield s"buffers.switch_cold_frame.open_$open.$kind.skia_raster").toSet ++
      (for
        panes  <- List(1, 2, 4)
        action <- List("typing_frame", "scroll_line_frame", "page_down_frame")
      yield s"panes.split$panes.$action.skia_raster").toSet +
      "scrollbar.four_panes.all_bars"

  "The scaling rows" should "be the four cold-frame rows, the nine split-frame rows and the late-bar row" in {
    rows.map(_.name).toSet shouldBe expectedNames
    rows.map(_.name).distinct should have size rows.size
  }

  it should "all be excluded from the perf gate but the two the owner moved into it on 2026-11-20" in {
    rows.map(_.name).filterNot(PerfGateExclusions.covers).toSet shouldBe
      Set("buffers.switch_cold_frame.open_20.prose.skia_raster", "scrollbar.four_panes.all_bars")
  }

  it should "verify, and then run once, without failing" in
    rows.foreach { row =>
      withClue(row.name) {
        row.verify()
        row.run()
      }
    }

  it should "verify the split frames again after an odd number of timed frames" in
    rows.filter(_.name.startsWith("panes.")).foreach { row =>
      withClue(row.name) {
        row.verify()
        row.run()
        row.verify()
      }
    }
