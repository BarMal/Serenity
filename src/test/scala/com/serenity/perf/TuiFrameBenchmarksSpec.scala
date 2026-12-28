package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.ExtendSelectionWordRight
import com.serenity.rope.Balance
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.Damage
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.tui.{TuiBenchmarkSession, TuiFrameTransition}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TuiFrameBenchmarksSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private given IORuntime = IORuntime.global
  private given Balance   = Balance.default

  private def rows: List[BenchmarkRunner.Benchmark] = TuiFrameBenchmarks.benchmarks

  "The terminal frame rows" should "time a typed letter, a wheel notch, a page and a whole keystroke" in {
    rows.map(_.name) shouldBe List(
      "tui.frame.typing.200x60",
      "tui.frame.scroll_3.200x60",
      "tui.frame.page_down.200x60",
      "tui.input.typing_keystroke.200x60"
    )
  }

  it should "each pass their own check before they are timed" in rows.foreach { row =>
    withClue(row.name) {
      row.prepare()
      noException should be thrownBy row.verify()
    }
  }

  it should "be declared by the suite with their allocation tracked" in {
    PerformanceBenchmarks.names should contain allElementsOf rows.map(_.name)
    rows.map(_.name).filterNot(BenchmarkRunner.tracksAllocation) shouldBe empty
  }

  "A terminal frame transition" should "report a step that shows nothing new" in {
    val size    = ViewportSize(80, 24)
    val session = TuiBenchmarkSession.holding(BenchmarkFixtures.loremIpsumProse(20), size)
    val state   = session.state

    TuiFrameTransition(state, state, size, RenderCaches.create()).problems should have size 2
  }

  // A selection, as the planner finds changed text by itself and depends on the reported damage for the rest.
  it should "report the row a frame leaves stale when its damage names another one" in {
    val size     = ViewportSize(80, 24)
    val session  = TuiBenchmarkSession.holding(BenchmarkFixtures.loremIpsumProse(20), size)
    val before   = session.state
    val otherRow = before.focusedBufferId.map(Damage.BufferRows(_, Set(4))).getOrElse(fail("no buffer has focus"))
    session.press(ExtendSelectionWordRight)
    val after = session.state

    TuiFrameTransition(before, after, size, RenderCaches.create()).problems shouldBe empty
    TuiFrameTransition(
      before,
      after,
      size,
      RenderCaches.create(),
      damageOf = (_, _) => otherRow
    ).problems should not be empty
  }
