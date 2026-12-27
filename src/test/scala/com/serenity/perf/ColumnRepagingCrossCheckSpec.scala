package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.rope.Balance
import com.serenity.state.manager.ScrollCountExecutor
import com.serenity.testkit.{ReleasesStateManagers, TestMeasure}
import com.serenity.ui.layout.{LayoutMemos, TextLayoutSnapshot, WrappedLineCache}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The ereader's own typing, keystroke after keystroke, with every page laid out after an edit checked against the page
  * laid out from nothing ([[com.serenity.ui.layout.ColumnPages]]'s cross-check): measured text, real wrapping, the
  * fresh-text ring of the benchmark.
  */
class ColumnRepagingCrossCheckSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  "Every page laid out while typing into the ereader" should "be the page laid out from nothing" in {
    val memos = LayoutMemos(ScrollCountExecutor.shared, () => Some(TestMeasure.measurer), columnPagesCrossCheck = true)
    val cache = WrappedLineCache.sharing(memos)
    val states =
      FreshTyping.statesOf(LaptopFrameBenchmarks.proseStateManager(config = EreaderTypingBenchmarks.config)._1, 40)
    states.foreach { state =>
      state.activeBuffer.foreach { buffer =>
        val _ = TextLayoutSnapshot.columnChunksForBuffer(
          buffer,
          columnWidthPx = 360,
          font = LaptopFrameBenchmarks.textFont,
          columnCount = 4,
          wrapCache = cache
        )
      }
    }
    memos.columnPages.mismatches shouldBe 0L
  }
