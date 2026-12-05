package com.serenity.ui.renderer

import java.awt.Font

import com.serenity.state.models.{Focus, PaneId}
import com.serenity.state.undo.{HistoryEntry, UndoState}
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.layout.{TextLayoutSnapshot, WrappedLineCache}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the caches that distinct, ever-changing lines fill hold at most, however long an editing session runs (#1798):
  * the soak plateaued at these caps, and this keeps them from drifting.
  */
class RenderCachesBoundedSpec extends AnyFlatSpec with Matchers:

  private val distinctLines = 6000

  private def lineOf(index: Int): String =
    s"line $index the quick brown fox jumps over the lazy dog and keeps going until it wraps a few times over"

  "The grapheme segmentation cache" should "hold at most 4096 entries and the wrapped-line character cap under many distinct lines" in {
    val cache = GraphemeSegmentationCache()
    (0 until distinctLines).foreach { index =>
      val _ = cache.spansFor(lineOf(index))
      cache.entryCount should be <= 4096
      cache.retainedChars should be <= WrappedLineCache.DefaultMaxChars
    }
    cache.entryCount should be > 0
  }

  "The wrapped-line cache" should "hold at most 4096 lines and its character cap under many distinct lines" in {
    val cache = TestMeasure.wrapCache()
    val font  = AwtFonts.spec(Font(Font.SANS_SERIF, Font.PLAIN, 13))
    (0 until distinctLines).foreach { index =>
      val _ = TextLayoutSnapshot.boundedVisualLinesForText(lineOf(index), 0, 180, font, wrapCache = cache)
      cache.size should be <= WrappedLineCache.DefaultMaxLines
      cache.retainedChars should be <= WrappedLineCache.DefaultMaxChars
    }
  }

  "The undo history" should "hold at most its default depth of undo and of redo steps" in {
    def entry(marker: Int): HistoryEntry =
      HistoryEntry.PanelChange(Nil, None, None, Focus.EditorPane(PaneId(marker)))
    val pushed =
      (0 until distinctLines).foldLeft(UndoState())((state, index) =>
        state.pushUndo(entry(index), clearRedo = false).pushRedo(entry(index))
      )
    pushed.undoStack.size shouldBe UndoState.DefaultMaxUndoDepth
    pushed.redoStack.size shouldBe UndoState.DefaultMaxUndoDepth
  }
