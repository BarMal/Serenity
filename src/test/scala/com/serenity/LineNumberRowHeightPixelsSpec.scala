package com.serenity

import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A one-line scroll of a prose pane whose rows are shorter, or taller, than the grid's cells moves the rows it keeps
  * and numbers the rows it brings in, so the frame equals one drawn from scratch: no number missing above the newly
  * numbered rows, and none left over in the cells below the last row.
  */
abstract class LineNumberRowHeightPixelsBehaviour(prose: FontSpec, shorter: Boolean)
    extends AnyFlatSpec
    with Matchers
    with PersistedFrameFixture:

  override protected val textFont: FontSpec = prose

  private val lines = Vector.tabulate(200)(line => s"Paragraph $line")

  private val rows = s"rows of ${TestMeasure.cellMetrics(prose).lineHeight}px on cells of ${cellMetrics.lineHeight}px"

  "A prose pane" should s"have rows ${if shorter then "shorter" else "taller"} than its cells" in {
    val row = TestMeasure.cellMetrics(prose).lineHeight
    if shorter then row should be < cellMetrics.lineHeight else row should be > cellMetrics.lineHeight
  }

  it should "equal a frame drawn from scratch once scrolled down a line, and back" in {
    val top      = stateOf(lines.mkString("\n"), CursorPosition(0, 0))
    val scrolled = scrolledTo(top, 1)
    val session  = Session()

    val _         = session.settle(top)
    val (down, _) = session.draw(scrolled, DamageProducer.forTransition(top, scrolled))
    withClue(s"$rows, scrolled down: ")(differingPixels(down, cold(scrolled)) shouldBe empty)

    val (up, _) = session.draw(top, DamageProducer.forTransition(scrolled, top))
    withClue(s"$rows, scrolled back: ")(differingPixels(up, cold(top)) shouldBe empty)
  }

class ShortRowLineNumberPixelsSpec
    extends LineNumberRowHeightPixelsBehaviour(TestFontSpecs.logical("Serif", 9), shorter = true):
  override protected def frames: FrameBackend = SkiaFrames

class TallRowLineNumberPixelsSpec
    extends LineNumberRowHeightPixelsBehaviour(TestFontSpecs.logical("Serif", 16), shorter = false):
  override protected def frames: FrameBackend = SkiaFrames
