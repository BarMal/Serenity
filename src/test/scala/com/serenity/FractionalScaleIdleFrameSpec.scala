package com.serenity

import com.serenity.diagnostics.FrameCounter
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** At a scale that is not a whole number, the last row's band can end part way through a device pixel that the room
  * below the rows shares. The row owns that pixel: a frame nothing damaged must redraw no row for it, and a frame in
  * which the row leaves must still clear it. The window is 615 logical pixels tall so that the last band ends mid-pixel
  * at each of 1.25x, 1.5x and 1.75x.
  */
class FractionalScaleIdleFrameSpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  override protected lazy val logicalH: Int = 615

  private val fullWidthDocument = Vector.tabulate(60)(line => s"$line " + "abcdefghij" * 40)

  private def viewing(lines: Vector[String]): AppState =
    stateOf(lines.mkString("\n"), CursorPosition(0, 0), topLine = 2)

  private def drawnAfter(before: AppState, after: AppState, scale: Double): FramePixels =
    val session = Session(scale)
    val _       = session.settle(before)
    session.draw(after, DamageProducer.forTransition(before, after))._1

  private def idleRowsDrawn(scale: Double): Long =
    val session = Session(scale)
    val _       = session.settle(viewing(fullWidthDocument))
    val _       = session.draw(viewing(fullWidthDocument), Damage.Nothing)
    session.lastFrame(FrameCounter.RowsDrawn)

  for scale <- Seq(1.0, 1.25, 1.5, 1.75, 2.0) do
    s"At ${scale}x, a frame nothing damaged" should "redraw no row" in {
      idleRowsDrawn(scale) shouldBe 0
    }

  for scale <- Seq(1.25, 1.5, 1.75) do
    s"At ${scale}x, a frame nothing damaged" should "equal a frame drawn from scratch" in {
      val session = Session(scale)
      val _       = session.settle(viewing(fullWidthDocument))
      differingPixels(
        session.draw(viewing(fullWidthDocument), Damage.Nothing)._1,
        cold(viewing(fullWidthDocument), scale)
      ) shouldBe
        empty
    }

    s"At ${scale}x, a frame scrolled down one line" should "equal a frame drawn from scratch, with no stale pixel" in {
      val scrolled = scrolledTo(viewing(fullWidthDocument), topLine = 3)
      differingPixels(drawnAfter(viewing(fullWidthDocument), scrolled, scale), cold(scrolled, scale)) shouldBe empty
    }

    s"At ${scale}x, a frame whose last line is deleted" should "clear the row that left, with no stale pixel" in {
      val before = viewing(fullWidthDocument.take(8))
      val after  = viewing(fullWidthDocument.take(7))
      differingPixels(drawnAfter(before, after, scale), cold(after, scale)) shouldBe empty
    }
