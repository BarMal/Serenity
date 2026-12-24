package com.serenity

import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** At a scale that is not a whole number, a band a frame keeps can end part way through a device pixel. That pixel also
  * belongs to whatever lies beyond the band's edge, so clearing or repainting that neighbour overwrites the kept band's
  * share of it -- the smoothed edge of a header, say -- which nothing then draws again. A frame built on kept bands
  * must still equal one drawn from scratch, at every fractional scale.
  */
class FractionalScaleKeptEdgesSpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  private val fullWidthDocument = Vector.tabulate(60)(line => s"$line " + "abcdefghij" * 40)

  private def viewing: AppState = stateOf(fullWidthDocument.mkString("\n"), CursorPosition(0, 0), topLine = 2)

  private def held(state: AppState): AppState =
    state.copy(runtime =
      state.runtime.copy(pointerGesture =
        state.runtime.pointerGesture.copy(scrollbarGrab = Some(ScrollbarGrab(paneId, grabOffsetPx = 6)))
      )
    )

  private def drawnAfter(before: AppState, after: AppState, scale: Double): FramePixels =
    val session = Session(scale)
    val _       = session.settle(before)
    session.draw(after, DamageProducer.forTransition(before, after))._1

  "A frame that only takes hold of the thumb, the first drawn at 1.5x" should "equal a frame drawn from scratch" in {
    differingPixels(drawnAfter(viewing, held(viewing), 1.5), cold(held(viewing), 1.5)) shouldBe empty
  }

  for scale <- Seq(1.25, 1.5, 1.75) do
    s"At ${scale}x, a frame that repaints only the scrollbar" should "equal a frame drawn from scratch" in {
      differingPixels(drawnAfter(viewing, held(viewing), scale), cold(held(viewing), scale)) shouldBe empty
    }

    s"At ${scale}x, a frame that repaints one row" should "equal a frame drawn from scratch" in {
      val typed = typedAt(viewing, fullWidthDocument, line = 6, text = "x")
      differingPixels(drawnAfter(viewing, typed, scale), cold(typed, scale)) shouldBe empty
    }

    s"At ${scale}x, a frame that repaints the pane's header" should "equal a frame drawn from scratch" in {
      val clean = stateOf(fullWidthDocument.mkString("\n"), CursorPosition(0, 0), dirty = false, topLine = 2)
      differingPixels(drawnAfter(clean, viewing, scale), cold(viewing, scale)) shouldBe empty
    }

    s"At ${scale}x, a frame that repaints the row beneath the header" should "equal a frame drawn from scratch" in {
      val typed = typedAt(viewing, fullWidthDocument, line = 2, text = "x")
      differingPixels(drawnAfter(viewing, typed, scale), cold(typed, scale)) shouldBe empty
    }

    s"At ${scale}x, a frame nothing damaged" should "equal a frame drawn from scratch" in {
      val session = Session(scale)
      val _       = session.settle(viewing)
      differingPixels(session.draw(viewing, Damage.Nothing)._1, cold(viewing, scale)) shouldBe empty
    }
