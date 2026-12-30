package com.serenity.ui.renderer

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R1b: what each row paints over the document after its own text -- a chapter ghost or the cursor readout -- and
  * which rows a frame repaints because that changed, though no text did.
  */
class RowOverlaysSpec extends AnyFlatSpec with Matchers:

  private val readout = ReadoutPlacement.Placed(row = 1, xPx = 220, text = "Arrival")

  "A pane's overlays" should "carry each row's ghost and the readout's row" in {
    RowOverlays.of(Vector(Some("Overview"), None, None), Some(readout)) shouldBe Vector(
      Some(RowOverlay.Ghost("Overview")),
      Some(RowOverlay.Readout("Arrival", 220f)),
      None
    )
  }

  it should "reach the readout's row even past the last ghost" in {
    RowOverlays.of(Vector.empty, Some(readout)) shouldBe Vector(None, Some(RowOverlay.Readout("Arrival", 220f)))
  }

  it should "be empty when there is neither" in {
    RowOverlays.of(Vector(None, None), None) shouldBe Vector(None, None)
  }

  "A frame" should "repaint the rows the readout left and reached" in {
    val before = RowOverlays.of(Vector.empty, Some(readout))
    val after  = RowOverlays.of(Vector.empty, Some(readout.copy(row = 3)))

    RowOverlays.changedRows(before, after) shouldBe Set(1, 3)
  }

  it should "repaint the readout's row when only its text changed" in {
    val before = RowOverlays.of(Vector.empty, Some(readout))

    RowOverlays.changedRows(before, RowOverlays.of(Vector.empty, Some(readout.copy(text = "Dock")))) shouldBe Set(1)
  }

  it should "repaint nothing when nothing changed" in {
    val same = RowOverlays.of(Vector(Some("Overview")), Some(readout))

    RowOverlays.changedRows(same, same) shouldBe Set.empty
  }

  it should "repaint nothing for a row whose overlay moved with its pixels" in {
    val before = RowOverlays.of(Vector.empty, Some(readout.copy(row = 4)))
    val after  = RowOverlays.of(Vector.empty, Some(readout.copy(row = 1)))

    RowOverlays.changedRows(before, after, row => row + 3) shouldBe Set.empty
  }

  it should "repaint a moved row whose overlay did not move with it, and the row it is now on" in {
    val before = RowOverlays.of(Vector.empty, Some(readout.copy(row = 4)))
    val after  = RowOverlays.of(Vector.empty, Some(readout.copy(row = 4)))

    RowOverlays.changedRows(before, after, row => row + 3) shouldBe Set(1, 4)
  }
