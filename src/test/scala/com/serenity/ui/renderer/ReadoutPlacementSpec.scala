package com.serenity.ui.renderer

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R1b: where the cursor readout is painted -- one quiet line after the end of the caret's line, or, when that
  * line leaves no room, right-aligned on the pane's bottom row. It never wraps and never covers the document's text.
  */
class ReadoutPlacementSpec extends AnyFlatSpec with Matchers:

  private val cellPx  = 10f
  private val measure = (text: String) => text.length * cellPx

  private def rows(ends: Float*) = ends.toVector.zipWithIndex.map((end, line) => ReadoutPlacement.Row(line, end))

  private def place(rowsShown: Vector[ReadoutPlacement.Row], caretLine: Int, widthPx: Float, text: String) =
    ReadoutPlacement.of(rowsShown, caretLine, widthPx, cellPx, text, measure)

  "The readout" should "follow the caret's line, two cells after its text" in {
    place(rows(100, 200), caretLine = 1, widthPx = 1000, "Arrival") shouldBe
      Some(ReadoutPlacement.Placed(row = 1, xPx = 220, text = "Arrival"))
  }

  it should "sit after the last row of a wrapped line" in {
    val wrapped = Vector(ReadoutPlacement.Row(0, 1000), ReadoutPlacement.Row(0, 300), ReadoutPlacement.Row(1, 50))

    place(wrapped, caretLine = 0, widthPx = 1000, "Arrival").map(_.row) shouldBe Some(1)
  }

  it should "end in an ellipsis rather than wrap" in {
    place(rows(200), caretLine = 0, widthPx = 400, "x" * 30) shouldBe
      Some(ReadoutPlacement.Placed(row = 0, xPx = 220, text = "x" * 17 + "…"))
  }

  it should "move to the bottom row's right edge when the caret's line leaves no room" in {
    place(rows(100, 900, 300), caretLine = 1, widthPx = 1000, "Arrival") shouldBe
      Some(ReadoutPlacement.Placed(row = 2, xPx = 930, text = "Arrival"))
  }

  it should "not be painted where even the bottom row has no room, rather than cover the text" in {
    place(rows(100, 900, 990), caretLine = 1, widthPx = 1000, "Arrival") shouldBe None
  }

  it should "not be painted while the caret's line is off screen" in {
    place(rows(100, 200), caretLine = 7, widthPx = 1000, "Arrival") shouldBe None
  }
