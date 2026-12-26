package com.serenity.ui.renderer

import com.serenity.ui.layout.PixelRect
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Where a redrawn row's ink changed in a kept row's band: the strip of that band to clear and paint again, and the
  * rows whose ink lands in it (#2882).
  */
class SpillRepairSpec extends AnyFlatSpec with Matchers:

  private val Height = 18

  private def bands(count: Int): Vector[PixelRect] =
    Vector.tabulate(count)(row => PixelRect(0, row * Height, 100, Height))

  private def ink(remembered: Map[Int, RowSpill], count: Int = 10): PaneRowInk =
    PaneRowInk(bands(count), row => Some(remembered.getOrElse(row, RowSpill.Inside)), 2.0)

  private def strip(row: Int, fromPx: Int, untilPx: Int): PixelRect =
    PixelRect(0, row * Height + fromPx, 100, untilPx - fromPx)

  "A redrawn row whose ink stays in its band, as it did" should "need no repair" in {
    SpillRepair.of(ink(Map.empty), Set(4), _ => Some(RowSpill.Inside)) shouldBe empty
  }

  "A redrawn row whose ink now reaches into the kept row above" should "repair that much of the row above" in {
    SpillRepair.of(
      ink(Map.empty),
      Set(4),
      row => Some(if row == 4 then RowSpill(0.5, 0.0) else RowSpill.Inside)
    ) shouldBe
      List(SpillRepair(strip(3, Height - 1, Height), Set(3, 4)))
  }

  "A redrawn row whose ink reached into the kept row below before" should "repair that much of it, though it no longer does" in {
    // Its old ink there is cleared with the strip; it puts none back, so the kept row alone paints the strip again.
    SpillRepair.of(ink(Map(4 -> RowSpill(0.0, 1.5))), Set(4), _ => Some(RowSpill.Inside)) shouldBe
      List(SpillRepair(strip(5, 0, 2), Set(5)))
  }

  "A strip" should "be painted again by every row whose ink lands in it" in {
    // Row 6 reaches up into row 5's top, where row 4's ink reached before.
    SpillRepair.of(
      ink(Map(4 -> RowSpill(0.0, 1.0), 6 -> RowSpill(Height.toDouble, 0.0))),
      Set(4),
      _ => Some(RowSpill.Inside)
    ) shouldBe
      List(SpillRepair(strip(5, 0, 1), Set(5, 6)))
  }

  "A redrawn row beside another redrawn row" should "need no repair there, as that band was cleared and painted" in {
    SpillRepair.of(ink(Map(4 -> RowSpill(0.0, 1.0))), Set(4, 5), _ => Some(RowSpill(0.5, 0.5))) shouldBe
      List(SpillRepair(strip(3, Height - 1, Height), Set(3, 4)), SpillRepair(strip(6, 0, 1), Set(5, 6)))
  }

  "A redrawn row whose ink cannot be placed" should "repair the whole of the kept rows beside it" in {
    SpillRepair.of(ink(Map.empty), Set(4), row => if row == 4 then None else Some(RowSpill.Inside)) shouldBe
      List(SpillRepair(strip(3, 0, Height), Set(3, 4)), SpillRepair(strip(5, 0, Height), Set(4, 5)))
  }

  // Two columns of five rows, numbered across the columns as a column-mode pane's are: rows 0-4 left, 5-9 right.
  private val columnBands: Vector[PixelRect] =
    Vector.tabulate(10)(row => PixelRect(if row < 5 then 0 else 120, (row % 5) * Height, 100, Height))

  private def columnInk(remembered: Map[Int, RowSpill]): PaneRowInk =
    PaneRowInk(columnBands, row => Some(remembered.getOrElse(row, RowSpill.Inside)), 2.0)

  "A redrawn row at the top of a column whose ink reaches up" should "repair nothing in the column before it" in {
    // Row 4 is the left column's last row, numbered just before row 5 but beside it, not above it.
    SpillRepair.of(
      columnInk(Map.empty),
      Set(5),
      row => Some(if row == 5 then RowSpill(2.0, 0.0) else RowSpill.Inside)
    ) shouldBe
      empty
  }

  "A redrawn row at the bottom of a column whose ink reaches down" should "repair nothing in the column after it" in {
    SpillRepair.of(
      columnInk(Map.empty),
      Set(4),
      row => Some(if row == 4 then RowSpill(0.0, 2.0) else RowSpill.Inside)
    ) shouldBe
      empty
  }

  "A redrawn row in a column whose ink reaches the row below" should "repair that row, and be painted with no row of another column" in {
    SpillRepair.of(
      columnInk(Map(2 -> RowSpill(Height.toDouble, 0.0))),
      Set(6),
      row => Some(if row == 6 then RowSpill(0.0, 1.0) else RowSpill.Inside)
    ) shouldBe
      List(SpillRepair(PixelRect(120, 2 * Height, 100, 1), Set(6, 7)))
  }

  "A redrawn row in a column whose ink cannot be placed" should "repair the rows above and below it in its own column only" in {
    SpillRepair.of(columnInk(Map.empty), Set(5), row => if row == 5 then None else Some(RowSpill.Inside)) shouldBe
      List(SpillRepair(columnBands(6), Set(5, 6)))
  }
