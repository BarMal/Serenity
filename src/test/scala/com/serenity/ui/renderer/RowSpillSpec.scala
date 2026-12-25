package com.serenity.ui.renderer

import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.layout.PixelRect
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A kept row beside a redrawn one is painted again, under the clip, only where its ink reaches the redrawn band
  * (#2662): a row whose ink stays inside its own band has nothing in the cleared band to put back.
  */
class RowSpillSpec extends AnyFlatSpec with Matchers:

  private def bands(count: Int, heightPx: Int = 18): Vector[PixelRect] =
    Vector.tabulate(count)(row => PixelRect(0, row * heightPx, 100, heightPx))

  private def inkOf(spills: Vector[Option[RowSpill]]): PaneRowInk =
    PaneRowInk(bands(spills.length), spills.lift(_).flatten, PaneSpills.reachOf(spills.flatten))

  private def quiet(count: Int): Vector[Option[RowSpill]] = Vector.fill(count)(Some(RowSpill.Inside))

  "Ink inside its band" should "spill nothing" in {
    RowSpill.of(VerticalInk.Spanning(0.07, 17.24), 0, 18, 2.0) shouldBe Some(RowSpill.Inside)
  }

  "Ink past its band" should "spill to the next whole device pixel past each edge" in {
    RowSpill.of(VerticalInk.Spanning(-0.2, 18.3), 0, 18, 2.0) shouldBe Some(RowSpill(0.5, 0.5))
    RowSpill.of(VerticalInk.Spanning(2.0, 19.0), 0, 18, 1.0) shouldBe Some(RowSpill(0.0, 1.0))
  }

  "A band edge inside a device pixel" should "count that pixel as past the edge" in {
    // At 1.25 the edge at 18 is device 22.5, so device row 22 is half this band's and half the next one's.
    RowSpill.of(VerticalInk.Spanning(1.0, 17.7), 0, 18, 1.25) shouldBe Some(RowSpill(0.0, 0.8))
  }

  "A row that painted nothing" should "spill nothing" in {
    RowSpill.of(VerticalInk.Blank, 0, 18, 2.0) shouldBe Some(RowSpill.Inside)
  }

  "Ink the surface cannot place" should "leave the spill unknown" in {
    RowSpill.of(VerticalInk.Unknown, 0, 18, 2.0) shouldBe None
  }

  "Ink" should "reach as far as the furthest of what it is made of, or be unknown when any part is" in {
    (VerticalInk.Blank ++ VerticalInk.Spanning(2, 5) ++ VerticalInk.Spanning(1, 3)) shouldBe VerticalInk.Spanning(1, 5)
    (VerticalInk.Spanning(2, 5) ++ VerticalInk.Unknown) shouldBe VerticalInk.Unknown
    (VerticalInk.Unknown ++ VerticalInk.Spanning(2, 5)) shouldBe VerticalInk.Unknown
  }

  "Kept rows whose ink stays in their bands" should "not be painted beside a redrawn row" in {
    inkOf(quiet(52)).rowsToPaint(Set(0, 49, 50, 51)) shouldBe Set(0, 49, 50, 51)
  }

  "A kept row whose ink reaches into the redrawn row below" should "be painted, and the one below it should not" in {
    val ink = quiet(10).withSpill(3, RowSpill(0.0, 0.5)).withSpill(5, RowSpill(0.0, 0.5))
    inkOf(ink).rowsToPaint(Set(4)) shouldBe Set(3, 4)
  }

  "A kept row whose ink reaches into the redrawn row above" should "be painted" in {
    inkOf(quiet(10).withSpill(5, RowSpill(0.5, 0.0))).rowsToPaint(Set(4)) shouldBe Set(4, 5)
  }

  "A kept row whose ink reaches past the row beside it" should "be painted for a redrawn row two away" in {
    inkOf(quiet(10).withSpill(2, RowSpill(0.0, 18.0))).rowsToPaint(Set(4)) shouldBe Set(4)
    inkOf(quiet(10).withSpill(2, RowSpill(0.0, 18.0))).rowsToPaint(Set(3, 4)) shouldBe Set(2, 3, 4)
    inkOf(quiet(10).withSpill(2, RowSpill(0.0, 19.0))).rowsToPaint(Set(4)) shouldBe Set(2, 4)
    inkOf(quiet(10).withSpill(6, RowSpill(19.0, 0.0))).rowsToPaint(Set(4)) shouldBe Set(4, 6)
  }

  "A kept row with no record of its ink" should "be painted beside a redrawn row, as any row might spill" in {
    inkOf(Vector.fill(10)(None)).rowsToPaint(Set(4)) shouldBe Set(3, 4, 5)
  }

  "The rows beside the redrawn ones" should "stay within the pane's rows" in {
    val unknown = inkOf(Vector.fill(52)(None))
    unknown.rowsToPaint(Set(0, 49, 50, 51)) shouldBe Set(0, 1, 48, 49, 50, 51)
  }

  "The remembered spills" should "take a painted row's, keep a kept row's and forget one painted with unknown ink" in {
    val kept    = RowKey(3, 0)
    val painted = RowKey(4, 0)
    val unknown = RowKey(5, 0)
    val previous =
      PaneSpills(Map(kept -> RowSpill(0.0, 1.0), painted -> RowSpill(0.0, 2.0), unknown -> RowSpill.Inside), 2.0)
    RowSpillMemory.next(
      previous,
      List(kept, painted, unknown),
      3,
      Map(painted -> Some(RowSpill(0.5, 0.0)), unknown -> None)
    ) shouldBe PaneSpills(Map(kept -> RowSpill(0.0, 1.0), painted -> RowSpill(0.5, 0.0)), 2.0)
  }

  they should "stay as they are after a frame that painted nothing" in {
    val previous = PaneSpills(Map(RowKey(1, 0) -> RowSpill.Inside), 0.0)
    RowSpillMemory.next(
      previous,
      fail("a frame that painted nothing reads no rows"),
      1,
      Map.empty
    ) should be theSameInstanceAs previous
  }

  they should "drop the rows a pane no longer shows once there are many of them" in {
    val gone     = (100 until 300).map(line => RowKey(line, 0) -> RowSpill(0.0, 40.0)).toMap
    val shown    = RowKey(1, 0)
    val previous = PaneSpills(gone, 40.0)
    RowSpillMemory.next(previous, List(shown), 1, Map(shown -> Some(RowSpill(0.0, 1.0)))) shouldBe
      PaneSpills(Map(shown -> RowSpill(0.0, 1.0)), 1.0)
  }

  they should "be only what a frame measured once it has painted every row" in {
    val previous = PaneSpills(Map(RowKey(1, 0) -> RowSpill(0.0, 9.0), RowKey(2, 0) -> RowSpill.Inside), 9.0)
    RowSpillMemory.next(
      previous,
      List(RowKey(1, 0), RowKey(2, 0)),
      2,
      Map(RowKey(1, 0) -> Some(RowSpill(0.0, 1.0)), RowKey(2, 0) -> None)
    ) shouldBe PaneSpills(Map(RowKey(1, 0) -> RowSpill(0.0, 1.0)), 1.0)
  }

  "A kept row whose ink reaches a repainted region beside the rows" should "be painted, as beside a redrawn row" in {
    val header = PixelRect(0, -12, 100, 12)
    inkOf(quiet(10).withSpill(0, RowSpill(0.5, 0.0))).rowsToPaint(Set.empty, List(header)) shouldBe Set(0)
    inkOf(quiet(10)).rowsToPaint(Set.empty, List(header)) shouldBe Set.empty
  }

  "A kept row with no record of its ink" should "be painted beside a repainted region, as any row might spill" in {
    inkOf(Vector.fill(10)(None)).rowsToPaint(Set.empty, List(PixelRect(0, -12, 100, 12))) shouldBe Set(0)
  }

  "A repainted region beside other columns" should "not reach the rows it does not share pixels with across" in {
    inkOf(quiet(10).withSpill(0, RowSpill(0.5, 0.0))).rowsToPaint(Set.empty, List(PixelRect(200, -12, 50, 12))) shouldBe
      Set.empty
  }

  "A frame that redraws every row" should "paint just those" in {
    inkOf(Vector.fill(4)(None)).rowsToPaint(Set(0, 1, 2, 3)) shouldBe Set(0, 1, 2, 3)
  }

  "A kept row far from every redrawn row" should "not be looked at when no recorded spill reaches that far" in {
    val looked = AtomicReference(Set.empty[Int])
    val ink = PaneRowInk(
      bands(52),
      row =>
        looked.getAndUpdate(_ + row)
        Some(RowSpill.Inside)
      ,
      1.0
    )
    ink.rowsToPaint(Set(20)) shouldBe Set(20)
    looked.get shouldBe Set(19, 21)
  }

  extension (spills: Vector[Option[RowSpill]])
    private def withSpill(row: Int, spill: RowSpill): Vector[Option[RowSpill]] = spills.updated(row, Some(spill))

  // Two columns of five rows, numbered across the columns as a column-mode pane's are: rows 0-4 left, 5-9 right.
  private val columnInk = PaneRowInk(
    Vector.tabulate(10)(row => PixelRect(if row < 5 then 0 else 120, (row % 5) * 18, 100, 18)),
    _ => Some(RowSpill.Inside),
    2.0
  )

  "The rows looked at beside a redrawn row at the top of a column" should "be the row below it in its column, not the column before" in {
    // Row 4 is numbered just before row 5 but is the bottom of the column beside it, as are the rows above it.
    columnInk.candidates(Set(5), Nil) shouldBe Set(6)
  }

  "The rows looked at beside a repainted region over one column" should "be that column's rows beside it, not the other column's" in {
    val railBand = PixelRect(120, 36, 100, 18)
    columnInk.candidates(Set.empty, List(railBand)) shouldBe Set(6, 7, 8)
  }
