package com.serenity.ui.renderer

import com.serenity.ui.layout.PixelRect
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A kept row beside a redrawn one is painted again, under the clip, only where its ink reaches the redrawn band
  * (#2662): a row whose ink stays inside its own band has nothing in the cleared band to put back.
  */
class RowSpillSpec extends AnyFlatSpec with Matchers:

  private def bands(count: Int, heightPx: Int = 18): Vector[PixelRect] =
    Vector.tabulate(count)(row => PixelRect(0, row * heightPx, 100, heightPx))

  private def quiet(count: Int): PaneRowInk =
    PaneRowInk(bands(count), Vector.fill(count)(Some(RowSpill.Inside)))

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
    quiet(52).rowsToPaint(Set(0, 49, 50, 51)) shouldBe Set(0, 49, 50, 51)
  }

  "A kept row whose ink reaches into the redrawn row below" should "be painted, and the one below it should not" in {
    val ink = quiet(10).withSpill(3, RowSpill(0.0, 0.5)).withSpill(5, RowSpill(0.0, 0.5))
    ink.rowsToPaint(Set(4)) shouldBe Set(3, 4)
  }

  "A kept row whose ink reaches into the redrawn row above" should "be painted" in {
    quiet(10).withSpill(5, RowSpill(0.5, 0.0)).rowsToPaint(Set(4)) shouldBe Set(4, 5)
  }

  "A kept row whose ink reaches past the row beside it" should "be painted for a redrawn row two away" in {
    quiet(10).withSpill(2, RowSpill(0.0, 18.0)).rowsToPaint(Set(4)) shouldBe Set(4)
    quiet(10).withSpill(2, RowSpill(0.0, 18.0)).rowsToPaint(Set(3, 4)) shouldBe Set(2, 3, 4)
    quiet(10).withSpill(2, RowSpill(0.0, 19.0)).rowsToPaint(Set(4)) shouldBe Set(2, 4)
    quiet(10).withSpill(6, RowSpill(19.0, 0.0)).rowsToPaint(Set(4)) shouldBe Set(4, 6)
  }

  "A kept row with no record of its ink" should "be painted beside a redrawn row, as any row might spill" in {
    PaneRowInk(bands(10), Vector.fill(10)(None)).rowsToPaint(Set(4)) shouldBe Set(3, 4, 5)
  }

  "The rows beside the redrawn ones" should "stay within the pane's rows" in {
    val unknown = PaneRowInk(bands(52), Vector.fill(52)(None))
    unknown.rowsToPaint(Set(0, 49, 50, 51)) shouldBe Set(0, 1, 48, 49, 50, 51)
  }

  "The remembered spills" should "keep a kept row's, take a painted row's and drop a row that has gone" in {
    val kept    = RowKey(3, 0)
    val painted = RowKey(4, 0)
    val unknown = RowKey(5, 0)
    val gone    = RowKey(1, 0)
    val previous =
      Map(
        kept    -> RowSpill(0.0, 1.0),
        painted -> RowSpill(0.0, 2.0),
        unknown -> RowSpill.Inside,
        gone    -> RowSpill.Inside
      )
    RowSpillMemory.next(
      previous,
      current = List(kept, painted, unknown),
      painted = Map(painted -> Some(RowSpill.Inside), unknown -> None)
    ) shouldBe Map(kept -> RowSpill(0.0, 1.0), painted -> RowSpill.Inside)
  }

  extension (ink: PaneRowInk)
    private def withSpill(row: Int, spill: RowSpill): PaneRowInk =
      ink.copy(spills = ink.spills.updated(row, Some(spill)))
