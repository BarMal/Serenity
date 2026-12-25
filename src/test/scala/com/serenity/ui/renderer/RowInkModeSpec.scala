package com.serenity.ui.renderer

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a frame needs of the row-ink machinery for one pane: nothing kept, kept rows that no ink reaches out of, or the
  * full path where some row's ink reaches past its band or cannot be placed.
  */
class RowInkModeSpec extends AnyFlatSpec with Matchers:

  private val shown = (0 until 6).map(row => RowKey(row, 0))

  private def remembered(spills: (Int, RowSpill)*): PaneSpills =
    val byRow = spills.map((row, spill) => RowKey(row, 0) -> spill).toMap
    PaneSpills(byRow, PaneSpills.reachOf(byRow.values))

  private val allInside = remembered(shown.indices.map(_ -> RowSpill.Inside)*)

  "A pane" should "need nothing kept when every row it shows is dirty" in {
    RowInkMode.of(shown.size, shown.indices.toSet, allInside, shown) shouldBe RowInkMode.AllDirty
    RowInkMode.of(shown.size, shown.indices.toSet, PaneSpills.Empty, shown) shouldBe RowInkMode.AllDirty
  }

  it should "be quiet when every row it shows was last painted with ink inside its band" in {
    RowInkMode.of(shown.size, Set(2), allInside, shown) shouldBe RowInkMode.Quiet
    RowInkMode.of(shown.size, Set.empty, allInside, shown) shouldBe RowInkMode.Quiet
  }

  it should "take the full path when a row it shows has no recorded spill, as on its first frame" in {
    val missingOne = remembered((0 until 5).map(_ -> RowSpill.Inside)*)
    RowInkMode.of(shown.size, Set(2), missingOne, shown) shouldBe RowInkMode.Reaching
    RowInkMode.of(shown.size, Set(2), PaneSpills.Empty, shown) shouldBe RowInkMode.Reaching
  }

  it should "take the full path when any row's recorded ink reaches past its band" in {
    val spilling = remembered(shown.indices.map(row => row -> (if row == 4 then RowSpill(0.0, 0.5) else RowSpill.Inside))*)
    RowInkMode.of(shown.size, Set(1), spilling, shown) shouldBe RowInkMode.Reaching
  }

  "The remembered spills" should "be quiet again once the only spilling row is painted inside its band" in {
    val spilling = remembered(shown.indices.map(row => row -> (if row == 4 then RowSpill(0.5, 0.5) else RowSpill.Inside))*)
    val after    = RowSpillMemory.next(spilling, shown, shown.size, Map(RowKey(4, 0) -> Some(RowSpill.Inside)))

    after.reachPx shouldBe 0.0
    RowInkMode.of(shown.size, Set(1), after, shown) shouldBe RowInkMode.Quiet
  }

  it should "take the full path again once a row is painted with ink that cannot be placed" in {
    val after = RowSpillMemory.next(allInside, shown, shown.size, Map(RowKey(3, 0) -> None))
    RowInkMode.of(shown.size, Set(1), after, shown) shouldBe RowInkMode.Reaching
  }

  it should "hold only what a frame painting every row measured, as after a zoom or font change" in {
    val spilling = remembered(shown.indices.map(_ -> RowSpill(1.0, 1.0))*)
    val repainted =
      RowSpillMemory.next(spilling, shown, shown.size, shown.map(_ -> Some(RowSpill.Inside)).toMap)
    RowInkMode.of(shown.size, Set(2), repainted, shown) shouldBe RowInkMode.Quiet

    val unplaced = RowSpillMemory.next(
      allInside,
      shown,
      shown.size,
      shown.map(key => key -> (if key.bufferLine == 5 then None else Some(RowSpill.Inside))).toMap
    )
    RowInkMode.of(shown.size, Set(2), unplaced, shown) shouldBe RowInkMode.Reaching
  }
