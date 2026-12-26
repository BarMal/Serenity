package com.serenity.ui.renderer

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a frame needs of the row-ink machinery for one pane: nothing kept, kept rows that no ink reaches out of, or the
  * full path where some row's ink reaches past its band or cannot be placed. A frame decides on one fact about the
  * pixels the surface holds, worked out when the frame before was remembered ([[RowSpillMemory.settled]]): whether
  * every row that frame showed has its ink inside its band. A kept row's pixels are a held row's, so that fact covers
  * the rows a frame keeps as well.
  */
class RowInkModeSpec extends AnyFlatSpec with Matchers:

  private val shown = (0 until 6).map(row => RowKey(row, 0))

  private def remembered(spills: (Int, RowSpill)*): PaneSpills =
    val byRow = spills.map((row, spill) => RowKey(row, 0) -> spill).toMap
    PaneSpills(byRow, PaneSpills.reachOf(byRow.values))

  private val allInside = remembered(shown.indices.map(_ -> RowSpill.Inside)*)

  /** Whether the frame that showed `rows` leaves every row's ink inside its band, worked out as a frame planned in
    * `mode` remembers it, with `painted` what it measured of the rows it painted.
    */
  private def settledInside(
    spills: PaneSpills,
    mode: RowInkMode = RowInkMode.Reaching,
    rows: IndexedSeq[RowKey] = shown,
    painted: Map[RowKey, Option[RowSpill]] = Map.empty
  ): Boolean =
    RowSpillMemory.settled(spills, mode, rows, painted).shownInside

  "A pane" should "need nothing kept when every row it shows is dirty" in {
    RowInkMode.of(shown.size, shown.indices.toSet, heldInside = true) shouldBe RowInkMode.AllDirty
    RowInkMode.of(shown.size, shown.indices.toSet, heldInside = false) shouldBe RowInkMode.AllDirty
  }

  it should "be quiet when every row it shows was last painted with ink inside its band" in {
    settledInside(allInside) shouldBe true
    RowInkMode.of(shown.size, Set(2), heldInside = true) shouldBe RowInkMode.Quiet
    RowInkMode.of(shown.size, Set.empty, heldInside = true) shouldBe RowInkMode.Quiet
  }

  it should "take the full path when a row it shows has no recorded spill, as on its first frame" in {
    val missingOne = remembered((0 until 5).map(_ -> RowSpill.Inside)*)
    settledInside(missingOne) shouldBe false
    settledInside(PaneSpills.Empty) shouldBe false
    PaneSpills.Empty.shownInside shouldBe false
    RowInkMode.of(shown.size, Set(2), heldInside = false) shouldBe RowInkMode.Reaching
  }

  it should "take the full path when any row's recorded ink reaches past its band" in {
    val spilling =
      remembered(shown.indices.map(row => row -> (if row == 4 then RowSpill(0.0, 0.5) else RowSpill.Inside))*)
    settledInside(spilling) shouldBe false
  }

  "The remembered spills" should "be quiet again once the only spilling row is painted inside its band" in {
    val spilling =
      remembered(shown.indices.map(row => row -> (if row == 4 then RowSpill(0.5, 0.5) else RowSpill.Inside))*)
    val painted = Map(RowKey(4, 0) -> Some(RowSpill.Inside))
    val after   = RowSpillMemory.next(spilling, shown, shown.size, painted)

    settledInside(after, RowInkMode.Reaching, painted = painted) shouldBe true
  }

  it should "take the full path again once a row is painted with ink that cannot be placed" in {
    val painted = Map(RowKey(3, 0) -> None)
    val after   = RowSpillMemory.next(allInside, shown, shown.size, painted)
    settledInside(after, RowInkMode.Quiet, painted = painted) shouldBe false
    settledInside(after, RowInkMode.Reaching, painted = painted) shouldBe false
  }

  it should "hold only what a frame painting every row measured, as after a zoom or font change" in {
    val spilling = remembered(shown.indices.map(_ -> RowSpill(1.0, 1.0))*)
    val measured = shown.map(_ -> Some(RowSpill.Inside)).toMap
    val repainted =
      RowSpillMemory.next(spilling, shown, shown.size, measured)
    settledInside(repainted, RowInkMode.AllDirty, painted = measured) shouldBe true

    val unplacedMeasure =
      shown.map(key => key -> (if key.bufferLine == 5 then None else Some(RowSpill.Inside))).toMap
    val unplaced = RowSpillMemory.next(allInside, shown, shown.size, unplacedMeasure)
    settledInside(unplaced, RowInkMode.AllDirty, painted = unplacedMeasure) shouldBe false
  }

  /** Typing rewraps the rows from the caret on, so the rows a keystroke redraws carry keys no frame painted before. */
  private val retyped = shown.updated(2, RowKey(2, 7)).updated(3, RowKey(3, 9))

  "A pane being typed into" should "be quiet when the rows it replaces and the rows it keeps were painted inside their bands" in {
    settledInside(allInside) shouldBe true
    RowInkMode.of(retyped.size, Set(2, 3), heldInside = true) shouldBe RowInkMode.Quiet
    val painted = Map(RowKey(2, 7) -> Some(RowSpill.Inside), RowKey(3, 9) -> Some(RowSpill.Inside))
    val after   = RowSpillMemory.next(allInside, retyped, retyped.size, painted)
    settledInside(after, RowInkMode.Quiet, retyped, painted) shouldBe true
  }

  it should "take the full path when a row it replaces last painted ink past its band" in {
    val spilling =
      remembered(shown.indices.map(row => row -> (if row == 3 then RowSpill(0.0, 0.5) else RowSpill.Inside))*)
    settledInside(spilling) shouldBe false
    RowInkMode.of(retyped.size, Set(2, 3), heldInside = false) shouldBe RowInkMode.Reaching
  }

  it should "take the full path when a row it replaces was painted with ink that could not be placed" in {
    val unplaced = remembered(shown.indices.filterNot(_ == 2).map(_ -> RowSpill.Inside)*)
    settledInside(unplaced) shouldBe false
  }

  it should "stay quiet while a row it keeps has moved to a new key, since its pixels are a held row's" in {
    settledInside(allInside) shouldBe true
    RowInkMode.of(retyped.size, Set(2), heldInside = true) shouldBe RowInkMode.Quiet
  }

  it should "take the full path when the surface's earlier rows are not known" in {
    RowInkMode.of(retyped.size, Set(2, 3), heldInside = false) shouldBe RowInkMode.Reaching
  }

  "A frame planned quiet" should "leave its rows inside their bands only if every row it painted stayed inside" in {
    val after = Map(RowKey(2, 7) -> Some(RowSpill(0.0, 0.5)))
    settledInside(allInside, RowInkMode.Quiet, retyped, after) shouldBe false
    settledInside(allInside, RowInkMode.Quiet, retyped, Map(RowKey(2, 7) -> Some(RowSpill.Inside))) shouldBe true
  }
