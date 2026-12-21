package com.serenity.ui.layout

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** An index of pixel heights counts a line nobody has measured as one base line, not as one unit (#1917). */
class VisualLineIndexEstimateSpec extends AnyFlatSpec with Matchers:

  private val basePx = 16

  "An index whose unmeasured lines count as a base line each" should "place lines at that estimate" in {
    val index = VisualLineIndex.unmeasured(10, basePx)

    index.rowOfLine(3) shouldBe 3 * basePx
    index.rowOfLine(10) shouldBe 10 * basePx
    index.lineAtRow(3 * basePx + 5) shouldBe Some((3, 5))
  }

  it should "keep the estimate for the lines on either side of one it measures" in {
    val index = VisualLineIndex.unmeasured(10, basePx).measured(3, 40)

    index.rowOfLine(3) shouldBe 3 * basePx
    index.rowOfLine(4) shouldBe 3 * basePx + 40
    index.rowOfLine(10) shouldBe 9 * basePx + 40
    index.lineAtRow(3 * basePx + 39) shouldBe Some((3, 39))
    index.lineAtRow(3 * basePx + 40) shouldBe Some((4, 0))
  }

  it should "count lines an edit inserts at the same estimate" in {
    val index = VisualLineIndex.unmeasured(10, basePx).measured(3, 40).replacedLines(5, 1, 3)

    index.lineCount shouldBe 12
    index.rowOfLine(12) shouldBe 11 * basePx + 40
    index.measuredRows(3) shouldBe Some(40)
  }

  it should "carry the estimate to a rope it follows when it cannot follow the edit" in {
    val store                       = new VisualLineIndexStore[Unit](1, unmeasuredUnits = _ => basePx)
    given com.serenity.rope.Balance = com.serenity.rope.Balance.default
    val content                     = com.serenity.rope.Rope("a\nb\nc")

    store.indexFor((), content).rowOfLine(3) shouldBe 3 * basePx
  }
