package com.serenity.ui.layout

import scala.util.Random

import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.WrapFixtures.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A wrap stopped at `maxRows` lays out exactly the first `maxRows` rows of the unlimited wrap, though it measures a
  * window bounded by the limit and re-measures from a row's start when a row could run past it. The wrap cache leans on
  * this: a complete entry answers a row-limited request with its first rows, which must be the rows that request would
  * have wrapped itself.
  */
class RowLimitedWrapPrefixSpec extends AnyFlatSpec with Matchers:

  private def rows(text: String, layout: Layout, widthPx: Int, maxRows: Int) =
    TextLayoutSnapshot.wrapRows(keyFor(text, layout, widthPx), maxRows, TestMeasure.layoutMemos()).rows

  "A row-limited wrap" should "be a prefix of the unlimited wrap, bit for bit, in every fixture layout" in {
    info(s"$Cases paragraphs across ${layouts.length} layouts")
    val rnd = Random(20261226L)
    (0 until Cases).foreach { _ =>
      val layout    = layouts(rnd.nextInt(layouts.length))
      val text      = paragraph(rnd, 40 + rnd.nextInt(3000), exotic = rnd.nextInt(4) == 0)
      val widthPx   = layout.charWidthPx * (8 + rnd.nextInt(80))
      val unlimited = rows(text, layout, widthPx, Int.MaxValue)
      val maxRows   = 1 + rnd.nextInt(unlimited.length)
      withClue(s"${layout.name} width=$widthPx maxRows=$maxRows of ${unlimited.length} text=$text: ")(
        bitwiseRows(rows(text, layout, widthPx, maxRows)) shouldBe bitwiseRows(unlimited.take(maxRows))
      )
    }
  }
