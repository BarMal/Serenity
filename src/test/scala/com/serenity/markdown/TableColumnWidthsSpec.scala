package com.serenity.markdown

import com.serenity.markdown.MarkdownTableColumns.FittedWidths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How a table's columns share a pane narrower than the table: naturals when they fit, max-min fair shares down to a
  * per-column minimum when they don't, and the minimums, cut at the pane, when even those don't fit.
  */
class TableColumnWidthsSpec extends AnyFlatSpec with Matchers:

  "Fitting a table's columns" should "keep every natural width when the naturals fit" in {
    MarkdownTableColumns.fitWidths(Vector(3, 10, 4), available = 17) shouldBe FittedWidths(
      Vector(3, 10, 4),
      cut = false
    )
  }

  it should "shrink only the wide columns, sharing the room fairly, when the naturals don't fit" in {
    MarkdownTableColumns.fitWidths(Vector(3, 20, 30), available = 23) shouldBe
      FittedWidths(Vector(3, 10, 10), cut = false)
  }

  it should "use the whole room, giving cells left over by the shares to the widest columns" in {
    val fitted = MarkdownTableColumns.fitWidths(Vector(20, 20, 20), available = 31)

    fitted.widths.sum shouldBe 31
    fitted.widths.max - fitted.widths.min should be <= 1
    fitted.cut shouldBe false
  }

  it should "never take a column below its minimum while the minimums fit" in {
    val fitted = MarkdownTableColumns.fitWidths(Vector(40, 40, 2), available = 14)

    fitted shouldBe FittedWidths(Vector(6, 6, 2), cut = false)
  }

  it should "fall back to the minimums, cut at the pane, when even they don't fit" in {
    MarkdownTableColumns.fitWidths(Vector(40, 40, 2), available = 9) shouldBe FittedWidths(Vector(6, 6, 2), cut = true)
  }
