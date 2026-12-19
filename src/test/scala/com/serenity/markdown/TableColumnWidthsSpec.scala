package com.serenity.markdown

import com.serenity.markdown.MarkdownTableColumns.FittedWidths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How a table's columns share a pane narrower than the table: naturals when they fit, max-min fair shares down to a
  * per-column minimum when they don't, then shares below the minimums down to a padding cell and one character each,
  * and those narrowest widths, cut at the pane, only when even they don't fit.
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

  it should "shrink columns below their minimum, fairly, before cutting the table" in {
    val fitted = MarkdownTableColumns.fitWidths(Vector(40, 40, 2), available = 9)

    fitted.widths.sum shouldBe 9
    fitted.widths(2) shouldBe 2
    math.abs(fitted.widths(0) - fitted.widths(1)) should be <= 1
    fitted.cut shouldBe false
  }

  it should "keep a narrow column whole, below the minimums, while the wide ones can give way" in {
    MarkdownTableColumns.fitWidths(Vector(6, 60), available = 9) shouldBe FittedWidths(Vector(6, 3), cut = false)
    MarkdownTableColumns.fitWidths(Vector(6, 60), available = 8) shouldBe FittedWidths(Vector(6, 2), cut = false)
  }

  it should "share the room fairly once a narrow column can't stay whole" in {
    val fitted = MarkdownTableColumns.fitWidths(Vector(6, 60), available = 7)

    fitted.widths.sum shouldBe 7
    all(fitted.widths) should be >= 2
    fitted.cut shouldBe false
  }

  it should "keep a padding cell and one character in every column" in {
    MarkdownTableColumns.fitWidths(Vector(40, 40, 2), available = 6) shouldBe FittedWidths(Vector(2, 2, 2), cut = false)
  }

  it should "keep a one-cell column at its one cell" in {
    MarkdownTableColumns.fitWidths(Vector(1, 40), available = 3) shouldBe FittedWidths(Vector(1, 2), cut = false)
  }

  it should "cut at the pane, at the narrowest widths, only when even they don't fit" in {
    MarkdownTableColumns.fitWidths(Vector(40, 40, 2), available = 5) shouldBe FittedWidths(Vector(2, 2, 2), cut = true)
  }
