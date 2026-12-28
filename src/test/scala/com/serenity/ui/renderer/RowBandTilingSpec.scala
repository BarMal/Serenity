package com.serenity.ui.renderer

import com.serenity.ui.layout.PixelRect
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How a line-number column's pixels are shared out among the rows of its pane, those past its bottom edge included. */
class RowBandTilingSpec extends AnyFlatSpec with Matchers:

  private val column = PixelRect(10, 20, 30, 100)

  private def row(top: Int, height: Int): PixelRect = PixelRect(column.xPx, top, column.widthPx, height)

  private def spans(rows: Vector[PixelRect], lastOwnsRest: Boolean): Vector[(Int, Int)] =
    ColumnRails.tiled(rows, column, lastOwnsRest).map(band => band.yPx -> band.bottomPx)

  "A row's band" should "reach from its top, or the column's for the first row, to the next row's" in {
    val rows = Vector(row(22, 18), row(45, 18), row(70, 18))
    spans(rows, lastOwnsRest = false) shouldBe Vector(20 -> 45, 45 -> 70, 70 -> 88)
    spans(rows, lastOwnsRest = true) shouldBe Vector(20 -> 45, 45 -> 70, 70 -> 120)
  }

  it should "be empty for a row the layout holds past the column's bottom edge" in {
    val rows = Vector(row(20, 50), row(75, 45), row(128, 0), row(146, 0), row(164, 0))
    List(false, true).foreach { lastOwnsRest =>
      spans(rows, lastOwnsRest) shouldBe Vector(20 -> 75, 75 -> 120, 120 -> 120, 120 -> 120, 120 -> 120)
    }
  }
