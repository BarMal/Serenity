package com.serenity.app

import com.serenity.app.PixelClock.Region
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TrialRegionsSpec extends AnyFlatSpec with Matchers:

  private val cell   = CellMetrics(charWidth = 8, lineHeight = 16, ascent = 12)
  private val origin = (100, 50)

  private def typing(caret: Option[PixelRect]): Region =
    TrialRegions.typing(origin, width = 1200, height = 800, cell, caret)

  private def holds(region: Region, x: Int, y: Int): Boolean =
    x >= region.x && x < region.x + region.width && y >= region.y && y < region.y + region.height

  "TrialRegions.typing" should "watch where the next character lands, however far along the line the caret is (#3044)" in {
    val caret = PixelRect(xPx = 808, yPx = 0, widthPx = 2, heightPx = 16)
    holds(typing(Some(caret)), origin._1 + caret.xPx + cell.charWidth / 2, origin._2 + cell.lineHeight / 2) shouldBe
      true
  }

  it should "watch the caret's row and the one below it, so a character that wraps still shows" in {
    typing(Some(PixelRect(40, 160, 2, 16))) shouldBe Region(100, 210, 1200, 32)
  }

  it should "stop at the bottom of the canvas" in {
    typing(Some(PixelRect(40, 784, 2, 16))) shouldBe Region(100, 834, 1200, 16)
  }

  it should "watch the first rows when the window has not said where its caret is" in {
    typing(None) shouldBe Region(100, 50, 320, 64)
  }

  it should "watch the first rows when the caret is outside the canvas" in {
    typing(Some(PixelRect(40, 800, 2, 16))) shouldBe Region(100, 50, 320, 64)
    typing(Some(PixelRect(40, -16, 2, 16))) shouldBe Region(100, 50, 320, 64)
  }

  private def pageDown: Region = TrialRegions.pageDown(origin, width = 1840, height = 1200, cell)

  "TrialRegions.pageDown" should "watch the start of the text on a canvas far wider than its lines (#3086)" in {
    val shortLineEnd = 60 * cell.charWidth
    (0 until shortLineEnd by cell.charWidth).foreach { x =>
      holds(pageDown, origin._1 + x, origin._2 + 1200 / 3 + cell.lineHeight / 2) shouldBe true
    }
  }

  it should "watch three whole rows across the canvas, a third of the way down" in {
    pageDown shouldBe Region(100, 450, 1840, 48)
  }

  it should "stop at the bottom of a canvas shorter than three rows below its third" in {
    TrialRegions.pageDown(origin, width = 640, height = 60, cell) shouldBe Region(100, 70, 640, 40)
  }
