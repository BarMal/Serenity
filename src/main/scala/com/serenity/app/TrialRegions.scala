package com.serenity.app

import com.serenity.app.PixelClock.Region
import com.serenity.ui.layout.{CellMetrics, PixelRect}

/** Where on the screen a renderer trial looks for a typed character or a page-down to show (#2618).
  *
  * The workload types 150 characters on one line, so a fixed band at the start of the canvas loses them once the line
  * runs past it, and every later keystroke times out (#3044). The caret the window last painted is where the next
  * character lands: the trial watches its row and the one below, across the canvas, so a soft wrap still shows.
  *
  * A page-down changes every row, but text sits at the left of the canvas: a band placed by the canvas's width alone
  * lands past the end of short lines on a wide window, sees blank before and after, and times out (#3086).
  */
object TrialRegions:

  private val FirstColumns = 40
  private val FirstRows    = 4
  private val CaretRows    = 2
  private val PageRows     = 3

  /** `origin` is the canvas's place on the screen, `caret` the painted caret in canvas coordinates. */
  def typing(origin: (Int, Int), width: Int, height: Int, cell: CellMetrics, caret: Option[PixelRect]): Region =
    val (left, top) = origin
    caret
      .filter(at => at.yPx >= 0 && at.yPx < height)
      .fold(Region(left, top, width.min(FirstColumns * cell.charWidth), height.min(FirstRows * cell.lineHeight)))(at =>
        Region(left, top + at.yPx, width, (CaretRows * cell.lineHeight).min(height - at.yPx))
      )

  /** Whole rows across the canvas, a third of the way down: wherever a row's text starts, it is inside. */
  def pageDown(origin: (Int, Int), width: Int, height: Int, cell: CellMetrics): Region =
    val (left, top) = origin
    val below       = height / 3
    Region(left, top + below, width, (PageRows * cell.lineHeight).min(height - below))
