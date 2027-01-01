package com.serenity.ui.layout

/** Straight strokes as the pixel rects a surface without strokes of its own fills for them. */
object PixelStrokes:

  /** Each line of `lines`, `x1, y1, x2, y2` four ints apiece, as pixel rects `x, y, width, height`, `strokeWidthPx`
    * thick: a horizontal or vertical line is one rect, a diagonal one a stroke-sized square at each of its steps.
    */
  def steppedRects(lines: IArray[Int], strokeWidthPx: Int): IArray[Int] =
    val half = strokeWidthPx / 2
    IArray.from((0 until lines.length by 4).flatMap { i =>
      val (x1, y1, x2, y2) = (lines(i), lines(i + 1), lines(i + 2), lines(i + 3))
      val (dx, dy)         = (x2 - x1, y2 - y1)
      if dy == 0 then List(math.min(x1, x2), y1 - half, math.abs(dx) + strokeWidthPx, strokeWidthPx)
      else if dx == 0 then List(x1 - half, math.min(y1, y2), strokeWidthPx, math.abs(dy) + strokeWidthPx)
      else
        val steps = math.max(math.abs(dx), math.abs(dy))
        (0 to steps).flatMap { step =>
          List(x1 + dx * step / steps - half, y1 + dy * step / steps - half, strokeWidthPx, strokeWidthPx)
        }
    })
