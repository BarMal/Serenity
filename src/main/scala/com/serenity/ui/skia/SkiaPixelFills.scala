package com.serenity.ui.skia

import com.serenity.ui.color.RenderColor
import com.serenity.ui.renderer.{PixelDrawing, RendererHighlights}
import org.jetbrains.skia.{Paint, Rect}

/** [[PixelDrawing]]'s fills for [[SkiaRenderSurface]]: each a single draw into Skia, kept off the pixels a frame holds
  * and booked in the frame's record.
  */
private[skia] trait SkiaPixelFills extends PixelDrawing with SkiaExcludedPixels:

  protected def blended(argb: Int): Int

  protected def filled(color: RenderColor): Paint

  protected def paintRect(area: Rect, paint: Paint): Unit

  protected def recordPaint(xPx: Double, yPx: Double, widthPx: Double, heightPx: Double, growPx: Double): Unit

  protected def squiggleTiles: SkiaSquiggleTiles

  override def fillPixelRect(xPx: Int, yPx: Int, widthPx: Int, heightPx: Int, color: RenderColor): Unit =
    val (width, height) = (widthPx.max(1), heightPx.max(1))
    painted.touched(xPx, yPx, width, height)
    paintRect(
      Rect.Companion.makeLTRB(xPx.toFloat, yPx.toFloat, (xPx + width).toFloat, (yPx + height).toFloat),
      filled(color)
    )

  /** One path of all the rects and one draw into Skia, not a native call each. The frame's record still gets each. */
  override def fillPixelRects(rects: IArray[Int], color: RenderColor): Unit =
    if rects.length >= 4 then drawRecorded(rects)((_, _) => RectPath.fill(canvas, rects, filled(color)))

  /** One image draw from the squiggle's painted strip, not a path of its segments (#2489), recorded as the box they
    * span.
    */
  override def fillSquiggle(
    startXPx: Int,
    widthPx: Int,
    topPx: Int,
    amplitude: Int,
    clipBottomPx: Int,
    color: RenderColor
  ): Unit =
    // Booked as the one box its segments span, worked out without making them, not a record per segment: the records
    // were change-recorder entries nothing merges, as many as the squiggle is wide and tall, so a face with more
    // descent cost a typing frame of misspelled prose four times as many (#2884). Recording more than was painted is
    // the safe direction.
    RendererHighlights.squiggleBounds(startXPx, widthPx, topPx, amplitude, clipBottomPx).foreach { box =>
      painted.touched(box.xPx, box.yPx, box.widthPx, box.heightPx)
      recordPaint(box.xPx.toDouble, box.yPx.toDouble, box.widthPx.toDouble, box.heightPx.toDouble, 0.0)
      awayFromKeptInside(box)(
        squiggleTiles.draw(canvas, amplitude, blended(color.argb), startXPx, topPx, box.rightPx, box.bottomPx)
      )
    }

  /** Records `rects` as painted, one-pixel minimum, then runs `draw` with their right and bottom, off kept pixels. */
  private def drawRecorded(rects: IArray[Int])(draw: (Int, Int) => Unit): Unit =
    val (left, top, right, bottom) =
      (0 until rects.length by 4).foldLeft((Int.MaxValue, Int.MaxValue, Int.MinValue, Int.MinValue)) {
        case ((l, t, r, b), i) =>
          val (x, y, w, h) = (rects(i), rects(i + 1), rects(i + 2).max(1), rects(i + 3).max(1))
          painted.touched(x, y, w, h)
          recordPaint(x.toDouble, y.toDouble, w.toDouble, h.toDouble, 0.0)
          (l.min(x), t.min(y), r.max(x + w), b.max(y + h))
      }
    awayFromKept(left.toFloat, top.toFloat, right.toFloat, bottom.toFloat)(draw(right, bottom))
