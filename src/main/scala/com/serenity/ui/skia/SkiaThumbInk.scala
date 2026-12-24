package com.serenity.ui.skia

import com.serenity.ui.renderer.ThumbPaint
import org.jetbrains.skia.{Canvas, Paint, Rect}

/** Fills scrollbar thumbs over a presented frame on a canvas in the frame's device pixels, as carets are filled: each
  * covers exactly the pixels the frame's own unsmoothed rect fill would ([[ThumbPaint.deviceRect]]).
  */
private[serenity] object SkiaThumbInk:

  def draw(canvas: Canvas, thumbs: List[ThumbPaint], scaleX: Double, scaleY: Double): Unit =
    if thumbs.nonEmpty then
      val ink = new Paint()
      try
        ink.setAntiAlias(false)
        thumbs.foreach { thumb =>
          val area = thumb.deviceRect(scaleX, scaleY)
          ink.setColor(thumb.color.argb)
          val _ = canvas.drawRect(
            Rect.Companion.makeXYWH(area.left.toFloat, area.top.toFloat, area.width.toFloat, area.height.toFloat),
            ink
          )
        }
      finally ink.close()
