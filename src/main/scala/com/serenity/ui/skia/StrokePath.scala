package com.serenity.ui.skia

import org.jetbrains.skia.{Canvas, Paint, PathBuilder}

/** Lines drawn as one path: one call into Skia, not one for each. */
private[skia] object StrokePath:

  /** Strokes `lines`, (x1, y1, x2, y2) quads, with `paint`, each moved by `offsetPx` on both axes. */
  def stroke(canvas: Canvas, lines: IArray[Int], offsetPx: Float, paint: Paint): Unit =
    val builder = PathBuilder()
    try
      (0 until lines.length by 4).foreach { i =>
        val _ = builder.moveTo(lines(i) + offsetPx, lines(i + 1) + offsetPx)
        val _ = builder.lineTo(lines(i + 2) + offsetPx, lines(i + 3) + offsetPx)
      }
      val path = builder.detach()
      try
        val _ = canvas.drawPath(path, paint)
      finally path.close()
    finally builder.close()
