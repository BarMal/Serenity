package com.serenity.ui.skia

import java.util.concurrent.ConcurrentHashMap

import com.serenity.ui.renderer.RendererHighlights
import org.jetbrains.skia.{
  BlendMode,
  Canvas,
  FilterMipmap,
  FilterMode,
  Image,
  MipmapMode,
  Paint,
  Rect,
  SamplingMode,
  Surface
}

/** A misspelling's zig-zag already painted, one strip per amplitude and colour (#2489): a squiggle is then one image
  * draw, where it was a path of one-pixel segments whose scan conversion was most of its cost.
  *
  * A strip is painted with the same opaque, unantialiased segment fills the path made, onto transparent pixels, so a
  * texel holds exactly the premultiplied colour a segment fill leaves. It is drawn nearest-neighbour, so each device
  * pixel takes the texel its centre falls in, as it fell inside or outside a segment's rect.
  */
final class SkiaSquiggleTiles:

  final private case class Key(amplitude: Int, argb: Int)

  private val strips = new ConcurrentHashMap[Key, Image]()

  def size: Int = strips.size

  private val stripPaint = Paint()
  stripPaint.setAntiAlias(false)
  stripPaint.setBlendMode(BlendMode.SRC_OVER)

  def stripFor(amplitude: Int, argb: Int): Image =
    strips.computeIfAbsent(Key(amplitude, argb), key => paintedStrip(key.amplitude, key.argb))

  /** Draws the squiggle starting at `startXPx`, `topPx` whose segments reach `rightPx` and `bottomPx`, one strip-width
    * at a time from the strip's own start, so it stays in phase.
    */
  def draw(canvas: Canvas, amplitude: Int, argb: Int, startXPx: Int, topPx: Int, rightPx: Int, bottomPx: Int): Unit =
    val strip   = stripFor(amplitude, argb)
    val rows    = (bottomPx - topPx).toFloat
    val drawnPx = rightPx - startXPx
    (0 until drawnPx by SkiaSquiggleTiles.StripWidthPx).foreach { chunkStartPx =>
      val chunkPx = math.min(SkiaSquiggleTiles.StripWidthPx, drawnPx - chunkStartPx).toFloat
      val _ = canvas.drawImageRect(
        strip,
        Rect.Companion.makeXYWH(0f, 0f, chunkPx, rows),
        Rect.Companion.makeXYWH((startXPx + chunkStartPx).toFloat, topPx.toFloat, chunkPx, rows),
        SkiaSquiggleTiles.Nearest,
        stripPaint,
        true
      )
    }

  private def paintedStrip(amplitude: Int, argb: Int): Image =
    val surface = Surface.Companion.makeRasterN32Premul(SkiaSquiggleTiles.StripWidthPx, amplitude + 1)
    try
      val paint = Paint()
      try
        paint.setAntiAlias(false)
        paint.setBlendMode(BlendMode.SRC_OVER)
        paint.setColor(argb)
        val canvas = surface.getCanvas
        canvas.clear(0x00000000)
        RendererHighlights.forEachSquiggleSegment(0, SkiaSquiggleTiles.StripWidthPx, 0, amplitude) {
          (xPx, yPx, widthPx) =>
            val _ = canvas.drawRect(Rect.Companion.makeXYWH(xPx.toFloat, yPx.toFloat, widthPx.toFloat, 1f), paint)
        }
      finally paint.close()
      surface.makeImageSnapshot()
    finally surface.close()

object SkiaSquiggleTiles:

  /** Wide enough for any word on one row, and a whole number of periods at every amplitude, so a squiggle longer than
    * it continues from its start in the same phase.
    */
  val StripWidthPx: Int = 1024

  val Nearest: SamplingMode = FilterMipmap(FilterMode.NEAREST, MipmapMode.NONE)
