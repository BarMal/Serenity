package com.serenity.ui.skia

import com.serenity.diagnostics.{FrameCounter, FrameCounters}
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.RenderSurface
import com.serenity.ui.theme.TextStyle
import com.serenity.{FramePixels, SkiaFrames}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #2445: a draw near the pixels a frame keeps is made once where it can be. A text run is cut by one clip with the
  * kept rects taken out of it, not drawn again in each rectangle they leave, and a squiggle, which paints nothing
  * outside its box, is clipped only when that box overlaps a kept rect.
  */
class SkiaOneClipPerRunSpec extends AnyFlatSpec with Matchers:

  private val page     = RenderColor.fromArgb(0xffffffff)
  private val sentinel = RenderColor.fromArgb(0xff123456)
  private val ink      = RenderColor.fromArgb(0xffc02020)

  /** Skia draws a glyph of up to this many device pixels from a mask, and a taller one as an outline. */
  private val TallestMaskPx = 256

  final private case class Drawn(frame: FramePixels, clipPieces: Long)

  /** A frame of `width` x `height` logical pixels at `scale` where the kept rects hold the sentinel, painted by `paint`
    * with them kept off, or with nothing kept off.
    */
  private def drawn(width: Int, height: Int, scale: Double, fontPx: Float, kept: List[PixelRect], keepOff: Boolean)(
    paint: RenderSurface => Unit
  ): Drawn =
    val metrics = CellMetrics(charWidth = 8, lineHeight = 16, ascent = 12)
    val image   = SkiaFrames.newFrame((width * scale).toInt, (height * scale).toInt)
    val surface = SkiaFrames.surfaceOver(
      image,
      metrics,
      TestFontSpecs.logical("Monospaced", fontPx),
      width,
      height,
      scale,
      persists = true,
      TestMeasure.renderCaches()
    )
    surface.clearViewport(page)
    kept.foreach(rect => surface.pixels.fillPixelRect(rect.xPx, rect.yPx, rect.widthPx, rect.heightPx, sentinel))
    surface.panelOutlines
      .getOrElse(fail("expected panel outlines"))
      .withoutPixels(if keepOff then kept else Nil)(paint(surface))
    surface.flush()
    val counters = new FrameCounters
    counters.setEnabled(true)
    surface.activity.drainInto(counters)
    counters.frameFinished()
    Drawn(image, counters.lastFrame(FrameCounter.ClipPieces))

  private def insideKept(kept: List[PixelRect], scale: Double)(x: Int, y: Int): Boolean =
    kept.exists(rect =>
      x >= rect.xPx * scale && x < rect.rightPx * scale && y >= rect.yPx * scale && y < rect.bottomPx * scale
    )

  /** How far each pixel outside `kept` is from the same draw with nothing kept off, and whether the kept ones hold. */
  private def compared(clipped: FramePixels, free: FramePixels, kept: List[PixelRect], scale: Double): (Int, Boolean) =
    val inside               = insideKept(kept, scale)
    val pixels               = for y <- 0 until clipped.heightPx; x <- 0 until clipped.widthPx yield (x, y)
    val (keptPixels, others) = pixels.partition(inside(_, _))
    val furthest = others.map { (x, y) =>
      val (a, b) = (clipped.rgbAt(x, y), free.rgbAt(x, y))
      List(0, 8, 16).map(shift => ((a >> shift & 0xff) - (b >> shift & 0xff)).abs).max
    }.max
    (furthest, keptPixels.forall((x, y) => (clipped.rgbAt(x, y) & 0xffffff) == 0x123456))

  /** A run whose glyphs reach over a kept row above its baseline and one below it, inset from both sides, and the
    * pieces its glyphs were drawn in, beside those of its background.
    */
  private def runOverKeptRows(devicePx: Int, scale: Double, shadowed: Boolean): (Int, Boolean, Long) =
    val fontPx = (devicePx / scale).toFloat
    val unit   = (fontPx / 4).toInt.max(4) / 4 * 4
    val width  = unit * 12
    val height = unit * 8
    val kept = List(
      PixelRect(unit, unit * 3, width - 2 * unit, unit / 4 * 4),
      PixelRect(unit, unit * 5, width - 2 * unit, unit / 4 * 4)
    )
    def paint(text: String)(surface: RenderSurface): Unit =
      surface.setBackgroundColor(page)
      surface.setForegroundColor(ink)
      if shadowed then surface.enableStyle(TextStyle(isShadowed = true))
      surface.text.drawRunPx(unit / 2 + 0.3f, unit, (width - unit).toFloat, unit * 6, unit * 4, text)
    val clipped          = drawn(width, height, scale, fontPx, kept, keepOff = true)(paint("Agyj"))
    val free             = drawn(width, height, scale, fontPx, kept, keepOff = false)(paint("Agyj"))
    val background       = drawn(width, height, scale, fontPx, kept, keepOff = true)(paint(""))
    val (furthest, held) = compared(clipped.frame, free.frame, kept, scale)
    (furthest, held, clipped.clipPieces - background.clipPieces)

  for
    scale    <- List(1.0, 1.25, 2.0)
    shadowed <- List(false, true)
  do
    s"A text run${if shadowed then " with a shadow" else ""} over kept rows at ${scale}x" should
      "be drawn once, and show off them exactly what it shows with nothing kept" in
      List(16, 40, TallestMaskPx).foreach { devicePx =>
        withClue(s"$devicePx px: ")(runOverKeptRows(devicePx, scale, shadowed) shouldBe ((0, true, 1L)))
      }

    it should s"be drawn once and leave them alone when its glyphs are outlines${if shadowed then ", shadow and all"
      else ""}" in {
      val (furthest, held, pieces) = runOverKeptRows(TallestMaskPx + 40, scale, shadowed)

      (held, pieces) shouldBe ((true, 1L))
      // An outline's edge is antialiased as it is drawn, and Skia rounds that differently under a clip of any shape.
      furthest should be <= 48
    }

  /** A squiggle in a box of rows 20 to 22, with a kept row that starts at `keptTop`. */
  private def squiggleAbove(keptTop: Int, scale: Double): (Int, Boolean, Long) =
    val kept                          = List(PixelRect(0, keptTop, 80, 16))
    def paint(surface: RenderSurface) = surface.pixels.fillSquiggle(8, 40, 20, 2, 40, ink)
    val clipped                       = drawn(80, 60, scale, 12f, kept, keepOff = true)(paint)
    val free                          = drawn(80, 60, scale, 12f, kept, keepOff = false)(paint)
    val (furthest, held)              = compared(clipped.frame, free.frame, kept, scale)
    (furthest, held, clipped.clipPieces)

  for scale <- List(1.0, 2.0) do
    s"A squiggle at ${scale}x" should "not be clipped when its box ends where a kept row starts" in {
      squiggleAbove(keptTop = 23, scale) shouldBe ((0, true, 0L))
    }

    it should "be clipped off a kept row its box reaches one pixel into" in {
      squiggleAbove(keptTop = 22, scale) shouldBe ((0, true, 1L))
    }

  "A squiggle at a scale whose pixels do not line up" should "leave a kept row its box touches alone" in {
    val (_, held, _) = squiggleAbove(keptTop = 23, 1.25)

    held shouldBe true
  }
