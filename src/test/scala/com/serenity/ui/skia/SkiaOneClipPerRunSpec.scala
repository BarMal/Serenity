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

  /** How many pixels outside `kept` differ from the same draw with nothing kept off, and whether the kept ones hold. */
  private def compared(clipped: FramePixels, free: FramePixels, kept: List[PixelRect], scale: Double): (Int, Boolean) =
    val inside               = insideKept(kept, scale)
    val pixels               = for y <- 0 until clipped.heightPx; x <- 0 until clipped.widthPx yield (x, y)
    val (keptPixels, others) = pixels.partition(inside(_, _))
    val differing            = others.count((x, y) => clipped.rgbAt(x, y) != free.rgbAt(x, y))
    (differing, keptPixels.forall((x, y) => (clipped.rgbAt(x, y) & 0xffffff) == 0x123456))

  /** What a run looks like beside kept rows: `differing` pixels off them are not what an unclipped run shows, against
    * `differingInPieces` for one drawn again in each rectangle they leave; `held` when the rows are as they were; and
    * the `pieces` its glyphs were drawn in, beside those of its background.
    */
  final private case class Beside(differing: Int, differingInPieces: Int, held: Boolean, pieces: Long)

  /** A run whose glyphs reach over a kept row above its baseline and one below it, inset from both sides. */
  private def runOverKeptRows(devicePx: Int, scale: Double, shadowed: Boolean): Beside =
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
    def inPieces(surface: RenderSurface): Unit =
      PixelRect.uncoveredWithin(PixelRect(0, 0, width, height), kept).foreach { piece =>
        surface.panelOutlines
          .getOrElse(fail("expected panel outlines"))
          .withPixelClip(piece.xPx, piece.yPx, piece.widthPx, piece.heightPx)(paint("Agyj")(surface))
      }
    val clipped                = drawn(width, height, scale, fontPx, kept, keepOff = true)(paint("Agyj"))
    val background             = drawn(width, height, scale, fontPx, kept, keepOff = true)(paint(""))
    val free                   = drawn(width, height, scale, fontPx, kept, keepOff = false)(paint("Agyj"))
    val pieces                 = drawn(width, height, scale, fontPx, kept, keepOff = false)(inPieces)
    val (differing, held)      = compared(clipped.frame, free.frame, kept, scale)
    val (differingInPieces, _) = compared(pieces.frame, free.frame, kept, scale)
    Beside(differing, differingInPieces, held, clipped.clipPieces - background.clipPieces)

  for
    scale    <- List(1.0, 1.25, 2.0)
    shadowed <- List(false, true)
  do
    s"A text run${if shadowed then " with a shadow" else ""} over kept rows at ${scale}x" should
      "be drawn once, and show off them exactly what it shows with nothing kept" in
      List(16, 40, TallestMaskPx).foreach { devicePx =>
        val run = runOverKeptRows(devicePx, scale, shadowed)
        withClue(s"$devicePx px: ")((run.differing, run.held, run.pieces) shouldBe ((0, true, 1L)))
      }

    // An outline's edge is antialiased as it is drawn, and Skia rounds that differently under a clip of any shape.
    it should s"be no further from that than a run drawn in pieces when its glyphs are outlines${if shadowed then ", shadow and all" else ""}" in
      List(TallestMaskPx + 1, TallestMaskPx + 40).foreach { devicePx =>
        val run = runOverKeptRows(devicePx, scale, shadowed)
        withClue(s"$devicePx px, $run: ") {
          (run.held, run.pieces) shouldBe ((true, 1L))
          run.differingInPieces should be > 0
          run.differing should be <= run.differingInPieces
        }
      }

  /** A squiggle in a box of rows 20 to 22, with a kept row that starts at `keptTop`. */
  private def squiggleAbove(keptTop: Int, scale: Double): (Int, Boolean, Long) =
    val kept                          = List(PixelRect(0, keptTop, 80, 16))
    def paint(surface: RenderSurface) = surface.pixels.fillSquiggle(8, 40, 20, 2, 40, ink)
    val clipped                       = drawn(80, 60, scale, 12f, kept, keepOff = true)(paint)
    val free                          = drawn(80, 60, scale, 12f, kept, keepOff = false)(paint)
    val (differing, held)             = compared(clipped.frame, free.frame, kept, scale)
    (differing, held, clipped.clipPieces)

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
