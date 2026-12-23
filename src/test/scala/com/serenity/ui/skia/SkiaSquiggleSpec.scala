package com.serenity.ui.skia

import java.awt.Font

import com.serenity.SkiaPixels
import com.serenity.testkit.AwtFonts
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.{RendererHighlights, StyledFontCache}
import org.jetbrains.skia.Surface
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A misspelling's squiggle drawn as one tiled rect paints exactly the pixels the batch of one-pixel-high segments it
  * replaces paints (#2489), at every width, phase, amplitude, clip, colour and device scale.
  */
class SkiaSquiggleSpec extends AnyFlatSpec with Matchers:

  private val metrics     = CellMetrics(charWidth = 7, lineHeight = 13, ascent = 10)
  private val styledFonts = StyledFontCache()
  private val font        = AwtFonts.spec(new Font(Font.MONOSPACED, Font.PLAIN, 12))
  private val widthPx     = 80
  private val heightPx    = 41 * 6 + 4
  private val background  = RenderColor.fromArgb(0xfff4f1e8)
  private val opaque      = RenderColor.fromArgb(0xffc0392b)
  private val translucent = RenderColor.fromArgb(0x80c0392b)

  /** One squiggle a row, widths 0 to 40, starting on odd and even pixels in turn. */
  private val squiggles: Seq[(Int, Int, Int)] = (0 to 40).map(width => (3 + width % 2, width, 2 + width * 6))

  private def drawn(scale: Double, caches: SkiaTextCaches)(draw: SkiaRenderSurface => Unit): Array[Int] =
    val surface = Surface.Companion.makeRasterN32Premul(
      SkiaRenderSurface.deviceDimension(widthPx, scale),
      SkiaRenderSurface.deviceDimension(heightPx, scale)
    )
    val renderSurface =
      SkiaRenderSurface.retaining(surface, metrics, font, widthPx, heightPx, scale, caches, styledFonts)
    renderSurface.clearViewport(background)
    draw(renderSurface)
    renderSurface.flush()
    SkiaPixels.read(surface)

  private def asSegments(surface: SkiaRenderSurface, clip: Int => Int, amplitude: Int, colour: RenderColor): Unit =
    squiggles.foreach { (x, width, top) =>
      val rects = RendererHighlights.squiggleRects(x, width, top, amplitude, clip(top))
      if rects.nonEmpty then surface.pixels.fillPixelRects(rects, colour)
    }

  private def asSquiggles(surface: SkiaRenderSurface, clip: Int => Int, amplitude: Int, colour: RenderColor): Unit =
    squiggles.foreach((x, width, top) => surface.pixels.fillSquiggle(x, width, top, amplitude, clip(top), colour))

  private def differingPixels(expected: Array[Int], actual: Array[Int]): Int =
    expected.indices.count(i => expected(i) != actual(i))

  private val clips: Seq[(String, Int => Int => Int)] = Seq(
    "unclipped"        -> (_ => _ => Int.MaxValue),
    "last row clipped" -> (amplitude => top => top + amplitude),
    "two rows clipped" -> (amplitude => top => top + amplitude - 1),
    "wholly clipped"   -> (_ => top => top)
  )

  for
    scale            <- Seq(1.0, 1.25, 1.5, 2.0)
    (colourName, c)  <- Seq("opaque" -> opaque, "translucent" -> translucent)
    amplitude        <- Seq(1, 2)
    (clipName, clip) <- clips
  do
    s"A squiggle at ${scale}x, $colourName, amplitude $amplitude, $clipName" should
      "paint the pixels its one-pixel segments paint" in {
        val caches   = SkiaTextCaches.fresh()
        val expected = drawn(scale, caches)(asSegments(_, clip(amplitude), amplitude, c))
        val actual   = drawn(scale, caches)(asSquiggles(_, clip(amplitude), amplitude, c))
        differingPixels(expected, actual) shouldBe 0
      }

  "A squiggle in a translated frame" should "paint the pixels its segments paint there" in {
    Seq(1.0, 1.25, 2.0).foreach { scale =>
      val caches = SkiaTextCaches.fresh()
      def translated(draw: SkiaRenderSurface => Unit)(surface: SkiaRenderSurface): Unit =
        surface.pixels.withPixelTranslation(0.5, 1.0)(draw(surface))
      val expected = drawn(scale, caches)(translated(asSegments(_, _ => Int.MaxValue, 2, opaque)))
      val actual   = drawn(scale, caches)(translated(asSquiggles(_, _ => Int.MaxValue, 2, opaque)))
      withClue(s"at ${scale}x: ")(differingPixels(expected, actual) shouldBe 0)
    }
  }

  "A squiggle beside kept pixels" should "leave them as its segments leave them" in {
    val kept = List(PixelRect(10, 40, 30, 60), PixelRect(0, 150, 80, 6))
    Seq(1.0, 2.0).foreach { scale =>
      val caches = SkiaTextCaches.fresh()
      def keeping(draw: SkiaRenderSurface => Unit)(surface: SkiaRenderSurface): Unit =
        surface.withoutPixels(kept)(draw(surface))
      val expected = drawn(scale, caches)(keeping(asSegments(_, _ => Int.MaxValue, 2, opaque)))
      val actual   = drawn(scale, caches)(keeping(asSquiggles(_, _ => Int.MaxValue, 2, opaque)))
      withClue(s"at ${scale}x: ")(differingPixels(expected, actual) shouldBe 0)
    }
  }

  "The squiggle tiles" should "be made once for each amplitude and colour, however many squiggles use them" in {
    val caches = SkiaTextCaches.fresh()
    val _      = drawn(1.0, caches)(asSquiggles(_, _ => Int.MaxValue, 2, opaque))
    val _      = drawn(1.0, caches)(asSquiggles(_, _ => Int.MaxValue, 2, opaque))
    val _      = drawn(1.0, caches)(asSquiggles(_, _ => Int.MaxValue, 1, opaque))
    val _      = drawn(1.0, caches)(asSquiggles(_, _ => Int.MaxValue, 2, translucent))
    caches.squiggles.size shouldBe 3
  }
