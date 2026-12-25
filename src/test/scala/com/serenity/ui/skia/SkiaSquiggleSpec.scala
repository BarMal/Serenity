package com.serenity.ui.skia

import java.awt.Font

import com.serenity.SkiaPixels
import com.serenity.testkit.AwtFonts
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.{RendererHighlights, ScreenIdentity, StyledFontCache}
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

  "A squiggle in a translated frame" should "paint the pixels its segments paint there" in
    Seq(1.0, 1.25, 2.0).foreach { scale =>
      val caches = SkiaTextCaches.fresh()
      def translated(draw: SkiaRenderSurface => Unit)(surface: SkiaRenderSurface): Unit =
        surface.pixels.withPixelTranslation(0.5, 1.0)(draw(surface))
      val expected = drawn(scale, caches)(translated(asSegments(_, _ => Int.MaxValue, 2, opaque)))
      val actual   = drawn(scale, caches)(translated(asSquiggles(_, _ => Int.MaxValue, 2, opaque)))
      withClue(s"at ${scale}x: ")(differingPixels(expected, actual) shouldBe 0)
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

  /** One squiggle drawn on a recording surface: its pixels and the paint areas recorded for it, in device pixels. */
  private def recorded(
    scale: Double,
    x: Int,
    width: Int,
    top: Int,
    amplitude: Int,
    kept: List[PixelRect] = Nil
  ): (Array[Int], Int, List[java.awt.Rectangle]) =
    val surface = Surface.Companion.makeRasterN32Premul(
      SkiaRenderSurface.deviceDimension(widthPx, scale),
      SkiaRenderSurface.deviceDimension(heightPx, scale)
    )
    val (renderSurface, log) =
      PaintLog.retaining(
        surface,
        metrics,
        font,
        widthPx,
        heightPx,
        scale,
        SkiaTextCaches.fresh(),
        styledFonts,
        ScreenIdentity(surface)
      )
    // No clear first: the recorder counts a squiggle inside a recent whole-surface record as covered, and a fresh
    // surface is transparent, so every painted pixel still stands out.
    renderSurface.withoutPixels(kept)(renderSurface.pixels.fillSquiggle(x, width, top, amplitude, Int.MaxValue, opaque))
    val squiggle = log.rects
    renderSurface.flush()
    (SkiaPixels.read(surface), surface.getWidth, squiggle)

  // A squiggle is booked as the one area it paints, not a record per segment: each record was a change-recorder entry
  // nothing merges, and a face with more descent (#2884's Noto Sans) made the squiggles taller and the records ~4x as
  // many on a typing frame of misspelled prose.
  for
    scale     <- Seq(1.0, 2.0)
    amplitude <- Seq(1, 2, 3)
    width     <- Seq(1, 9, 40)
  do
    s"A squiggle $width px wide, amplitude $amplitude, at ${scale}x" should
      "be recorded as one paint area holding every pixel it paints" in {
        val (pixels, stride, areas) = recorded(scale, 3, width, 20, amplitude)
        areas should have size 1
        val area    = areas.head
        val outside = pixels.indices.filter(i => pixels(i) != pixels(0) && !area.contains(i % stride, i / stride))
        withClue(s"painted pixels outside the recorded $area: ")(outside shouldBe empty)
      }

  "A squiggle booked as one area" should "still leave kept pixels as they were" in
    Seq(1.0, 2.0).foreach { scale =>
      val kept                = List(PixelRect(12, 18, 10, 10))
      val (pixels, stride, _) = recorded(scale, 3, 40, 20, 2, kept)
      val keptDevice = kept.map(rect =>
        java.awt.Rectangle(
          math.ceil(rect.xPx * scale).toInt,
          math.ceil(rect.yPx * scale).toInt,
          math.floor(rect.widthPx * scale).toInt,
          math.floor(rect.heightPx * scale).toInt
        )
      )
      val inKept = pixels.indices.filter(i => keptDevice.exists(_.contains(i % stride, i / stride)))
      withClue(s"at ${scale}x: ")(inKept.count(i => pixels(i) != pixels(0)) shouldBe 0)
      withClue(s"at ${scale}x the squiggle painted nothing beside the kept rect: ")(
        pixels.exists(_ != pixels(0)) shouldBe true
      )
    }

  "The squiggle tiles" should "be made once for each amplitude and colour, however many squiggles use them" in {
    val caches = SkiaTextCaches.fresh()
    val _      = drawn(1.0, caches)(asSquiggles(_, _ => Int.MaxValue, 2, opaque))
    val _      = drawn(1.0, caches)(asSquiggles(_, _ => Int.MaxValue, 2, opaque))
    val _      = drawn(1.0, caches)(asSquiggles(_, _ => Int.MaxValue, 1, opaque))
    val _      = drawn(1.0, caches)(asSquiggles(_, _ => Int.MaxValue, 2, translucent))
    caches.squiggles.size shouldBe 3
  }
