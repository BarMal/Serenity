package com.serenity.ui.skia

import java.awt.Rectangle

import com.serenity.SkiaPixels
import com.serenity.testkit.TestFontSpecs
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.{ScreenIdentity, StyledFontCache}
import org.jetbrains.skia.Surface
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The window controls' icons stroked by Skia: straight strokes stay on whole pixels, diagonals are smoothed, and the
  * frame's record and the kept pixels hold as for any other paint.
  */
class SkiaStrokeLinesSpec extends AnyFlatSpec with Matchers:

  private val metrics     = CellMetrics(charWidth = 7, lineHeight = 13, ascent = 10)
  private val styledFonts = StyledFontCache()
  private val font        = TestFontSpecs.logical("Monospaced", 12)
  private val widthPx     = 64
  private val heightPx    = 48
  // A fresh surface is transparent, and is left uncleared: the recorder counts a paint inside a recent whole-surface
  // record as covered, which would hide the strokes' own records.
  private val paper = 0x00000000
  private val ink   = 0xff000000

  private val straight = IArray(10, 10, 40, 10, 50, 5, 50, 35)
  private val diagonal = IArray(10, 15, 40, 45)

  final private case class Drawn(pixels: Array[Int], width: Int, painted: List[Rectangle]):
    def at(x: Int, y: Int): Int = pixels(y * width + x)

    def inked: Seq[(Int, Int)] =
      for
        y <- 0 until pixels.length / width
        x <- 0 until width
        if at(x, y) != paper
      yield (x, y)

  private def drawn(scale: Double)(draw: SkiaRenderSurface => Unit): Drawn =
    val surface = Surface.Companion.makeRasterN32Premul(
      SkiaRenderSurface.deviceDimension(widthPx, scale),
      SkiaRenderSurface.deviceDimension(heightPx, scale)
    )
    val (renderSurface, log) = PaintLog.retaining(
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
    draw(renderSurface)
    val painted = log.rects
    renderSurface.flush()
    Drawn(SkiaPixels.read(surface), surface.getWidth, painted)

  private def stroked(lines: IArray[Int], strokeWidthPx: Int)(surface: SkiaRenderSurface): Unit =
    surface.pixels.strokeLines(lines, strokeWidthPx, RenderColor.fromArgb(ink))

  for
    scale       <- Seq(1.0, 2.0)
    strokeWidth <- Seq(1, 2, 3)
  do
    s"A horizontal and a vertical stroke $strokeWidth px wide at ${scale}x" should "cover whole pixels" in {
      val picture = drawn(scale)(stroked(straight, strokeWidth))
      picture.inked should not be empty
      picture.inked.filter((x, y) => picture.at(x, y) != ink) shouldBe empty
    }

  for scale <- Seq(1.0, 1.5, 2.0) do
    s"A diagonal stroke at ${scale}x" should "be smoothed, its edge pixels partly covered" in {
      val picture = drawn(scale)(stroked(diagonal, 2))
      picture.inked.count((x, y) => picture.at(x, y) != ink) should be > 0
    }

    s"The frame's record at ${scale}x" should "cover every pixel a stroke inks" in {
      val picture = drawn(scale)(stroked(straight ++ diagonal, 2))
      picture.inked should not be empty
      picture.inked.filterNot((x, y) => picture.painted.exists(_.contains(x, y))) shouldBe empty
    }

    s"Kept pixels at ${scale}x" should "be left as they were by a stroke across them" in {
      val kept    = PixelRect(20, 20, 20, 20)
      val picture = drawn(scale)(surface => surface.withoutPixels(List(kept))(stroked(diagonal, 3)(surface)))
      val left    = math.ceil(kept.xPx * scale).toInt
      val top     = math.ceil(kept.yPx * scale).toInt
      val right   = math.floor((kept.xPx + kept.widthPx) * scale).toInt
      val bottom  = math.floor((kept.yPx + kept.heightPx) * scale).toInt
      picture.inked should not be empty
      picture.inked.filter((x, y) => x >= left && x < right && y >= top && y < bottom) shouldBe empty
    }
