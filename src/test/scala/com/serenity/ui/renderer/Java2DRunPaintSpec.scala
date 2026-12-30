package com.serenity.ui.renderer

import java.awt.Color

import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.terminal.AwtColours
import com.serenity.ui.theme.TextStyle
import com.serenity.{FrameBackend, FramePixels, SkiaFrames}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a run paints on a [[RenderSurface]]: its background only where the pixels are not already that colour, its
  * glyphs inside the clip in force, and an underline as a rule rather than a font attribute. The scenes and assertions
  * are shared by every backend; each asserts pixel colours and ink presence only, never the shape of a glyph, so the
  * tolerance between rasterisers is none needed.
  */
abstract class RunPaintBehaviour extends AnyFlatSpec with Matchers:

  protected def frames: FrameBackend

  private val metrics    = CellMetrics(charWidth = 7, lineHeight = 13, ascent = 10)
  private val font       = TestFontSpecs.logical("Monospaced", 12)
  private val width      = 210
  private val height     = 130
  private val navy       = new Color(10, 20, 60)
  private val marker     = 0xff00ff00
  private val runLeftPx  = 14
  private val runTopPx   = 26
  private val runWidthPx = 56

  private def freshImage(): FramePixels = frames.newFrame(width, height)

  private def surfaceOver(image: FramePixels): RenderSurface =
    frames.surfaceOver(image, metrics, font, width, height, 1.0, persists = false, TestMeasure.renderCaches())

  private def drawBlankRun(surface: RenderSurface, background: Color): Unit =
    surface.setBackgroundColor(AwtColours.fromAwt(background))
    surface.text.drawRunPx(runLeftPx.toFloat, runTopPx, runWidthPx.toFloat, metrics.lineHeight, metrics.ascent, "")

  private val insideRun = (runLeftPx + 20, runTopPx + 5)

  private def markInsideRun(image: FramePixels): Unit = image.stamp(insideRun._1, insideRun._2, marker)

  private def pixelInsideRun(image: FramePixels): Int = image.rgbAt(insideRun._1, insideRun._2)

  "A run whose background is the colour the viewport was just cleared to" should "not paint that background again" in {
    val image   = freshImage()
    val surface = surfaceOver(image)
    surface.clearViewport(AwtColours.fromAwt(navy))
    markInsideRun(image)

    drawBlankRun(surface, navy)

    pixelInsideRun(image) shouldBe marker
  }

  it should "not paint again after the viewport was cleared around preserved rectangles that miss the run" in {
    val image   = freshImage()
    val surface = surfaceOver(image)
    surface.clearViewportExcept(AwtColours.fromAwt(navy), List(PixelRect(150, 0, 40, 40)))
    markInsideRun(image)

    drawBlankRun(surface, navy)

    pixelInsideRun(image) shouldBe marker
  }

  it should "not paint again inside a pixel translation" in {
    val image   = freshImage()
    val surface = surfaceOver(image)
    surface.clearViewport(AwtColours.fromAwt(navy))
    markInsideRun(image)

    surface.pixels.withPixelTranslation(0.0, 0.0)(drawBlankRun(surface, navy))

    pixelInsideRun(image) shouldBe marker
  }

  "A run whose background differs from the cleared colour" should "still paint its background" in {
    val image   = freshImage()
    val surface = surfaceOver(image)
    surface.clearViewport(AwtColours.fromAwt(navy))
    markInsideRun(image)

    drawBlankRun(surface, Color.RED)

    pixelInsideRun(image) shouldBe Color.RED.getRGB
  }

  "A run on a surface that was never cleared" should "paint its background" in {
    val image   = freshImage()
    val surface = surfaceOver(image)
    markInsideRun(image)

    drawBlankRun(surface, navy)

    pixelInsideRun(image) shouldBe navy.getRGB
  }

  "A run over pixels another draw touched since the clear" should "paint its background" in {
    val image   = freshImage()
    val surface = surfaceOver(image)
    surface.clearViewport(AwtColours.fromAwt(navy))
    surface.pixels.fillPixelRect(runLeftPx, runTopPx, 6, metrics.lineHeight, AwtColours.fromAwt(Color.RED))
    markInsideRun(image)

    drawBlankRun(surface, navy)

    pixelInsideRun(image) shouldBe navy.getRGB
    image.rgbAt(runLeftPx + 2, runTopPx + 2) shouldBe navy.getRGB
  }

  "A run in a rectangle the clear preserved" should "paint its background" in {
    val image   = freshImage()
    val surface = surfaceOver(image)
    surface.clearViewportExcept(
      AwtColours.fromAwt(navy),
      List(PixelRect(runLeftPx - 4, runTopPx - 4, runWidthPx + 8, metrics.lineHeight + 8))
    )
    markInsideRun(image)

    drawBlankRun(surface, navy)

    pixelInsideRun(image) shouldBe navy.getRGB
  }

  "A run on a translucent clear colour" should "paint its background, which blends rather than replaces" in {
    val translucent = new Color(10, 20, 60, 120)
    val image       = freshImage()
    val surface     = surfaceOver(image)
    surface.clearViewport(AwtColours.fromAwt(translucent))
    markInsideRun(image)

    drawBlankRun(surface, translucent)

    pixelInsideRun(image) should not be marker
  }

  "A run painted while a translucency scale is active" should "paint its background" in {
    val image   = freshImage()
    val surface = surfaceOver(image)
    surface.clearViewport(AwtColours.fromAwt(navy))
    markInsideRun(image)

    surface.effects.getOrElse(fail("expected alpha compositing")).setAlpha(0.5f)
    drawBlankRun(surface, navy)

    pixelInsideRun(image) should not be marker
  }

  "A row of runs" should "paint the same pixels as when every background is repainted" in {
    val runs = List(
      (14.0f, 28.0f, "Hello", navy, Color.WHITE),
      (42.0f, 35.0f, "World", Color.DARK_GRAY, Color.YELLOW),
      (77.0f, 28.0f, "again", navy, Color.WHITE),
      (105.5f, 28.5f, "last.", navy, Color.CYAN)
    )
    def paint(forceEveryFill: Boolean): FramePixels =
      val image   = freshImage()
      val surface = surfaceOver(image)
      surface.clearViewport(AwtColours.fromAwt(navy))
      if forceEveryFill then surface.pixels.fillPixelRect(0, 0, width, height, AwtColours.fromAwt(navy))
      List(26, 52).foreach { top =>
        runs.foreach { (x, runWidth, text, background, foreground) =>
          surface.setBackgroundColor(AwtColours.fromAwt(background))
          surface.setForegroundColor(AwtColours.fromAwt(foreground))
          surface.text.drawRunPx(x, top, runWidth, metrics.lineHeight, metrics.ascent, text, clipGlyphToRun = true)
        }
      }
      surface.flush()
      image

    val skipped   = paint(forceEveryFill = false)
    val repainted = paint(forceEveryFill = true)

    val differing = skipped.rgbPixels.zip(repainted.rgbPixels).zipWithIndex.collect {
      case ((left, right), index) if left != right => (index % width, index / width)
    }
    differing shouldBe empty
  }

  "A glyph run" should "stay inside the clip in force and leave that clip in force afterwards" in {
    val image   = freshImage()
    val surface = surfaceOver(image)
    surface.clearViewport(AwtColours.fromAwt(Color.BLACK))
    surface.setForegroundColor(AwtColours.fromAwt(Color.WHITE))
    surface.setBackgroundColor(AwtColours.fromAwt(Color.BLACK))

    surface.panelOutlines.getOrElse(fail("expected rect clipping")).withRectClip(1, 2, 2, 1) {
      surface.text.drawRunPx(0f, 26, 140f, metrics.lineHeight, metrics.ascent, "MMMMMMMMMMMMMMMMMMMM")
      surface.text.drawRunPx(0f, 26, 140f, metrics.lineHeight, metrics.ascent, "MMMMMMMMMMMMMMMMMMMM")
    }
    val insideClip  = inkIn(image, 7, 21, 26, 39)
    val outsideClip = inkIn(image, 0, 7, 26, 39) + inkIn(image, 21, 140, 26, 39)
    insideClip should be > 0
    outsideClip shouldBe 0

    surface.text.drawRunPx(0f, 52, 140f, metrics.lineHeight, metrics.ascent, "MMMMMMMMMMMMMMMMMMMM")
    inkIn(image, 0, 7, 52, 65) should be > 0
    inkIn(image, 100, 140, 52, 65) should be > 0
  }

  "An underlined run" should "draw a rule under its text across the run" in {
    val image   = freshImage()
    val surface = surfaceOver(image)
    surface.clearViewport(AwtColours.fromAwt(Color.BLACK))
    surface.setForegroundColor(AwtColours.fromAwt(Color.WHITE))
    surface.setBackgroundColor(AwtColours.fromAwt(Color.BLACK))

    surface.enableStyle(TextStyle.underlined)
    surface.text.drawRunPx(14f, 26, 56f, metrics.lineHeight, metrics.ascent, "MMMMMMMM")
    surface.disableStyle(TextStyle.underlined)
    surface.text.drawRunPx(14f, 52, 56f, metrics.lineHeight, metrics.ascent, "MMMMMMMM")

    hasFullInkRow(image, 26) shouldBe true
    hasFullInkRow(image, 52) shouldBe false
  }

  private val shadowBlack  = Color.BLACK.getRGB & 0xffffff
  private val shadowInk    = new Color(200, 100, 50)
  private val shadowedBold = TextStyle(isBold = true, isShadowed = true)
  private val plainBold    = TextStyle(isBold = true)

  private def shadowSurface(image: FramePixels): RenderSurface =
    val surface = surfaceOver(image)
    surface.clearViewport(AwtColours.fromAwt(Color.BLACK))
    surface.setForegroundColor(AwtColours.fromAwt(shadowInk))
    surface.setBackgroundColor(AwtColours.fromAwt(Color.BLACK))
    surface

  private def shadowRendered(
    style: TextStyle,
    text: String = "MMMM",
    runWidthPx: Float = 56f,
    topPx: Int = 26
  ): FramePixels =
    val image   = freshImage()
    val surface = shadowSurface(image)
    surface.enableStyle(style)
    surface.text.drawRunPx(14f, topPx, runWidthPx, metrics.lineHeight, metrics.ascent, text)
    surface.disableStyle(style)
    image

  private def rgbBits(image: FramePixels, x: Int, y: Int): Int = image.rgbAt(x, y) & 0xffffff

  private def inkedAt(image: FramePixels): List[(Int, Int)] =
    (for y <- 0 until height; x <- 0 until width if rgbBits(image, x, y) != shadowBlack yield (x, y)).toList

  private def redOf(pixel: Int): Int = (pixel >> 16) & 0xff

  "A shadowed run" should "extend its ink one pixel down and to the right and not up or to the left" in {
    val plain    = inkedAt(shadowRendered(plainBold))
    val shadowed = inkedAt(shadowRendered(shadowedBold))

    shadowed.map(_._1).min shouldBe plain.map(_._1).min
    shadowed.map(_._2).min shouldBe plain.map(_._2).min
    shadowed.map(_._1).max shouldBe (plain.map(_._1).max + 1)
    shadowed.map(_._2).max shouldBe (plain.map(_._2).max + 1)
  }

  it should "only ever add light where the plain run left the background" in {
    val plain    = shadowRendered(plainBold)
    val shadowed = shadowRendered(shadowedBold)
    val changed =
      for y <- 0 until height; x <- 0 until width if rgbBits(plain, x, y) != rgbBits(shadowed, x, y) yield (x, y)

    changed should not be empty
    all(changed.map((x, y) => redOf(rgbBits(shadowed, x, y)) - redOf(rgbBits(plain, x, y)))) should be >= 0
  }

  // One letter: where a bold face's letters touch, as Windows' do, their shadows add up at the join.
  it should "paint the shadow at 40% of the foreground" in {
    val plain    = shadowRendered(plainBold, text = "M")
    val shadowed = shadowRendered(shadowedBold, text = "M")
    val shadowOnly =
      for
        y <- 0 until height
        x <- 0 until width
        if rgbBits(plain, x, y) == shadowBlack && rgbBits(shadowed, x, y) != shadowBlack
      yield redOf(rgbBits(shadowed, x, y))
    val full = (shadowInk.getRed * 0.4).round.toInt

    shadowOnly should not be empty
    shadowOnly.max should (be >= full - 12 and be <= full + 2)
  }

  it should "add nothing outside the run's own box, which is all a repaint of the run clears" in {
    val plain    = shadowRendered(plainBold, text = "MMMMMMMM")
    val shadowed = shadowRendered(shadowedBold, text = "MMMMMMMM")
    val outside =
      for y <- 0 until height; x <- 0 until width if !(x >= 14 && x < 70 && y >= 26 && y < 39) yield (x, y)

    all(outside.map((x, y) => rgbBits(shadowed, x, y) - rgbBits(plain, x, y))) shouldBe 0
  }

  it should "leave the runs after it unshadowed once the style is switched off" in {
    val image   = freshImage()
    val surface = shadowSurface(image)
    surface.enableStyle(shadowedBold)
    surface.text.drawRunPx(14f, 26, 56f, metrics.lineHeight, metrics.ascent, "MMMM")
    surface.disableStyle(shadowedBold)
    surface.enableStyle(plainBold)
    surface.text.drawRunPx(14f, 52, 56f, metrics.lineHeight, metrics.ascent, "MMMM")
    surface.disableStyle(plainBold)
    val alone = shadowRendered(plainBold, topPx = 52)

    for y <- 52 until 65; x <- 0 until width do rgbBits(image, x, y) shouldBe rgbBits(alone, x, y)
  }

  private def inkIn(image: FramePixels, left: Int, right: Int, top: Int, bottom: Int): Int =
    (for
      y <- top until bottom
      x <- left until right
      if image.rgbAt(x, y) != Color.BLACK.getRGB
    yield 1).size

  private def hasFullInkRow(image: FramePixels, top: Int): Boolean =
    ((top + metrics.ascent) until (top + metrics.lineHeight + 2)).exists { y =>
      (runLeftPx + 2 until runLeftPx + runWidthPx - 2).forall(x => image.rgbAt(x, y) != Color.BLACK.getRGB)
    }

class SkiaRunPaintSpec extends RunPaintBehaviour:
  override protected def frames: FrameBackend = SkiaFrames
