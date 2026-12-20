package com.serenity

import java.awt.image.BufferedImage
import java.awt.{Dimension, Font}
import javax.swing.JPanel

import com.serenity.state.models.CaretStyle
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.PixelRect
import com.serenity.ui.renderer.{CaretGeometry, CaretPaint, CaretRecordingSurface}
import com.serenity.ui.skia.{SkiaCaretCanvases, SkiaCaretInk}
import com.serenity.ui.terminal.{SwingCanvasGeometry, SwingWindow}
import org.jetbrains.skia.{Bitmap, Surface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A styled caret is drawn as the same shapes on the raster window and the GPU layer, a plain one exactly as before,
  * and what a caret covers is what a repaint of its rect covers.
  */
class CaretStylePaintSpec extends AnyFlatSpec with Matchers:

  private val body   = PixelRect(20, 10, 2, 20)
  private val edgePx = 60
  private val black  = 0xff000000
  private val white  = 0xffffffff
  private val italic = CaretStyle(italic = true)

  private val styles =
    List(
      italic,
      CaretStyle(bold = true),
      CaretStyle(underline = true),
      CaretStyle(strikethrough = true),
      CaretStyle(shadow = true),
      CaretStyle(italic = true, shadow = true)
    )

  private val font    = Font(Font.MONOSPACED, Font.PLAIN, 10)
  private val metrics = TestMeasure.cellMetrics(font)

  private def presented(carets: List[CaretPaint]): Int => Int => Int =
    val base   = new BufferedImage(edgePx, edgePx, BufferedImage.TYPE_INT_RGB)
    val target = new BufferedImage(edgePx, edgePx, BufferedImage.TYPE_INT_RGB)
    val g      = target.createGraphics()
    try
      g.setClip(0, 0, edgePx, edgePx)
      SwingWindow.paintPresentedFrame(g, Some(base), carets, edgePx, edgePx)
    finally g.dispose()
    x => y => target.getRGB(x, y) | black

  private def skia(carets: List[CaretPaint], scale: Float = 1f): Int => Int => Int =
    val surface = Surface.Companion.makeRasterN32Premul(edgePx, edgePx)
    surface.getCanvas.clear(black)
    SkiaCaretInk.draw(surface.getCanvas, carets, scale)
    val bitmap = Bitmap.Companion.makeFromImage(surface.makeImageSnapshot())
    x => y => bitmap.getColor(x, y) | black

  private val backends: List[(String, List[CaretPaint] => Int => Int => Int)] =
    List("The raster window" -> (presented(_)), "Skia" -> (skia(_)))

  backends.foreach { (name, paint) =>
    s"$name" should "paint a plain caret as its rect, byte for byte" in {
      val pixel = paint(List(CaretPaint(body, RenderColor.White)))
      for x <- 0 until edgePx; y <- 0 until edgePx do
        pixel(x)(y) shouldBe (if body.contains(x, y) then white else black)
    }

    it should "slant an italic caret to the right at the top, about its base" in {
      val pixel = paint(List(CaretPaint.styled(body, RenderColor.White, italic)))
      pixel(21)(28) shouldBe white
      pixel(24)(12) shouldBe white
      pixel(20)(12) shouldBe black
      pixel(26)(28) shouldBe black
    }

    it should "thicken a bold caret" in {
      val pixel = paint(List(CaretPaint.styled(body, RenderColor.White, CaretStyle(bold = true))))
      pixel(23)(20) shouldBe white
      pixel(24)(20) shouldBe black
    }

    it should "rule under an underlined caret and through a struck-through one" in {
      val under  = paint(List(CaretPaint.styled(body, RenderColor.White, CaretStyle(underline = true))))
      val struck = paint(List(CaretPaint.styled(body, RenderColor.White, CaretStyle(strikethrough = true))))
      under(16)(29) shouldBe white
      under(16)(20) shouldBe black
      struck(16)(19) shouldBe white
      struck(16)(29) shouldBe black
    }

    it should "paint a shadowed caret's shadow one pixel down and to the right at 40%, under the caret" in {
      val pixel               = paint(List(CaretPaint.styled(body, RenderColor.White, CaretStyle(shadow = true))))
      def red(argb: Int): Int = (argb >> 16) & 0xff

      pixel(21)(20) shouldBe white
      pixel(20)(10) shouldBe white
      red(pixel(22)(20)) should (be >= 99 and be <= 105)
      red(pixel(21)(30)) should (be >= 99 and be <= 105)
      pixel(20)(30) shouldBe black
      pixel(23)(20) shouldBe black
      pixel(22)(10) shouldBe black
    }

    it should "paint a shadowed slanted caret's shadow along the slant" in {
      val plain   = paint(List(CaretPaint.styled(body, RenderColor.White, italic)))
      val shadowy = paint(List(CaretPaint.styled(body, RenderColor.White, CaretStyle(italic = true, shadow = true))))
      def red(argb: Int): Int = (argb >> 16) & 0xff

      shadowy(24)(12) shouldBe white
      plain(26)(12) shouldBe black
      red(shadowy(26)(12)) should (be >= 20 and be <= 105)
    }

    it should "paint nothing outside the bounds a styled caret reports" in
      styles.foreach { style =>
        val caret  = CaretPaint.styled(body, RenderColor.White, style)
        val pixel  = paint(List(caret))
        val bounds = caret.rect
        for x <- 0 until edgePx; y <- 0 until edgePx if !bounds.contains(x, y) do pixel(x)(y) shouldBe black
      }
  }

  "CaretPaint" should "report the bounds of a styled caret as its rect, so a repaint of it covers every pixel" in {
    CaretPaint.styled(body, RenderColor.White, italic).rect shouldBe CaretGeometry.bounds(body, italic)
    CaretPaint.styled(body, RenderColor.White, CaretStyle(shadow = true)).rect shouldBe
      CaretGeometry.bounds(body, CaretStyle(shadow = true))
    CaretPaint.styled(body, RenderColor.White, CaretStyle.Plain) shouldBe CaretPaint(body, RenderColor.White)
  }

  "Skia" should "scale a styled caret with the layer's content scale" in {
    val pixel = skia(List(CaretPaint.styled(PixelRect(10, 5, 2, 10), RenderColor.White, CaretStyle(bold = true))), 2f)
    pixel(20)(20) shouldBe white
    pixel(27)(20) shouldBe white
    pixel(28)(20) shouldBe black
  }

  "CaretRecordingSurface" should "record the style of a caret fill beside its placed rect" in {
    val canvas = JPanel()
    canvas.setSize(Dimension(400, 300))
    val surface = CaretRecordingSurface.forGeometry(
      new SkiaCaretCanvases,
      metrics,
      AwtFonts.spec(font),
      SwingCanvasGeometry.of(canvas)
    )
    surface.pixels.fillCaret(10, 20, 2, 14, RenderColor.White, italic)
    surface.pixels.fillPixelRect(50, 60, 2, 14, RenderColor.White)

    surface.recordedFills shouldBe List(
      CaretRecordingSurface.CaretFill(PixelRect(10, 20, 2, 14), RenderColor.White, italic),
      CaretRecordingSurface.CaretFill(PixelRect(50, 60, 2, 14), RenderColor.White)
    )
  }
end CaretStylePaintSpec
