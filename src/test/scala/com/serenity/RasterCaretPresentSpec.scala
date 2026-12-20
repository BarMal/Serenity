package com.serenity

import java.awt.Transparency
import java.awt.image.BufferedImage

import com.serenity.state.models.CaretStyle
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.PixelRect
import com.serenity.ui.renderer.CaretPaint
import com.serenity.ui.skia.{SkiaCaretInk, SkiaCaretTiles}
import com.serenity.ui.terminal.SwingWindow
import org.jetbrains.skia.{Bitmap, Surface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A window that presents frames as images (the Skia raster backend) shows the carets Skia draws, the same pixels the
  * GPU layer shows, laid over the frame; a blink shows a caret it has already drawn.
  */
class RasterCaretPresentSpec extends AnyFlatSpec with Matchers:

  private val panelPx = 60
  private val body    = PixelRect(20, 10, 2, 20)
  private val black   = 0xff000000

  private val carets: List[(String, CaretPaint)] =
    ("plain", CaretPaint(body, RenderColor.White)) ::
      ("translucent", CaretPaint(body, RenderColor.fromRgba(255, 255, 255, 128))) ::
      List(
        "italic"        -> CaretStyle(italic = true),
        "bold"          -> CaretStyle(bold = true),
        "underline"     -> CaretStyle(underline = true),
        "strikethrough" -> CaretStyle(strikethrough = true),
        "shadow"        -> CaretStyle(shadow = true),
        "italic shadow" -> CaretStyle(italic = true, shadow = true)
      ).map((name, style) => name -> CaretPaint.styled(body, RenderColor.White, style))

  /** What the window shows: a black frame of the device size, presented on a panel of `panelPx` logical pixels. */
  private def presented(shown: List[CaretPaint], scale: Int, tiles: SkiaCaretTiles = SkiaCaretTiles()): Array[Int] =
    val devicePx = panelPx * scale
    val base     = new BufferedImage(devicePx, devicePx, BufferedImage.TYPE_INT_RGB)
    val screen   = new BufferedImage(devicePx, devicePx, BufferedImage.TYPE_INT_RGB)
    val g        = screen.createGraphics()
    try
      g.scale(scale.toDouble, scale.toDouble)
      g.setClip(0, 0, panelPx, panelPx)
      SwingWindow.paintPresentedFrame(g, Some(base), shown, panelPx, panelPx, tiles)
    finally g.dispose()
    screen.getRGB(0, 0, devicePx, devicePx, null, 0, devicePx).map(_ | black)

  /** What the GPU layer shows: Skia's caret ink over the same black frame. */
  private def layer(shown: List[CaretPaint], scale: Int): Array[Int] =
    val devicePx = panelPx * scale
    val surface  = Surface.Companion.makeRasterN32Premul(devicePx, devicePx)
    try
      surface.getCanvas.clear(black)
      SkiaCaretInk.draw(surface.getCanvas, shown, scale.toFloat)
      val bitmap = Bitmap.Companion.makeFromImage(surface.makeImageSnapshot())
      Array.tabulate(devicePx * devicePx)(index => bitmap.getColor(index % devicePx, index / devicePx) | black)
    finally surface.close()

  for
    (name, caret) <- carets
    scale         <- List(1, 2)
  do
    s"A presented $name caret at scale $scale" should "show the pixels Skia draws on the GPU layer" in {
      presented(List(caret), scale) shouldBe layer(List(caret), scale)
    }

  "Presented carets" should "each show as Skia draws it, two at once" in {
    val two = List(
      CaretPaint(body, RenderColor.White),
      CaretPaint.styled(PixelRect(40, 30, 2, 20), RenderColor.fromRgba(255, 0, 0), CaretStyle(italic = true))
    )
    presented(two, 1) shouldBe layer(two, 1)
  }

  it should "draw a caret once and show the same drawing on every blink, wherever the caret moves" in {
    val tiles = SkiaCaretTiles()
    val caret = CaretPaint.styled(body, RenderColor.White, CaretStyle(italic = true))
    val moved = CaretPaint.styled(PixelRect(30, 20, 2, 20), RenderColor.White, CaretStyle(italic = true))
    presented(List(caret), 1, tiles)
    presented(List(caret), 1, tiles)
    presented(List(moved), 1, tiles)
    tiles.drawn shouldBe 1
  }

  it should "draw a caret again when it looks different" in {
    val tiles = SkiaCaretTiles()
    presented(List(CaretPaint(body, RenderColor.White)), 1, tiles)
    presented(List(CaretPaint(body, RenderColor.fromRgba(255, 0, 0))), 1, tiles)
    presented(List(CaretPaint.styled(body, RenderColor.White, CaretStyle(bold = true))), 1, tiles)
    tiles.drawn shouldBe 3
  }

  it should "keep a bounded number of drawings, however many carets were shown" in {
    val tiles = SkiaCaretTiles()
    (1 to 100).foreach(height =>
      presented(List(CaretPaint(PixelRect(5, 5, 2, height % 50 + 1), RenderColor.White)), 1, tiles)
    )
    tiles.kept should be <= SkiaCaretTiles.Kept
  }

  it should "keep a caret Skia fills edge to edge opaque, so laying it over the frame is a copy, not a blend" in {
    val tiles = SkiaCaretTiles()
    tiles.tileFor(CaretPaint(body, RenderColor.White), 1, 1).image.getTransparency shouldBe Transparency.OPAQUE
    tiles.tileFor(CaretPaint(body, RenderColor.White), 2, 2).image.getTransparency shouldBe Transparency.OPAQUE
    tiles.tileFor(CaretPaint(body, RenderColor.fromRgba(255, 255, 255, 128)), 1, 1).image.getTransparency should not be
      Transparency.OPAQUE
    tiles
      .tileFor(CaretPaint.styled(body, RenderColor.White, CaretStyle(italic = true)), 1, 1)
      .image
      .getTransparency should not be Transparency.OPAQUE
  }

end RasterCaretPresentSpec
