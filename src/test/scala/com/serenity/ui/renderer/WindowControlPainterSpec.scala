package com.serenity.ui.renderer

import java.util.concurrent.atomic.AtomicReference

import com.serenity.MockRenderSurface
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class WindowControlPainterSpec extends AnyFlatSpec with Matchers:

  private val cells   = CellMetrics(charWidth = 10, lineHeight = 20, ascent = 15)
  private val palette = WindowControlPalette.fromTheme(Theme.light)

  final private class RecordingSurface(pixels: Boolean) extends MockRenderSurface(100, 30):
    private val batches = new AtomicReference(List.empty[(IArray[Int], RenderColor)])
    private val fills   = new AtomicReference(List.empty[(Int, Int, Int, Int, RenderColor)])

    def strokes: List[(IArray[Int], RenderColor)]            = batches.get()
    def backgrounds: List[(Int, Int, Int, Int, RenderColor)] = fills.get()

    override def addressesPixels: Boolean = pixels

    override def fillPixelRects(rects: IArray[Int], color: RenderColor): Unit =
      val _ = batches.updateAndGet(_ :+ (rects -> color))

    override def fillPixelRect(xPx: Int, yPx: Int, widthPx: Int, heightPx: Int, color: RenderColor): Unit =
      val _ = fills.updateAndGet(_ :+ (xPx, yPx, widthPx, heightPx, color))

  private val row = TitleBarSurfaceComposition.forRow(
    TitleBarSurfaceComposition.Row(Nil, None, Nil, "", WindowControlLayout.forOs("Linux"), maximized = false),
    LayoutRect(0, 0, 100, 1)
  )

  "A drawn title bar's controls" should "each paint their icon in one batch, in the title's colour, where they sit" in {
    val surface = RecordingSurface(pixels = true)
    WindowControlPainter.paint(surface, row, palette, cells, _ => WindowControlState())
    val width = TitleBarSurfaceComposition.ControlCells * cells.charWidth
    surface.strokes.map(_._2) shouldBe List.fill(3)(palette.titleForeground)
    surface.strokes.map(_._1(0)).zip(List(88, 92, 96).map(_ * cells.charWidth)).foreach { (x, controlX) =>
      x should (be >= controlX and be < controlX + width)
    }
    surface.backgrounds shouldBe empty
  }

  they should "fill a control under the pointer with its hover colour, close in the error colour" in {
    val surface = RecordingSurface(pixels = true)
    WindowControlPainter.paint(
      surface,
      row,
      palette,
      cells,
      kind => WindowControlState(hovered = kind == WindowControlKind.Close)
    )
    surface.backgrounds shouldBe List((960, 0, 40, 20, palette.closeHoverBackground))
    surface.strokes.last._2 shouldBe palette.closeHoverForeground
  }

  they should "paint nothing on a surface of cells, which has no title bar of its own" in {
    val surface = RecordingSurface(pixels = false)
    WindowControlPainter.paint(surface, row, palette, cells, _ => WindowControlState())
    surface.strokes shouldBe empty
  }

  "The top row's renderer" should "paint a drawn title bar's controls with the rest of the row" in {
    val font    = com.serenity.testkit.TestFontSpecs.logical("Monospaced", 12)
    val metrics = com.serenity.testkit.TestMeasure.cellMetrics(font)
    val surface = RecordingSurface(pixels = true)
    val overlay = TextOverlayView(
      rect = LayoutRect(0, 0, 100, 1),
      borderCells = 0,
      surfaceId = Some(com.serenity.state.models.UiSurface.MenuBarSurfaceId),
      composition = Some(row)
    )
    val advances =
      MeasuredTextAdvances(MeasuredTextAdvances.DefaultCapacity, com.serenity.testkit.TestMeasure.layoutMemos())
    TextOverlayRenderer.render(
      surface,
      overlay,
      Theme.light,
      com.serenity.config.AppConfig.default,
      false,
      font,
      metrics,
      advances
    )
    surface.strokes.map(_._2) shouldBe List.fill(3)(palette.titleForeground)
  }
