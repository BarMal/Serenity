package com.serenity.ui.renderer

import com.serenity.MockRenderSurface
import com.serenity.config.ListRowShape
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.{ListRowParts, OverlayRow, OverlaySegment}
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A list row's title underlines the letters a search matched, in the accent colour: a measured rule under each run on
  * a surface that draws in pixels, the letters themselves redrawn underlined on a cell grid.
  */
class OverlayListRowMatchSpec extends AnyFlatSpec with Matchers:

  private val theme    = Theme.dark
  private val font     = TestFontSpecs.logical("Monospaced", 12f)
  private val metrics  = TestMeasure.cellMetrics(font)
  private val advances = TestMeasure.renderCaches().measuredAdvances
  private val RowY     = 2

  private def row(underlined: Vector[Int], selected: Boolean = false): OverlayRow =
    OverlayRow.list(
      ListRowParts(title = OverlaySegment("Save As"), titleMatches = underlined),
      ListRowShape.OneLine,
      selected
    )

  private def paint(surface: MockRenderSurface, painted: OverlayRow): Unit =
    OverlayRowPainter.renderRow(
      surface,
      x = 0,
      y = RowY,
      width = 40,
      row = painted,
      theme = theme,
      cursorVisible = false,
      defaultForeground = None,
      defaultBackground = None,
      font = font,
      cellMetrics = metrics,
      advances = advances,
      textInsetPx = 0.0,
      pixelHeight = Some(metrics.lineHeight)
    )

  private def rules(surface: MockRenderSurface, colour: RenderColorMatch): List[surface.FillPixelRectCall] =
    surface.fillPixelRectCalls.filter(call => colour(call.color) && call.heightPx <= 2)

  private type RenderColorMatch = com.serenity.ui.color.RenderColor => Boolean

  "A measured list row's matched title letters" should "be ruled in the accent colour, from where the run starts to where it ends" in {
    val surface = new MockRenderSurface(60, 6)
    paint(surface, row(Vector(5, 6)))

    val drawn = rules(surface, _ == theme.accent)
    drawn should have size 1
    val rule = drawn.head
    (rule.xPx + rule.translationXPx) shouldBe advances.advanceOf("Save ", font).toDouble +- 1.0
    rule.widthPx.toDouble shouldBe advances.advanceOf("As", font).toDouble +- 1.0
    rule.yPx should be >= (metrics.toPixelY(RowY) + metrics.ascent)
    rule.yPx should be < (metrics.toPixelY(RowY) + metrics.lineHeight)
  }

  it should "rule each run of matched letters once" in {
    val surface = new MockRenderSurface(60, 6)
    paint(surface, row(Vector(0, 1, 5, 6)))

    rules(surface, _ == theme.accent) should have size 2
  }

  it should "rule nothing when nothing matched" in {
    val surface = new MockRenderSurface(60, 6)
    paint(surface, row(Vector.empty))

    rules(surface, _ == theme.accent) shouldBe empty
  }

  "A selected row's matched letters" should "be ruled in a colour that stands out from the selection" in {
    val surface = new MockRenderSurface(60, 6)
    paint(surface, row(Vector(0, 1), selected = true))

    val drawn = rules(surface, colour => Theme.contrastRatio(colour, theme.selection.background) >= 3.0)
    drawn should have size 1
  }

  "A cell grid's matched letters" should "be redrawn underlined in the accent colour" in {
    val surface = new MockRenderSurface(40, 6, measuresText = false)
    paint(surface, row(Vector(5, 6)))

    val underlined = surface.styledPutStringCalls.filter(_.style.isUnderlined)
    underlined.map(_.s).mkString shouldBe "As"
    underlined.map(_.x).headOption shouldBe Some(5)
    surface.getFg(5, RowY) shouldBe theme.accent
    surface.getFg(0, RowY) should not be theme.accent
  }
