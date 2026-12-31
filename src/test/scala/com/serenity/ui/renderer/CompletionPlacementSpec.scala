package com.serenity.ui.renderer

import com.serenity.MockRenderSurface
import com.serenity.config.AppConfig
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** An inline completion's rest is drawn where the typed text it follows ends -- measured in the face it is drawn in on
  * a surface that measures text, a cell per character on one that does not -- and cut with an ellipsis at its box's
  * edge.
  */
class CompletionPlacementSpec extends AnyFlatSpec with Matchers:

  private val font     = TestFontSpecs.logical("Monospaced", 12f)
  private val metrics  = TestMeasure.cellMetrics(font)
  private val advances = TestMeasure.renderCaches().measuredAdvances
  private val insetPx  = SurfaceTextInset.px(AppConfig.default)

  private def ghostBox(width: Double): SurfacePaintBox =
    SurfacePaintBox(
      SurfacePaintKind.Text,
      LogicalPixelRect(0, 1, width, 1),
      text = Some("gle Line Numbers"),
      tone = OverlayTone.Muted,
      ghostAfter = Some("tog")
    )

  private def drawn(box: SurfacePaintBox, measuresText: Boolean): MockRenderSurface =
    val surface = new MockRenderSurface(40, 4, measuresText = measuresText)
    val bounds  = LogicalPixelRect(0, 0, 40, 4)
    TextOverlayRenderer.render(
      surface,
      TextOverlayView(
        LayoutRect(0, 0, 40, 4),
        borderCells = 0,
        composition = Some(ResolvedSurfaceComposition(bounds, SurfaceIntrinsicSize(40, 4), List(box), Nil, Nil))
      ),
      Theme.dark,
      AppConfig.default,
      cursorVisible = false,
      font,
      metrics,
      advances
    )
    surface

  "On a cell grid, the rest" should "start a cell after each typed character" in {
    drawn(ghostBox(30), measuresText = false).putStringCalls.filter(_.s.contains("gle")).map(_.x) shouldBe List(3)
  }

  it should "be cut with an ellipsis at the box's edge" in {
    val shown = drawn(ghostBox(10), measuresText = false).putStringCalls.map(_.s).filter(_.startsWith("gle"))

    shown shouldBe List("gle Li" + ListRowLayout.Ellipsis)
  }

  "On a surface that measures text, the rest" should "start where the typed text's measured width ends" in {
    val surface = drawn(ghostBox(30), measuresText = true)

    surface.putStringCalls.filter(_.s.startsWith("gle")).map(_.x) shouldBe List(0)
    surface.pixelTranslationCalls.map(_.xPx) should contain(insetPx + advances.advanceOf("tog", font).toDouble)
  }
