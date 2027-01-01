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

  private def ghostBox(width: Double): SurfacePaintBox =
    SurfacePaintBox(
      SurfacePaintKind.TextInput,
      LogicalPixelRect(0, 1, width, 1),
      text = Some("tog"),
      cursorOffset = Some(3),
      ghost = Some(QueryGhost.Rest("gle Line Numbers"))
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

  "On a cell grid, the rest" should "start a cell after each typed character, muted, the typed text left as it is" in {
    val surface = drawn(ghostBox(30), measuresText = false)

    surface.putStringCalls.filter(_.s.startsWith("gle")).map(_.x) shouldBe List(3)
    surface.putStringCalls.filter(_.s.startsWith("tog")).map(_.x) shouldBe List(0)
  }

  it should "be cut with an ellipsis at the box's edge" in {
    val shown = drawn(ghostBox(10), measuresText = false).putStringCalls.map(_.s).filter(_.startsWith("gle"))

    shown shouldBe List("gle Li" + ListRowLayout.Ellipsis)
  }

  it should "show one ellipsis, not two, when it cuts a label that ends in its own" in {
    val ownDots = ghostBox(10).copy(ghost = Some(QueryGhost.Rest(" DOCX...")))
    val shown   = drawn(ownDots, measuresText = false).putStringCalls.map(_.s).filter(_.contains("DOCX"))

    shown shouldBe List(" DOCX" + ListRowLayout.Ellipsis)
  }

  "On a surface that measures text, the rest" should "start where the typed text's measured width ends, muted" in {
    val runs  = drawn(ghostBox(30), measuresText = true).drawRunPxCalls
    val typed = runs.find(_.s == "tog").getOrElse(fail("no typed run"))
    val rest  = runs.find(_.s.startsWith("gle")).getOrElse(fail("no completion run"))

    rest.xPx.toDouble shouldBe (typed.xPx + advances.advanceOf("tog", font)).toDouble +- 0.5
    rest.foreground shouldBe Theme.dark.muted
  }
