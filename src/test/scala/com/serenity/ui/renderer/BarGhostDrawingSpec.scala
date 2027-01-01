package com.serenity.ui.renderer

import com.serenity.MockRenderSurface
import com.serenity.config.AppConfig
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the bar shows after its query when the query did not start the label: a muted arrow, then the label in the
  * row's own colour; or, with nothing matched, a muted notice. Either is cut with one ellipsis at the box's edge.
  */
class BarGhostDrawingSpec extends AnyFlatSpec with Matchers:

  private val font     = TestFontSpecs.logical("Monospaced", 12f)
  private val metrics  = TestMeasure.cellMetrics(font)
  private val advances = TestMeasure.renderCaches().measuredAdvances

  private def queryBox(width: Double, ghost: QueryGhost): SurfacePaintBox =
    SurfacePaintBox(
      SurfacePaintKind.TextInput,
      LogicalPixelRect(0, 1, width, 1),
      text = Some("line"),
      cursorOffset = Some(4),
      ghost = Some(ghost)
    )

  private def drawn(box: SurfacePaintBox, measuresText: Boolean): MockRenderSurface =
    val surface = new MockRenderSurface(60, 4, measuresText = measuresText)
    val bounds  = LogicalPixelRect(0, 0, 60, 4)
    TextOverlayRenderer.render(
      surface,
      TextOverlayView(
        LayoutRect(0, 0, 60, 4),
        borderCells = 0,
        composition = Some(ResolvedSurfaceComposition(bounds, SurfaceIntrinsicSize(60, 4), List(box), Nil, Nil))
      ),
      Theme.dark,
      AppConfig.default,
      cursorVisible = false,
      font,
      metrics,
      advances
    )
    surface

  private val elsewhere = QueryGhost.Elsewhere("Toggle Line Numbers")

  "On a surface that measures text, a match elsewhere" should "draw a muted arrow, then the label in the row's colour" in {
    val runs  = drawn(queryBox(50, elsewhere), measuresText = true).drawRunPxCalls
    val typed = runs.find(_.s == "line").getOrElse(fail("no typed run"))
    val arrow = runs.find(_.s.contains("→")).getOrElse(fail("no arrow"))
    val label = runs.find(_.s == "Toggle Line Numbers").getOrElse(fail("no label"))

    arrow.xPx.toDouble shouldBe (typed.xPx + advances.advanceOf("line", font)).toDouble +- 0.5
    arrow.foreground shouldBe Theme.dark.muted
    label.foreground shouldBe typed.foreground
    label.xPx.toDouble shouldBe (arrow.xPx + advances.advanceOf(arrow.s, font)).toDouble +- 0.5
  }

  it should "cut the label with one ellipsis at the box's edge" in {
    val runs = drawn(queryBox(14, elsewhere), measuresText = true).drawRunPxCalls

    runs.find(_.s.startsWith("Toggle")).map(_.s.endsWith(ListRowLayout.Ellipsis)) shouldBe Some(true)
  }

  "On a cell grid, a match elsewhere" should "start a cell after the typed text, the arrow muted and the label not" in {
    val surface = drawn(queryBox(50, elsewhere), measuresText = false)
    val calls   = surface.putStringCalls
    val arrow   = calls.find(_.s.contains("→")).getOrElse(fail("no arrow"))
    val label   = calls.find(_.s == "Toggle Line Numbers").getOrElse(fail("no label"))
    val arrowAt = arrow.x + arrow.s.indexOf('→')

    arrow.x shouldBe 4
    label.x shouldBe 4 + arrow.s.length
    surface.getFg(arrowAt, arrow.y) shouldBe Theme.dark.muted
    surface.getFg(label.x, label.y) shouldBe surface.getFg(0, label.y)
  }

  "No matches" should "be drawn muted after the typed text" in {
    val runs   = drawn(queryBox(50, QueryGhost.Notice("No matches")), measuresText = true).drawRunPxCalls
    val notice = runs.find(_.s.contains("No matches")).getOrElse(fail("no notice"))

    notice.foreground shouldBe Theme.dark.muted
  }
