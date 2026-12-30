package com.serenity.ui.renderer

import com.serenity.MockRenderSurface
import com.serenity.config.AppConfig
import com.serenity.config.AppConfigOps.withPanelTitleStyle
import com.serenity.config.PanelTitleStyle
import com.serenity.state.models.{PanelId, PanelRegistry, SurfaceContent}
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.{TextStyle, Theme}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PanelTitleStyleSpec extends AnyFlatSpec with Matchers:

  private val font        = TestFontSpecs.logical("SansSerif", 13f)
  private val cellMetrics = TestMeasure.cellMetrics(TestFontSpecs.logical("Monospaced", 13f))
  private val rect        = LayoutRect(2, 2, 20, 6)

  private val measure = PinnedPanelRenderer.PanelTextMeasure(
    font,
    MeasuredTextAdvances(MeasuredTextAdvances.DefaultCapacity, TestMeasure.layoutMemos())
  )

  private def drawn(
    title: String,
    style: PanelTitleStyle = AppConfig.default.interfaceConfig.panelTitleStyle,
    measured: Boolean = true
  ): MockRenderSurface =
    val surface = new MockRenderSurface(40, 12, measuresText = measured)
    PinnedPanelRenderer.render(
      surface,
      TextPanelView(rect = rect, title = title, rows = List(TextPanelRow("Chapter one"))),
      Theme.dark,
      AppConfig.default.withPanelTitleStyle(style),
      cellMetrics,
      measure = Option.when(measured)(measure)
    )
    surface

  private def run(surface: MockRenderSurface, startsWith: String): surface.DrawRunPxCall =
    surface.drawRunPxCalls.find(_.s.startsWith(startsWith)).getOrElse(fail(s"nothing drawn starting '$startsWith'"))

  "A docked panel's title" should "be bold by default and leave its rows plain" in {
    val surface = drawn("Outline")

    run(surface, "Outline").activeStyle shouldBe TextStyle.bold
    run(surface, "Chapter").activeStyle shouldBe TextStyle.normal
  }

  it should "be plain when that is chosen" in {
    run(drawn("Outline", PanelTitleStyle.Plain), "Outline").activeStyle shouldBe TextStyle.normal
  }

  it should "end in an ellipsis inside the panel when it does not fit" in
    PanelTitleStyle.values.foreach { style =>
      val title = run(drawn("Preview: " + "a very long name " * 4, style), "Preview")

      withClue(s"$style: ") {
        title.s should endWith("…")
        title.xPx + title.bgWidthPx should be <= cellMetrics.toPixelX(rect.right).toFloat
      }
    }

  it should "end in an ellipsis on a cell grid too" in {
    val surface = drawn("Preview: " + "a very long name " * 4, measured = false)
    val edge    = (rect.x until rect.right).map(surface.getChar(_, rect.y)).mkString

    edge should include("Preview")
    edge.trim should endWith("…")
  }

  it should "be shown whole when it fits" in {
    run(drawn("Project Output"), "Project").s shouldBe "Project Output"
  }

  "Each panel" should "be titled as the command that opens it names it" in {
    val contents = Map(
      PanelId.Outline       -> SurfaceContent.Outline(Nil),
      PanelId.Comments      -> SurfaceContent.Comments(Nil),
      PanelId.Diagnostics   -> SurfaceContent.Diagnostics(Nil),
      PanelId.ProjectOutput -> SurfaceContent.Terminal("done", 0)
    )

    contents.foreach { (id, content) =>
      SurfaceContentResolver.resolve(content, rect, SurfaceRenderMode.Pinned).title shouldBe
        Some(PanelRegistry.registrationFor(id).label)
    }
  }
