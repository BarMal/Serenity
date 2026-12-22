package com.serenity.ui.renderer

import com.serenity.MockRenderSurface
import com.serenity.config.AppConfig
import com.serenity.state.models.{CompositionClause, FieldPreedit, SurfaceId}
import com.serenity.testkit.{TestFonts, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The pre-edit in a field looks as it does in the document (#2349): underlined, the clause being converted on the
  * selection background, with the caret at its end.
  */
class FieldPreeditPaintingSpec extends AnyFlatSpec with Matchers:

  private val font     = TestFonts.monospaced(14f)
  private val metrics  = TestMeasure.cellMetrics(font)
  private val advances = MeasuredTextAdvances(MeasuredTextAdvances.DefaultCapacity, TestMeasure.layoutMemos())
  private val theme    = Theme.light

  private def painted(row: OverlayRow, preedit: FieldPreedit, layout: SurfacePaintLayout, width: Int = 60) =
    val surface = new MockRenderSurface(width, 1)
    val rect    = LogicalPixelRect(0, 0, width, 1)
    val box = SurfacePaintBox(
      SurfacePaintKind.TextInput,
      rect,
      text = Some(row.plainText),
      selected = row.selected,
      cursorOffset = row.cursorColumn,
      segments = row.segments,
      layout = layout
    )
    val composition = PreeditInFields.shownIn(
      ResolvedSurfaceComposition(rect, SurfaceIntrinsicSize(width, 1), List(box), Nil, Nil),
      preedit
    )
    TextOverlayRenderer.render(
      surface,
      TextOverlayView(LayoutRect(0, 0, width, 1), borderCells = 0, composition = Some(composition)),
      theme,
      AppConfig.default,
      cursorVisible = true,
      font,
      metrics,
      advances
    )
    surface

  private def underlined(surface: MockRenderSurface): List[(String, Float, RenderColor)] =
    surface.drawRunPxCalls.filter(_.activeStyle.isUnderlined).map(call => (call.s, call.xPx, call.background))

  private def preedit(text: String, clauses: List[CompositionClause] = Nil): FieldPreedit =
    FieldPreedit(SurfaceId("field"), text, clauses, None)

  private def widthOf(text: String): Float = advances.advanceOf(text, font)

  "A pre-edit in a plain field" should "be underlined where it was put in" in {
    val surface = painted(OverlayRow("abcd", cursorColumn = Some(2)), preedit("xy"), SurfacePaintLayout.Plain)
    underlined(surface).map((text, x, _) => (text, x)) shouldBe List(("xy", widthOf("ab")))
  }

  it should "show the clause being converted on the selection background" in {
    val clauses = List(CompositionClause(0, 1, selected = false), CompositionClause(1, 2, selected = true))
    val surface =
      painted(OverlayRow("abcd", cursorColumn = Some(2)), preedit("xy", clauses), SurfacePaintLayout.Plain)
    val runs = underlined(surface)
    runs.map(_._1) shouldBe List("x", "y")
    runs.last._3 shouldBe theme.selection.background
    runs.head._3 should not be theme.selection.background
  }

  it should "stay under the text when the field has scrolled to its caret" in {
    val long = "a" * 30
    val surface =
      painted(OverlayRow(long, cursorColumn = Some(30)), preedit("xy"), SurfacePaintLayout.Plain, width = 10)
    underlined(surface).map((text, x, _) => (text, x)) shouldBe List(("xy", widthOf("a" * 8)))
  }

  "A pre-edit in a labelled field" should "be underlined after the label" in {
    val row =
      OverlayRow("Find ab", cursorColumn = Some(7), segments = List(OverlaySegment("Find"), OverlaySegment("ab")))
    val surface = painted(row, preedit("xy"), SurfacePaintLayout.Split)
    underlined(surface).map((text, x, _) => (text, x)) shouldBe
      List(("xy", metrics.toPixelX(5).toFloat + widthOf("ab")))
  }

  it should "keep the weight of a highlighted row, so it covers the text it is drawn over" in {
    val row = OverlayRow(
      "Find ab",
      selected = true,
      cursorColumn = Some(7),
      segments = List(OverlaySegment("Find"), OverlaySegment("ab"))
    )
    val shown = painted(row, preedit("xy"), SurfacePaintLayout.Split).drawRunPxCalls.filter(_.activeStyle.isUnderlined)
    shown.map(_.activeStyle) shouldBe List(theme.focusStyle.copy(isUnderlined = true))
  }

  it should "be drawn once, with what follows it, where the caret is measured to be" in {
    val segments = List(OverlaySegment("Find"), OverlaySegment("ab"))
    val surface =
      painted(
        OverlayRow("Find ab", cursorColumn = Some(6), segments = segments),
        preedit("かな"),
        SurfacePaintLayout.Split
      )
    surface.putStringCalls.exists(_.s.exists("かな".contains(_))) shouldBe false
    surface.drawRunPxCalls.map(call => (call.s, call.xPx)).takeRight(2) shouldBe
      List("かな" -> (metrics.toPixelX(5) + widthOf("a")), "b" -> (metrics.toPixelX(5) + widthOf("aかな")))
  }

  "A pre-edit in a setting's value" should "be underlined in the value's own column" in {
    def setting(default: List[OverlaySegment]) =
      val plain = ("Size: points 12" :: default.map(_.text)).mkString(" ")
      OverlayRow(
        plain,
        cursorColumn = Some(15),
        segments =
          List(OverlaySegment("Size"), OverlaySegment("points"), OverlaySegment("12", selected = true)) ++ default
      )
    val without              = painted(setting(Nil), preedit("xy"), SurfacePaintLayout.Columns)
    val (label, hint, value) = OverlayColumnRowRenderer.threeColumnWidths(60)
    underlined(without).map((text, x, _) => (text, x)) shouldBe
      List(("xy", metrics.toPixelX(label + hint + 2 + value - 4).toFloat + widthOf("12")))

    val withDefault = painted(setting(List(OverlaySegment("(default: 14)"))), preedit("xy"), SurfacePaintLayout.Columns)
    val (first, second, _, _) = OverlayColumnRowRenderer.fourColumnWidths(60)
    underlined(withDefault).map((text, x, _) => (text, x)) shouldBe
      List(("xy", metrics.toPixelX(first + second + 2).toFloat + widthOf("12")))
  }
