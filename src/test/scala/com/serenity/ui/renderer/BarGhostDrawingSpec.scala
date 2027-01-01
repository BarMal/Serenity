package com.serenity.ui.renderer

import com.serenity.MockRenderSurface
import com.serenity.config.AppConfig
import com.serenity.state.models.{AppState, ListChoice, ListPicker, ListPickerSearch, Modal, PickerSource}
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.Theme
import com.serenity.ui.widget.{Loadable, TextField}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the bar shows after its query when the query did not start the label: a muted arrow, then the label in the
  * row's own colour, cut with one ellipsis at the box's edge -- on the typed text's baseline, as clear of the caret as
  * the label is of the arrow.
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
    drawnAll(List(box), measuresText)

  private def drawnAll(boxes: List[SurfacePaintBox], measuresText: Boolean): MockRenderSurface =
    val surface = new MockRenderSurface(60, 4, measuresText = measuresText)
    val bounds  = LogicalPixelRect(0, 0, 60, 4)
    TextOverlayRenderer.render(
      surface,
      TextOverlayView(
        LayoutRect(0, 0, 60, 4),
        borderCells = 0,
        composition = Some(ResolvedSurfaceComposition(bounds, SurfaceIntrinsicSize(60, 4), boxes, Nil, Nil))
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

  private def typedEndPx(runs: List[MockRenderSurface#DrawRunPxCall], typed: String): Double =
    runs.find(_.s == typed).map(run => run.xPx + advances.advanceOf(typed, font).toDouble).getOrElse(fail("no typed run"))

  "What follows the caret" should "sit on the typed text's baseline" in {
    for ghost <- List(QueryGhost.Rest(" Numbers"), elsewhere) do
      val runs  = drawn(queryBox(50, ghost), measuresText = true).drawRunPxCalls.toList
      val typed = runs.find(_.s == "line").getOrElse(fail("no typed run"))

      runs.filter(_.s != "line").map(run => (run.yPx, run.ascentPx)).distinct shouldBe List((typed.yPx, typed.ascentPx))
  }

  it should "leave the caret as much room before the arrow as the arrow leaves before the label" in {
    val runs    = drawn(queryBox(50, elsewhere), measuresText = true).drawRunPxCalls.toList
    val arrow   = runs.find(_.s.contains("→")).getOrElse(fail("no arrow"))
    val label   = runs.find(_.s == "Toggle Line Numbers").getOrElse(fail("no label"))
    val caretPx = math.max(2, math.round(metrics.charWidth * 0.12f)).toDouble
    val glyphAt = arrow.xPx + advances.advanceOf(arrow.s.takeWhile(_ != '→'), font)
    val glyphTo = glyphAt + advances.advanceOf("→", font)

    (glyphAt - typedEndPx(runs, "line") - caretPx) shouldBe (label.xPx - glyphTo).toDouble +- 0.5
  }

  "The bar's result count" should "sit on the query's baseline" in {
    def command(name: String) =
      com.serenity.command.Command.typed(
        name,
        name,
        com.serenity.command.CommandIntent.Session(
          com.serenity.command.SessionIntent.OpenNamedSession(com.serenity.session.SessionId(name))
        )
      )
    val choices = Vector("Toggle Line Numbers", "Go to Line").map(label => ListChoice(label, None, command(label)))
    val open = ListPicker(
      "Commands",
      Loadable.Loading(),
      query = Some(TextField.of("line")),
      source = Some(PickerSource.Fixed(choices)),
      inlineCompletion = true,
      bar = true,
      countResults = true
    )
    val picker = ListPickerSearch.refreshed(open, AppState.initial)
    val boxes = ModalSurfaceComposition
      .forModal(Modal.ListPicker(picker), LayoutRect(0, 0, 60, 4), 1)
      .getOrElse(fail("expected a composition"))
      .paintBoxes
    val runs  = drawnAll(boxes, measuresText = true).drawRunPxCalls.toList
    val typed = runs.find(_.s == "line").getOrElse(fail("no typed run"))
    val count = runs.find(_.s.contains("results")).getOrElse(fail("no count run"))

    (count.yPx + count.ascentPx) shouldBe (typed.yPx + typed.ascentPx)
  }
