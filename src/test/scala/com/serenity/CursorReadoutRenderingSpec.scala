package com.serenity

import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.{Layout, ViewportSize}
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R1b: the readout is painted, muted, after the end of the caret's line -- on the terminal's cell grid and on a
  * measuring surface alike -- and not at all while it is off or something else is open at the cursor.
  */
class CursorReadoutRenderingSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val monoFont     = TestFontSpecs.logical("Monospaced", 12f)
  private val propFont     = TestFontSpecs.logical("SansSerif", 12f)
  private val monoMetrics  = TestMeasure.cellMetrics(monoFont)
  private val viewportSize = ViewportSize(80, 24)
  private val bufferId     = BufferId(1)
  private val caret        = CursorPosition(1, 0)

  private def stateWith(enabled: Boolean = true, peek: Boolean = false): AppState =
    val paneId = PaneId(0)
    val base   = Buffer.fromString(bufferId, "# Arrival\none two\n")
    val buffer = base.copy(
      document = base.document.copy(language = Some(LanguageId.Markdown)),
      editing = EditingState(List(caret))
    )
    val initial = AppState.initial
    val laidOut = initial.copy(
      persisted = initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId),
        theme = Theme.light,
        config = initial.persisted.config.withReadoutEnabled(enabled)
      )
    )
    val anchor  = ReadoutAnchor(bufferId, buffer.document.contentVersion, caret, None)
    val readout = CursorReadout(anchor, ReadoutItem.Enclosing("Arrival"), 0)
    val surfaces =
      if peek then
        List(
          UiSurface(
            SurfaceId("peek"),
            SurfaceContent.QuickInfo("x"),
            SurfacePresentation.Floating(Some(caret), SurfacePlacement.AboveCursor)
          )
        )
      else Nil
    laidOut.copy(runtime = laidOut.runtime.copy(cursorReadout = Some(readout), uiSurfaces = surfaces))

  private def render(state: AppState, surface: MockRenderSurface): MockRenderSurface =
    RendererEntryPoints.render(
      state,
      cursorVisible = false,
      surface,
      viewportSize,
      monoFont,
      propFont,
      monoMetrics,
      None,
      TestMeasure.renderCaches()
    )
    surface

  private def cellSurface() = new MockRenderSurface(viewportSize.width, viewportSize.height, measuresText = false)

  "The readout" should "be painted two cells after the end of the caret's line on the cell grid" in {
    val surface = render(stateWith(), cellSurface())
    val line    = surface.putStringCalls.find(_.s.contains("one two")).getOrElse(fail("caret's line not painted"))
    val readout = surface.putStringCalls.find(_.s == "Arrival").getOrElse(fail("no readout painted"))

    readout.y shouldBe line.y
    readout.x shouldBe line.x + "one two".length + 2
  }

  it should "be painted on a measuring surface too" in {
    val surface = render(stateWith(), new MockRenderSurface(viewportSize.width, viewportSize.height))

    surface.drawRunPxCalls.map(_.s) should contain("Arrival")
  }

  it should "not be painted while it is off" in {
    render(stateWith(enabled = false), cellSurface()).putStringCalls.map(_.s) should not contain "Arrival"
  }

  it should "not be painted while a peek is open at the cursor" in {
    render(stateWith(peek = true), cellSurface()).putStringCalls.map(_.s) should not contain "Arrival"
  }
