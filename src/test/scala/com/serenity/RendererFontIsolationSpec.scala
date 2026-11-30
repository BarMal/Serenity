package com.serenity

import java.awt.Font

import com.serenity.command.{CommandRegistry, CommandRunner}
import com.serenity.config.AppConfig
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.{FontSpec, RendererEntryPoints}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RendererFontIsolationSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val codeFont    = Font(Font.MONOSPACED, Font.PLAIN, 14)
  private val textFont    = Font(Font.SANS_SERIF, Font.PLAIN, 14)
  private val uiFont      = Font(Font.SANS_SERIF, Font.BOLD, 16)
  private val cellMetrics = TestMeasure.cellMetrics(codeFont)

  private val paneId    = PaneId(0)
  private val bufferId  = BufferId(1)
  private val text      = "iiiiii"
  private val cursorCol = 3

  private def stateWithRunnerAndBuffer(language: Option[LanguageId]): AppState =
    val baseBuffer = Buffer.fromString(bufferId, text)
    val buffer = baseBuffer.copy(
      document = baseBuffer.document.copy(language = language),
      editing = EditingState(List(CursorPosition(0, cursorCol)))
    )
    val pane   = EditorPane.withBuffer(paneId, bufferId)
    val runner = CommandRunner.empty.activate(CommandRegistry.default, AppConfig.default)
    val base = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> pane),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        )
      )
    )
    val (stateWithId, surfaceId) = base.allocateSurfaceId
    stateWithId.copy(
      persisted = stateWithId.persisted.copy(focus = Focus.Surface(surfaceId)),
      runtime = stateWithId.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            surfaceId,
            SurfaceContent.CommandPalette(runner),
            SurfacePresentation.Floating(Some(CursorPosition(0, cursorCol)), SurfacePlacement.BelowCursor)
          )
        )
      )
    )

  private def stateWithRunnerAndMarkdownBuffer: AppState =
    stateWithRunnerAndBuffer(Some(LanguageId.Markdown))

  private def stateWithRunnerAndPlainTextBuffer: AppState =
    stateWithRunnerAndBuffer(None)

  "Renderer" should "use the buffer's text font for editor text layout even when the command runner is active" in {
    val state        = stateWithRunnerAndMarkdownBuffer
    val cursorColor  = RenderColor.fromRgba(255, 0, 0)
    val surface      = new MockRenderSurface(80, 24)
    val viewportSize = ViewportSize(80, 24)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewportSize,
      FontSpec.fromAwt(codeFont),
      FontSpec.fromAwt(textFont),
      cellMetrics,
      Some(cursorColor),
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    val buffer       = state.persisted.buffers(bufferId)
    val layout       = LayoutEngine.calculateLayout(state, viewportSize)
    val paneRect     = LayoutEngine.calculatePaneLayouts(state, layout)(paneId)
    val contentRect  = LayoutRect(paneRect.x, paneRect.y + 1, paneRect.width, math.max(1, paneRect.height - 1))
    val panelWidthPx = contentRect.width * cellMetrics.charWidth

    val textSnapshot =
      TextLayoutSnapshot.fromBuffer(
        buffer,
        panelWidthPx,
        FontSpec.fromAwt(textFont),
        wrapCache = TestMeasure.wrapCache()
      )
    val textWidthPx = textSnapshot.visualLines.headOption.map(_.widthPx).getOrElse(fail("no text visual line"))
    val textXPx     = textSnapshot.xPxForCursor(CursorPosition(0, cursorCol)).getOrElse(fail("no text caret stop"))
    val expectedXPx = cellMetrics.toPixelX(contentRect.x) + math.round(textXPx)

    val codeSnapshot =
      TextLayoutSnapshot.fromBuffer(
        buffer,
        panelWidthPx,
        FontSpec.fromAwt(codeFont),
        wrapCache = TestMeasure.wrapCache()
      )
    val codeWidthPx  = codeSnapshot.visualLines.headOption.map(_.widthPx).getOrElse(fail("no code visual line"))
    val codeXPx      = codeSnapshot.xPxForCursor(CursorPosition(0, cursorCol)).getOrElse(fail("no code caret stop"))
    val codeExpected = cellMetrics.toPixelX(contentRect.x) + math.round(codeXPx)

    textWidthPx should not be codeWidthPx
    expectedXPx should not be codeExpected

    val editorRun = surface.drawRunPxCalls.find(_.s == text).getOrElse(fail("Expected editor text run"))
    editorRun.bgWidthPx shouldBe textWidthPx +- 0.001f
    val cursorRects = surface.fillPixelRectCalls.filter(_.color == cursorColor)
    cursorRects should have size 1
    cursorRects.head.xPx shouldBe expectedXPx.toInt
  }

  it should "switch the surface font to the buffer's font before rendering editor content" in {
    val state        = stateWithRunnerAndMarkdownBuffer
    val surface      = new MockRenderSurface(80, 24)
    val viewportSize = ViewportSize(80, 24)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewportSize,
      FontSpec.fromAwt(codeFont),
      FontSpec.fromAwt(textFont),
      cellMetrics,
      None,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    surface.setFontCalls should contain(textFont)
  }

  it should "switch the surface font to the UI font before rendering overlays" in {
    val state        = stateWithRunnerAndMarkdownBuffer
    val surface      = new MockRenderSurface(80, 24)
    val viewportSize = ViewportSize(80, 24)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewportSize,
      FontSpec.fromAwt(codeFont),
      FontSpec.fromAwt(textFont),
      FontSpec.fromAwt(uiFont),
      cellMetrics,
      TestMeasure.cellMetrics(uiFont),
      None,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    surface.setFontCalls should contain(uiFont)
    surface.setFontCalls.last shouldBe uiFont
  }

  it should "use a stable UI font for overlays when the compatibility render overload is used" in {
    val state        = stateWithRunnerAndMarkdownBuffer
    val surface      = new MockRenderSurface(80, 24)
    val viewportSize = ViewportSize(80, 24)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewportSize,
      FontSpec.fromAwt(codeFont),
      FontSpec.fromAwt(textFont),
      cellMetrics,
      None,
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    surface.setFontCalls.last.getFamily shouldBe Font.SANS_SERIF
    surface.setFontCalls.last.getFamily should not be codeFont.getFamily
  }

  it should "use the text font for a plain-text buffer layout even when the command runner is active" in {
    val state        = stateWithRunnerAndPlainTextBuffer
    val cursorColor  = RenderColor.fromRgba(255, 0, 0)
    val surface      = new MockRenderSurface(80, 24)
    val viewportSize = ViewportSize(80, 24)

    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewportSize,
      FontSpec.fromAwt(codeFont),
      FontSpec.fromAwt(textFont),
      cellMetrics,
      Some(cursorColor),
      com.serenity.testkit.TestMeasure.renderCaches()
    )

    val buffer       = state.persisted.buffers(bufferId)
    val layout       = LayoutEngine.calculateLayout(state, viewportSize)
    val paneRect     = LayoutEngine.calculatePaneLayouts(state, layout)(paneId)
    val contentRect  = LayoutRect(paneRect.x, paneRect.y + 1, paneRect.width, math.max(1, paneRect.height - 1))
    val panelWidthPx = contentRect.width * cellMetrics.charWidth

    val textSnapshot =
      TextLayoutSnapshot.fromBuffer(
        buffer,
        panelWidthPx,
        FontSpec.fromAwt(textFont),
        wrapCache = TestMeasure.wrapCache()
      )
    val textWidthPx = textSnapshot.visualLines.headOption.map(_.widthPx).getOrElse(fail("no text visual line"))
    val textXPx     = textSnapshot.xPxForCursor(CursorPosition(0, cursorCol)).getOrElse(fail("no text caret stop"))
    val expectedXPx = cellMetrics.toPixelX(contentRect.x) + math.round(textXPx)

    val codeSnapshot =
      TextLayoutSnapshot.fromBuffer(
        buffer,
        panelWidthPx,
        FontSpec.fromAwt(codeFont),
        wrapCache = TestMeasure.wrapCache()
      )
    val codeWidthPx  = codeSnapshot.visualLines.headOption.map(_.widthPx).getOrElse(fail("no code visual line"))
    val codeXPx      = codeSnapshot.xPxForCursor(CursorPosition(0, cursorCol)).getOrElse(fail("no code caret stop"))
    val codeExpected = cellMetrics.toPixelX(contentRect.x) + math.round(codeXPx)

    textWidthPx should not be codeWidthPx
    expectedXPx should not be codeExpected

    val editorRun = surface.drawRunPxCalls.find(_.s == text).getOrElse(fail("Expected editor text run"))
    editorRun.bgWidthPx shouldBe textWidthPx +- 0.001f
    val cursorRects = surface.fillPixelRectCalls.filter(_.color == cursorColor)
    cursorRects should have size 1
    cursorRects.head.xPx shouldBe expectedXPx.toInt
  }
