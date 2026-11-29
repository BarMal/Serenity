package com.serenity

import java.awt.Font

import cats.effect.IO
import com.serenity.config.{AppConfig, TextAreaInsets}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.manager.CursorViewport
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.{FontSpec, RendererEntryPoints}
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

class LineWrapMarginReproSpec extends AnyFlatSpec with Matchers:

  given Balance    = Balance.default
  given Logger[IO] = Slf4jLogger.getLogger[IO]

  private val codeFont = Font(Font.MONOSPACED, Font.PLAIN, 12)
  private val textFont = Font(Font.SANS_SERIF, Font.PLAIN, 12)

  private def renderAndInspect(
    insets: TextAreaInsets,
    usesTextFont: Boolean,
    viewportSize: ViewportSize
  ): (List[(Int, List[MockRenderSurface#DrawRunPxCall])], Float, List[MockRenderSurface#FillPixelRectCall], String) =
    val paneId      = PaneId(0)
    val bufferId    = BufferId(1)
    val cellMetrics = TestMeasure.cellMetrics(codeFont)
    val content     = "abcdefghij" * 9

    // A Prose-role buffer uses the text (wider) font; a Code-role buffer uses the code font.
    val baseBuffer = Buffer.fromString(bufferId, content)
    val withLanguage =
      if usesTextFont then baseBuffer
      else baseBuffer.copy(document = baseBuffer.document.copy(language = Some(LanguageId.Scala)))
    val buffer =
      withLanguage.copy(editing = EditingState(List(CursorPosition(0, content.length))))

    buffer.usesTextFont shouldBe usesTextFont

    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        theme = Theme.light,
        config = AppConfig.default
          .withLineNumbers(false)
          .withoutStatusLine
          .withTextAreaInsets(insets)
      )
    )

    val contentRect =
      LayoutEngine
        .calculateEditorPaneLayouts(state, LayoutEngine.calculateLayout(state, viewportSize))(paneId)
        .contentRect
    val panelWidthPx = (contentRect.width * cellMetrics.charWidth).toFloat
    val surface      = new MockRenderSurface(viewportSize.width, viewportSize.height)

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

    val contentRuns =
      surface.drawRunPxCalls.filter(call => call.s.nonEmpty && call.s.forall(char => char >= 'a' && char <= 'j'))
    val contentRows = contentRuns.groupBy(_.yPx).toList.sortBy(_._1)
    val cursorRects = surface.fillPixelRectCalls.filter(_.color == Theme.light.cursorColor)
    (contentRows, panelWidthPx, cursorRects, contentRuns.map(_.s).mkString)

  private def rowWidthPx(runs: List[MockRenderSurface#DrawRunPxCall], usesTextFont: Boolean): Float =
    val measureFont = if usesTextFont then textFont else codeFont
    TextLayoutSnapshot
      .caretXsForText(runs.map(_.s).mkString, FontSpec.fromAwt(measureFont), TestMeasure.layoutMemos())
      .lastOption
      .getOrElse(0.0f)

  "RendererEntryPoints.render with a large horizontal margin (text font)" should
    "keep every wrapped row within the margin-adjusted content width" in {
      val viewportSize                             = ViewportSize(80, 24)
      val largeMargin                              = TextAreaInsets.percent(left = 0.35, right = 0.35)
      val (rows, panelWidthPx, cursorRects, drawn) = renderAndInspect(largeMargin, usesTextFont = true, viewportSize)

      info(s"panelWidthPx=$panelWidthPx rows=${rows.length}")
      rows.foreach { (y, runs) =>
        info(s"row y=$y widthPx=${rowWidthPx(runs, usesTextFont = true)} text=${runs.map(_.s).mkString}")
      }

      drawn shouldBe "abcdefghij" * 9
      rows.length should be >= 2
      rows.foreach((_, runs) => rowWidthPx(runs, usesTextFont = true) should be <= panelWidthPx)
      cursorRects should have size 1
      cursorRects.head.yPx shouldBe rows.last._1
    }

  "RendererEntryPoints.render at default margin (text font)" should
    "keep every wrapped row within the content width" in {
      val viewportSize = ViewportSize(50, 14)
      val (rows, panelWidthPx, cursorRects, drawn) =
        renderAndInspect(TextAreaInsets(), usesTextFont = true, viewportSize)

      info(s"panelWidthPx=$panelWidthPx rows=${rows.length}")
      drawn shouldBe "abcdefghij" * 9
      rows.length should be >= 2
      rows.foreach((_, runs) => rowWidthPx(runs, usesTextFont = true) should be <= panelWidthPx)
      cursorRects should have size 1
      cursorRects.head.yPx shouldBe rows.last._1
    }

  "RendererEntryPoints.render with a large horizontal margin (code font)" should
    "keep every wrapped row within the content width" in {
      val viewportSize                             = ViewportSize(80, 24)
      val largeMargin                              = TextAreaInsets.percent(left = 0.35, right = 0.35)
      val (rows, panelWidthPx, cursorRects, drawn) = renderAndInspect(largeMargin, usesTextFont = false, viewportSize)

      info(s"panelWidthPx=$panelWidthPx rows=${rows.length}")
      drawn shouldBe "abcdefghij" * 9
      rows.length should be >= 2
      rows.foreach((_, runs) => rowWidthPx(runs, usesTextFont = false) should be <= panelWidthPx)
      cursorRects should have size 1
      cursorRects.head.yPx shouldBe rows.last._1
    }

  "TextLayoutSnapshot.gridWrapWidthPx" should "size the wrap width from the code font, not the buffer font" in {
    val config    = AppConfig.default.editorConfig.fontConfig
    val columns   = 40
    val codeWidth = TestMeasure.cellMetrics(FontLoader.previewFontForRole(config, TypographyRole.Code)).charWidth
    TextLayoutSnapshot.gridWrapWidthPx(columns, config, TestMeasure.layoutMemos()) shouldBe columns * codeWidth
  }

  // The scroll bug: CursorViewport.adjustForCursor decided which visual row holds the cursor (and hence
  // topVisualLine / scroll offset) using visibleColumns * bufferFont('M' width). For a text-font buffer that width
  // is wider than the width the renderer wraps at (the code-font grid width), so the adjuster under-counted wrap
  // rows and scrolled the caret's true visual row out of the rendered viewport. It must scroll to the row measured
  // at the same grid width the renderer uses.
  "CursorViewport.adjustForCursor" should
    "scroll to the caret's wrapped row measured at the grid wrap width (text font)" in {
      val viewportSize = ViewportSize(80, 24)
      val largeMargin  = TextAreaInsets.percent(left = 0.35, right = 0.35)
      val paneId       = PaneId(0)
      val bufferId     = BufferId(1)
      val content      = "abcdefghij" * 60

      val baseBuffer = Buffer.fromString(bufferId, content)
      val buffer =
        baseBuffer.copy(editing = EditingState(List(CursorPosition(0, content.length))))
      buffer.usesTextFont shouldBe true

      val baseState = AppState.initial.copy(
        persisted = AppState.initial.persisted.copy(
          buffers = Map(bufferId -> buffer),
          bufferOrder = List(bufferId),
          layout = Layout(
            editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
            activeEditorPaneId = Some(paneId),
            workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
          ),
          theme = Theme.light,
          config = AppConfig.default
            .withLineNumbers(false)
            .withoutStatusLine
            .withTextAreaInsets(largeMargin)
        ),
        runtime = AppState.initial.runtime.copy(viewportSize = Some(viewportSize))
      )
      // Give the buffer the viewport dimensions the layout engine derives (visibleColumns/visibleLines in cells).
      val state        = LayoutEngine.syncViewportDimensions(baseState, viewportSize)
      val syncedBuffer = state.persisted.buffers(bufferId)
      val cursor       = syncedBuffer.editing.cursorPositions.head

      // The caret's true wrapped row: measured at the width the renderer wraps at (the code-font grid width), with
      // the buffer's own prose font for glyph advances.
      val proseFont =
        FontLoader.previewFontForRole(state.persisted.config.editorConfig.fontConfig, syncedBuffer.typographyRole)
      val gridWrapWidthPx =
        TextLayoutSnapshot.gridWrapWidthPx(
          syncedBuffer.viewport.visibleColumns,
          state.persisted.config.editorConfig.fontConfig,
          TestMeasure.layoutMemos()
        )
      val trueVisualRow =
        TextLayoutSnapshot.visualLineIndexForCursor(
          content,
          cursor.column,
          gridWrapWidthPx,
          FontSpec.fromAwt(proseFont),
          wrapCache = TestMeasure.wrapCache()
        )

      val adjusted = CursorViewport.adjustForCursor(syncedBuffer, state, cursor, TestMeasure.wrapCache())

      info(s"gridWrapWidthPx=$gridWrapWidthPx trueVisualRow=$trueVisualRow topVisualLine=${adjusted.topVisualLine}")

      // adjustForCursor centres the caret's visual row: topVisualLine = max(0, cursorVisualRow - visibleLines / 2),
      // further clamped so the viewport never scrolls past the buffer's last visual row (no blank trailing rows --
      // here the whole wrapped line is short enough to fit the viewport outright, so the clamp pins it to 0).
      // Measuring the caret's row at the buffer font's wider width (the bug this spec is named for) would instead
      // yield a different, too-small row.
      val totalVisualRows = TextLayoutSnapshot
        .boundedVisualLinesForText(
          content,
          0,
          gridWrapWidthPx,
          FontSpec.fromAwt(proseFont),
          wrapCache = TestMeasure.wrapCache()
        )
        .length
      val maxTopVisualLine = math.max(0, totalVisualRows - syncedBuffer.viewport.visibleLines)
      val expectedTopVisualLine =
        math.min(maxTopVisualLine, math.max(0, trueVisualRow - syncedBuffer.viewport.visibleLines / 2))
      adjusted.topVisualLine shouldBe expectedTopVisualLine
    }
