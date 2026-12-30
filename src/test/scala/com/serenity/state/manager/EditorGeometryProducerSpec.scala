package com.serenity.state.manager

import com.serenity.config.{AppConfig, TextAreaInsets, WrapColumn}
import com.serenity.frontend.FrontendCapabilities
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.{LayoutEngine, ProseColumn, ViewportSize, WorkspaceNode, WorkspaceNodeId, WorkspaceTree}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** TUI mode must wrap text at the exact terminal-cell column count (`TuiRuntime`'s `CellMetricsOne`/
  * `CellMetrics.cellUnit`), not at a pixel measurement of a proportional font -- otherwise the wrap geometry this
  * producer hands to mouse hit-testing and vertical/Home/End cursor movement disagrees with what the terminal itself
  * actually drew, the mismatch #1215-class bugs come from.
  */
class EditorGeometryProducerSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)

  private def stateWith(buffer: Buffer, isTuiMode: Boolean): AppState =
    val base = AppState.initial.copy(persisted =
      AppState.initial.persisted.copy(
        config = AppConfig.default.withTextAreaInsets(TextAreaInsets()),
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = AppState.initial.persisted.layout.copy(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, buffer.id)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId(s"editor-${paneId.value}"), paneId)))
        ),
        focus = Focus.EditorPane(paneId)
      )
    )
    base.copy(runtime =
      base.runtime.copy(
        capabilities = if isTuiMode then FrontendCapabilities.tui() else FrontendCapabilities.gui,
        viewportSize = Some(ViewportSize(80, 24))
      )
    )

  // No language set -> TypographyRole.Prose (see Buffer.typographyRole), which resolves to a proportional font in
  // GUI mode -- the same fixture shape MouseTargetCacheSpec's "use the renderer's proportional wrapped snapshot"
  // test already proves is genuinely proportional (`usesMeasuredLayout`/`isProportional` both true) in this
  // environment. "i" is narrower than the nominal cell width ('M', what `CellMetrics.fromFont` measures) in any
  // real proportional font, so more of them fit in a pixel-measured row than fit in a fixed-width terminal cell row.
  private val narrowRun = "i" * 200

  "EditorGeometryProducer.forPane" should "wrap at exactly the panel's column count in TUI mode" in {
    val buffer            = Buffer.fromString(bufferId, narrowRun)
    val tuiState          = stateWith(buffer, isTuiMode = true)
    val panelWidthColumns = panelWidthColumnsFor(tuiState)

    val geometry = EditorGeometryProducer.forPane(tuiState, paneId).getOrElse(fail("expected geometry for pane"))
    val firstRow = geometry.navigation.visualLines.headOption.getOrElse(fail("expected at least one visual line"))

    (firstRow.endColumn - firstRow.startColumn) shouldBe panelWidthColumns
  }

  it should "wrap later than the panel's column count in GUI mode, for the same proportional-font content" in {
    val buffer   = Buffer.fromString(bufferId, narrowRun)
    val guiState = stateWith(buffer, isTuiMode = false)
    val panelWidthColumns = com.serenity.ui.layout.LayoutEngine
      .calculateLayout(guiState, ViewportSize(80, 24))
      .editorPanelRect
      .width

    val geometry = EditorGeometryProducer
      .forPane(guiState, paneId, wrapCache = TestMeasure.wrapCache())
      .getOrElse(fail("expected geometry for pane"))
    val firstRow = geometry.navigation.visualLines.headOption.getOrElse(fail("expected at least one visual line"))

    (firstRow.endColumn - firstRow.startColumn) should be > panelWidthColumns
  }

  /** The columns text wraps in: the editor panel, less the column a terminal gives its scrollbar. */
  private def panelWidthColumnsFor(state: AppState): Int =
    val panelWidth =
      com.serenity.ui.layout.LayoutEngine.calculateLayout(state, ViewportSize(80, 24)).editorPanelRect.width
    panelWidth - com.serenity.ui.layout.ScrollbarLayout.terminalColumns(state, panelWidth)

  "EditorGeometryProducer.forPane, for vertical navigation" should
    "cover the cursor's own line even when a heavily-wrapped line at the viewport top would fill the window" in {
      // The bug: the producer pinned its geometry window to the viewport's top line and a `visibleLines` row budget, so
      // a single long wrapped line at the top filled the whole window and the cursor's own line (below it) fell out of
      // the geometry -- `moveVertical` then returned None and vertical nav silently dropped to naive char-grid
      // movement, which mis-wraps prose ("stuck"/jumpy cursor past the first screenful).
      val probe             = stateWith(Buffer.fromString(bufferId, "probe"), isTuiMode = true)
      val panelWidthColumns = panelWidthColumnsFor(probe)
      val longLine          = "w" * (panelWidthColumns * 4) // wraps into ~4 visual rows, more than the 3-row window
      val buffer0           = Buffer.fromString(bufferId, Vector.fill(10)(longLine).mkString("\n"))
      val buffer = buffer0.copy(
        viewport =
          buffer0.viewport.copy(topLine = 5, topVisualLine = 0, visibleLines = 3, visibleColumns = panelWidthColumns),
        editing = EditingState(List(CursorPosition(6, 0)))
      )
      val tuiState = stateWith(buffer, isTuiMode = true)

      val geometry = EditorGeometryProducer.forPane(tuiState, paneId).getOrElse(fail("expected geometry for pane"))

      geometry.navigation.visualLineFor(CursorPosition(6, 0)) should not be None
      geometry.navigation.moveVertical(CursorPosition(6, 0), direction = 1, preferredXPx = 0.0f) should not be None
    }

  it should "cover the cursor's own visual row deep inside one long wrapped paragraph" in {
    // Prose wraps one logical line into far more visual rows than the window's row budget. Anchoring the window on
    // the cursor's *logical* line alone left the cursor's own visual row past the end of the budget once a paragraph
    // ran longer than a few screenfuls, so `moveVertical` returned None and Up/Down fell back to naive char-grid
    // movement -- the "wrapped navigation jumps by logical line" report.
    val probe             = stateWith(Buffer.fromString(bufferId, "probe"), isTuiMode = true)
    val panelWidthColumns = panelWidthColumnsFor(probe)
    val paragraph         = "w" * (panelWidthColumns * 100)
    val buffer0           = Buffer.fromString(bufferId, paragraph)
    val cursor            = CursorPosition(0, panelWidthColumns * 50)
    val buffer = buffer0.copy(
      viewport =
        buffer0.viewport.copy(topLine = 0, topVisualLine = 0, visibleLines = 3, visibleColumns = panelWidthColumns),
      editing = EditingState(List(cursor))
    )
    val tuiState = stateWith(buffer, isTuiMode = true)

    val geometry = EditorGeometryProducer.forPane(tuiState, paneId).getOrElse(fail("expected geometry for pane"))
    val cursorRow = geometry.navigation
      .visualLineFor(cursor)
      .getOrElse(fail("expected the cursor's own visual row to be covered"))
    cursorRow.startColumn shouldBe cursor.column

    val down = geometry.navigation
      .moveVertical(cursor, direction = 1, preferredXPx = 0.0f)
      .getOrElse(fail("expected a visual row below the cursor"))
    val up = geometry.navigation
      .moveVertical(cursor, direction = -1, preferredXPx = 0.0f)
      .getOrElse(fail("expected a visual row above the cursor"))

    down shouldBe CursorPosition(0, cursor.column + panelWidthColumns)
    up shouldBe CursorPosition(0, cursor.column - panelWidthColumns)
  }

  // A page move needs a whole screenful of rows on the side it is moving towards, which the default window (four rows
  // of context above the cursor, three screenfuls of budget below) only provides downwards.

  it should "keep the requested rows of context above the cursor for a page-sized move" in {
    val probe             = stateWith(Buffer.fromString(bufferId, "probe"), isTuiMode = true)
    val panelWidthColumns = panelWidthColumnsFor(probe)
    val paragraph         = "w" * (panelWidthColumns * 100)
    val buffer0           = Buffer.fromString(bufferId, paragraph)
    val cursor            = CursorPosition(0, panelWidthColumns * 60)
    val buffer = buffer0.copy(
      viewport =
        buffer0.viewport.copy(topLine = 0, topVisualLine = 0, visibleLines = 20, visibleColumns = panelWidthColumns),
      editing = EditingState(List(cursor))
    )
    val tuiState = stateWith(buffer, isTuiMode = true)

    val geometry = EditorGeometryProducer
      .forPane(tuiState, paneId, rowsAbove = 20)
      .getOrElse(fail("expected geometry for pane"))
    val cursorRow = geometry.navigation
      .visualRowIndexFor(cursor)
      .getOrElse(fail("expected the cursor's own visual row to be covered"))

    cursorRow should be >= 20
    geometry.navigation.visualLines.length should be > cursorRow + 20
  }

  it should "still start the window at the document's first row when there is less context than asked for" in {
    val probe             = stateWith(Buffer.fromString(bufferId, "probe"), isTuiMode = true)
    val panelWidthColumns = panelWidthColumnsFor(probe)
    val paragraph         = "w" * (panelWidthColumns * 100)
    val buffer0           = Buffer.fromString(bufferId, paragraph)
    val cursor            = CursorPosition(0, panelWidthColumns * 2)
    val buffer = buffer0.copy(
      viewport =
        buffer0.viewport.copy(topLine = 0, topVisualLine = 0, visibleLines = 20, visibleColumns = panelWidthColumns),
      editing = EditingState(List(cursor))
    )
    val tuiState = stateWith(buffer, isTuiMode = true)

    val geometry = EditorGeometryProducer
      .forPane(tuiState, paneId, rowsAbove = 20)
      .getOrElse(fail("expected geometry for pane"))

    geometry.navigation.visualRowIndexFor(cursor) shouldBe Some(2)
    geometry.navigation.visualLines.headOption.map(_.startColumn) shouldBe Some(0)
  }

  it should "leave single-step navigation on its own smaller window" in {
    val probe             = stateWith(Buffer.fromString(bufferId, "probe"), isTuiMode = true)
    val panelWidthColumns = panelWidthColumnsFor(probe)
    val paragraph         = "w" * (panelWidthColumns * 100)
    val buffer0           = Buffer.fromString(bufferId, paragraph)
    val cursor            = CursorPosition(0, panelWidthColumns * 60)
    val buffer = buffer0.copy(
      viewport =
        buffer0.viewport.copy(topLine = 0, topVisualLine = 0, visibleLines = 20, visibleColumns = panelWidthColumns),
      editing = EditingState(List(cursor))
    )
    val tuiState = stateWith(buffer, isTuiMode = true)

    val geometry = EditorGeometryProducer.forPane(tuiState, paneId).getOrElse(fail("expected geometry for pane"))

    geometry.navigation.visualRowIndexFor(cursor) shouldBe Some(4)
  }

  // -- forEvent (#1676): the classification a reducer decides (`EditorEventReducer.geometryRequirement`), the actual
  // measurement done only here, at the effect boundary, so the shell (`EditorPaneComponent`) never has to duplicate it.

  "EditorGeometryProducer.forEvent" should "return no geometry for an event that never needs it" in {
    val tuiState = stateWith(Buffer.fromString(bufferId, "hello world"), isTuiMode = true)

    EditorGeometryProducer.forEvent(InsertChar('x'), tuiState, paneId) shouldBe None
  }

  it should "return no geometry when visual-line navigation is off, even for Home" in {
    val plainState = stateWith(Buffer.fromString(bufferId, "hello world"), isTuiMode = true)
    val stateWithoutVisualNav = plainState.copy(persisted =
      plainState.persisted.copy(config =
        plainState.persisted.config
          .copy(surfaceConfig = plainState.persisted.config.surfaceConfig.copy(visualLineCursorNavigation = false))
      )
    )

    EditorGeometryProducer.forEvent(MoveToStart, stateWithoutVisualNav, paneId) shouldBe None
  }

  it should "measure the default single-step window for Home" in {
    val tuiState = stateWith(Buffer.fromString(bufferId, "hello world"), isTuiMode = true)

    val forEvent = EditorGeometryProducer.forEvent(MoveToStart, tuiState, paneId).getOrElse(fail("expected geometry"))
    val forPane  = EditorGeometryProducer.forPane(tuiState, paneId).getOrElse(fail("expected geometry"))

    forEvent shouldBe forPane
  }

  it should "measure a page-sized window, matching the buffer's own visible-lines, for PageDown" in {
    val buffer0  = Buffer.fromString(bufferId, "hello world")
    val buffer   = buffer0.copy(viewport = buffer0.viewport.copy(visibleLines = 7))
    val tuiState = stateWith(buffer, isTuiMode = true)

    val forEvent = EditorGeometryProducer.forEvent(PageDown, tuiState, paneId).getOrElse(fail("expected geometry"))
    val forPane  = EditorGeometryProducer.forPane(tuiState, paneId, rowsAbove = 7).getOrElse(fail("expected geometry"))

    forEvent shouldBe forPane
  }

  // Multi-column e-reader layout (issue #1338, Phase 2 / slice 3): vertical navigation reads the visual-line geometry
  // this producer builds, so in column mode that geometry must wrap at the NARROW column width the columns are actually
  // rendered at -- not the full pane width. When it wrapped at the full width, a line that folds across two rows inside
  // a column stayed one row in the navigation geometry, so Up/Down landed on rows that no column ever painted and the
  // cursor jumped to the wrong buffer line. See CursorViewport.adjustForCursorColumnMode / RendererPaneSetup, both of
  // which already wrap at the column width.
  private val columnConfig: AppConfig =
    AppConfig.default.withWordWrap(true).withColumnMode(true).withWrapColumn(WrapColumn.Cells(20)).withColumnGap(2)

  private def columnStateWith(buffer: Buffer, config: AppConfig, viewportSize: ViewportSize): AppState =
    // `stateWith(isTuiMode = true)` already sets `capabilities = FrontendCapabilities.tui()`; only the viewport size
    // is overridden here for the multi-column layout under test.
    val base = stateWith(buffer, isTuiMode = true)
    base
      .copy(persisted = base.persisted.copy(config = config))
      .copy(runtime = base.runtime.copy(viewportSize = Some(viewportSize)))

  // The single column's TEXT width in cells for `buffer`'s pane, derived the same way the layout does, so the test
  // never hard-codes a width the layout owns: the column band minus its per-column line-number rail (issue #1338
  // slice 2) -- exactly the width the column's text is rendered and wrapped at, and so what nav must fold lines at.
  private def columnWidthColumnsFor(state: AppState, viewportSize: ViewportSize): Int =
    val calculated  = LayoutEngine.calculateLayoutWithUI(state, viewportSize)
    val paneLayouts = LayoutEngine.calculateEditorPaneLayouts(state, calculated)
    val contentWidth = paneLayouts.headOption
      .map(_._2.contentRect.width)
      .getOrElse(fail("expected a pane for the buffer"))
    val surfaceConfig = state.persisted.config.surfaceConfig
    val bandWidth =
      LayoutEngine.columnWidthCells(contentWidth, ProseColumn.wrapCells(state), surfaceConfig.columnGap)
    (bandWidth - LayoutEngine.perColumnGutterWidth(state)).max(1)

  private def columnCountFor(state: AppState, viewportSize: ViewportSize): Int =
    val calculated  = LayoutEngine.calculateLayoutWithUI(state, viewportSize)
    val paneLayouts = LayoutEngine.calculateEditorPaneLayouts(state, calculated)
    val contentWidth = paneLayouts.headOption
      .map(_._2.contentRect.width)
      .getOrElse(fail("expected a pane for the buffer"))
    val surfaceConfig = state.persisted.config.surfaceConfig
    LayoutEngine.columnCount(contentWidth, ProseColumn.wrapCells(state), surfaceConfig.columnGap)

  "EditorGeometryProducer.forPane, in column mode" should
    "wrap the navigation geometry at the narrow column width, not the full pane width" in {
      val viewportSize = ViewportSize(200, 40)
      // A probe with the same layout so the narrow column width can be measured before the real content exists.
      val probe       = columnStateWith(Buffer.fromString(bufferId, "probe"), columnConfig, viewportSize)
      val columnWidth = columnWidthColumnsFor(probe, viewportSize)
      assert(columnCountFor(probe, viewportSize) > 1, "test setup expected a multi-column page")

      // Every line is wider than one column but far narrower than the whole pane, so the wrap width chosen is
      // observable: at the column width each folds into more than one visual row; at the pane width each stays a
      // single row.
      val lineWidth = columnWidth * 2
      val content   = (0 until 40).map(_ => "w" * lineWidth).mkString("\n")
      val buffer = Buffer
        .fromString(bufferId, content)
        .copy(
          viewport = Viewport(topLine = 0, leftColumn = 0, visibleColumns = columnWidth, visibleLines = 8),
          editing = EditingState(List(CursorPosition(0, 0)))
        )
      val state = columnStateWith(buffer, columnConfig, viewportSize)

      val geometry = EditorGeometryProducer.forPane(state, paneId).getOrElse(fail("expected geometry for pane"))
      val firstRow = geometry.navigation.visualLines.headOption.getOrElse(fail("expected at least one visual line"))

      (firstRow.endColumn - firstRow.startColumn) shouldBe columnWidth
    }

  it should "step Down onto the next visual row a column actually renders, not skip the wrapped remainder of the line" in {
    val viewportSize = ViewportSize(200, 40)
    val probe        = columnStateWith(Buffer.fromString(bufferId, "probe"), columnConfig, viewportSize)
    val columnWidth  = columnWidthColumnsFor(probe, viewportSize)
    assert(columnCountFor(probe, viewportSize) > 1, "test setup expected a multi-column page")

    // Each line folds into exactly two visual rows at the column width the columns render at. A cursor on the FIRST
    // row of such a line, pressing Down, must land on that same logical line's SECOND row -- the row the column paints
    // directly beneath it. Wrapping the navigation geometry at the full pane width instead leaves the line a single
    // row, so Down skips the wrapped remainder entirely and jumps to the next logical line (a different buffer line
    // than the one shown below the cursor): exactly the "cursor jumps to the wrong line" the report describes.
    val lineWidth      = columnWidth * 2
    val firstRowCursor = CursorPosition(0, 0)

    val content = (0 until 40).map(_ => "w" * lineWidth).mkString("\n")
    val buffer = Buffer
      .fromString(bufferId, content)
      .copy(
        viewport = Viewport(topLine = 0, leftColumn = 0, visibleColumns = columnWidth, visibleLines = 8),
        editing = EditingState(List(firstRowCursor))
      )
    val state = columnStateWith(buffer, columnConfig, viewportSize)

    val geometry = EditorGeometryProducer.forPane(state, paneId).getOrElse(fail("expected geometry for pane"))

    val landed = geometry.navigation
      .moveVertical(firstRowCursor, direction = 1, preferredXPx = 0.0f)
      .getOrElse(fail("expected a visual row below the cursor"))

    // The wrapped remainder of line 0, not the top of line 1.
    landed.line shouldBe 0
    landed.column shouldBe columnWidth
  }
