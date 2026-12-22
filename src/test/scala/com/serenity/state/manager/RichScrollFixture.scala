package com.serenity.state.manager

import com.serenity.richtext.{
  InlineMark,
  ParagraphRole,
  RichTextDocument,
  RichTextParagraph,
  RichTextRun,
  RichTextStyle
}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.{
  LayoutEngine,
  LayoutRect,
  PaneTextLayout,
  TextRowMetrics,
  ViewportSize,
  WorkspaceNode,
  WorkspaceNodeId,
  WorkspaceTree
}

/** A single word-wrapped pane over a rich document whose rows are not all one line tall -- large runs, a serif run,
  * drop caps and headings in turn -- placed and painted as the editor places and paints it.
  */
object RichScrollFixture:

  given Balance = Balance.default

  val paneId: PaneId     = PaneId(0)
  val bufferId: BufferId = BufferId(1)

  private val sentence =
    "lorem ipsum dolor sit amet consectetur adipiscing elit sed do eiusmod tempor incididunt ut labore et dolore magna"

  private val large  = RichTextStyle.empty.withFontSize(30.0f).withMark(InlineMark.Bold)
  private val serif  = RichTextStyle.empty.withFontFamily("Serif").withFontSize(22.0f)
  private val italic = RichTextStyle.empty.withMark(InlineMark.Italic)

  /** Paragraph `index` takes a different shape in turn: plain, large, mixed-run, drop cap, heading. */
  private def paragraph(index: Int): RichTextParagraph =
    index % 5 match
      case 0 => RichTextParagraph.plain(sentence + " " + sentence)
      case 1 => RichTextParagraph(List(RichTextRun(sentence + " " + sentence, large)))
      case 2 => RichTextParagraph(List(RichTextRun(sentence, italic), RichTextRun(" " + sentence, serif)))
      case 3 => RichTextParagraph.plain(sentence + " " + sentence, role = ParagraphRole.dropCap(lines = 3))
      case _ => RichTextParagraph.plain(sentence, role = ParagraphRole.Heading(2))

  val document: RichTextDocument = RichTextDocument(List.tabulate(60)(paragraph))

  val lines: Vector[String] = document.plainText.split("\n", -1).toVector

  val lastLine: Int = lines.length - 1

  val documentEnd: CursorPosition = CursorPosition(lastLine, lines(lastLine).length)

  def paneSize(columns: Int): ViewportSize = ViewportSize(columns + 10, 30)

  def state(cursor: CursorPosition, columns: Int): AppState =
    val buffer = Buffer
      .fromString(bufferId, document.plainText)
      .copy(
        richText = RichTextState().withSyncedDocument(Some(document), 0L),
        viewport = Viewport(topLine = 0, leftColumn = 0, visibleColumns = columns, visibleLines = 24),
        editing = EditingState(List(cursor))
      )
    val base = AppState.initial
    val surface = base.persisted.config.surfaceConfig
      .copy(wordWrapEnabled = true, typewriterScrollingEnabled = false, scrollbarEnabled = true)
    base.copy(
      persisted = base.persisted.copy(
        config = base.persisted.config.withSurfaceConfig(surface),
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = base.persisted.layout.copy(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId(s"editor-${paneId.value}"), paneId)))
        ),
        focus = Focus.EditorPane(paneId)
      ),
      runtime = base.runtime.copy(viewportSize = Some(paneSize(columns)), anchorWraps = TestMeasure.anchorWraps())
    )

  def buffer(state: AppState): Buffer = state.persisted.buffers(bufferId)

  private def sizeOf(state: AppState): ViewportSize =
    state.runtime.viewportSize.getOrElse(paneSize(buffer(state).viewport.visibleColumns))

  /** `state` with the viewport sized to its pane and placed for the cursor, as a cursor move leaves it. */
  def placed(state: AppState): AppState =
    val layout = LayoutEngine.calculateLayoutWithUI(state, sizeOf(state))
    val rect   = LayoutEngine.calculateEditorPaneLayouts(state, layout)(paneId).contentRect
    val sized  = buffer(state).copy(viewport = LayoutEngine.updateBufferViewportDimensions(buffer(state), rect, true))
    val sizedState = withBuffer(state, sized)
    val viewport =
      CursorViewport.adjustForCursor(sized, sizedState, sized.editing.cursorPositions.head, TestMeasure.wrapCache())
    withBuffer(sizedState, sized.copy(viewport = viewport))

  def withBuffer(state: AppState, buffer: Buffer): AppState =
    state.copy(persisted = state.persisted.copy(buffers = Map(bufferId -> buffer)))

  def withTop(state: AppState, line: Int, row: Int): AppState =
    withBuffer(state, buffer(state).copy(viewport = buffer(state).viewport.scrolledTo(line, 0, row)))

  /** The cell row `cursor` is painted on, when it is painted, and the pane's middle row. */
  def paintedRow(state: AppState, cursor: CursorPosition): (Option[Int], Int) =
    val panes = LayoutEngine.laidOutPanes(state, LayoutEngine.calculateLayoutWithUI(state, sizeOf(state)))
    val rect  = panes.layouts(paneId).contentRect
    (panes.screenPosition(paneId, cursor).map(_.y), rect.y + rect.height / 2)

  /** Every top a viewport can rest on, from line `from` through line `until`, in document order. */
  def tops(state: AppState, from: Int, until: Int): Vector[(Int, Int)] =
    val counts = CursorViewport.visualRowsFor(buffer(state), state, TestMeasure.wrapCache())
    (for
      line <- from to until
      row  <- 0 until counts.rowsIn(line)
    yield (line, row)).toVector

  /** The pane's laid-out text as the painter lays it out, in `rect`. */
  private def laidOut(state: AppState, rect: LayoutRect): PaneTextLayout =
    val fontConfig = state.persisted.config.editorConfig.fontConfig
    PaneTextLayout.build(
      state,
      buffer(state),
      rect,
      FontLoader.previewSpecForRole(fontConfig, TypographyRole.Code),
      FontLoader.previewSpecForRole(fontConfig, TypographyRole.Prose),
      None,
      TestMeasure.wrapCache()
    )

  def contentRect(state: AppState): LayoutRect =
    LayoutEngine
      .calculateEditorPaneLayouts(state, LayoutEngine.calculateLayoutWithUI(state, sizeOf(state)))(paneId)
      .contentRect

  /** Where every row of the whole document is painted, from the document's top, as the painter stacks the rows of a
    * pane tall enough to hold them all: each row's `(line, startColumn)`, the top of its text box and its bottom.
    */
  final case class PaintedRow(line: Int, startColumn: Int, topPx: Int, bottomPx: Int)

  def wholeDocument(state: AppState): Vector[PaintedRow] =
    val rect     = contentRect(state).copy(height = 100000)
    val top      = withTop(state, 0, 0)
    val text     = laidOut(top, rect)
    val snapshot = text.snapshot
    val metrics  = TextRowMetrics.forSnapshot(rect, text.gridMetrics, snapshot, snapshot.usesMeasuredLayout)
    val origin   = metrics.lineTopPx(0)
    snapshot.visualLines.zipWithIndex.map { (row, index) =>
      val topPx = metrics.lineTopPx(index) - origin
      PaintedRow(row.bufferLine, row.startColumn, topPx, topPx + metrics.rowHeightPx(index))
    }

  /** The pixels of the pane's own height, as the painter divides it. */
  def paneHeightPx(state: AppState): Int =
    val rect    = contentRect(state)
    val text    = laidOut(state, rect)
    val metrics = TextRowMetrics.forSnapshot(rect, text.gridMetrics, text.snapshot, text.snapshot.usesMeasuredLayout)
    metrics.contentBottomPx - text.gridMetrics.toPixelY(rect.y)

  /** The height of one row of the buffer's own font: what a page leaves of the screen before it for context. */
  def baseRowPx(state: AppState): Int = laidOut(state, contentRect(state)).snapshot.lineHeightPx

  /** Whether the pane, as it is painted, shows the document's last row whole: its text box ends inside the pane. */
  def showsLastRowWhole(state: AppState): Boolean =
    val rect     = contentRect(state)
    val text     = laidOut(state, rect)
    val snapshot = text.snapshot
    val metrics  = TextRowMetrics.forSnapshot(rect, text.gridMetrics, snapshot, snapshot.usesMeasuredLayout)
    val last     = snapshot.visualLines.lastIndexWhere(_.bufferLine == lastLine)
    last >= 0 && snapshot.visualLines(last).endColumn == lines(lastLine).length &&
    metrics.lineTopPx(last) + metrics.rowHeightPx(last) <= metrics.contentBottomPx

  /** The last screen: the earliest top from which the document's last row is painted whole. */
  def lastScreen(state: AppState): Option[(Int, Int)] =
    tops(state, math.max(0, lastLine - 20), lastLine).find((line, row) => showsLastRowWhole(withTop(state, line, row)))
