package com.serenity.state.manager

import com.serenity.richtext.{RichTextDocument, RichTextParagraph, RichTextRun, RichTextStyle}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.{
  LayoutEngine,
  PaneTextLayout,
  ScrollLimits,
  TextRowMetrics,
  ViewportSize,
  WorkspaceNode,
  WorkspaceNodeId,
  WorkspaceTree
}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A pane over rows shorter than its own font's: it holds more of them than rows of its own, and shows them all. */
class FinePrintPaneSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)
  private val paneSize = ViewportSize(90, 40)
  private val lines    = 200

  private def inPrint(sizeOf: Int => Option[Float]): Buffer =
    val document = RichTextDocument((1 to lines).toList.map { line =>
      val style = sizeOf(line).fold(RichTextStyle.empty)(RichTextStyle.empty.withFontSize)
      RichTextParagraph(List(RichTextRun(s"clause $line", style)))
    })
    Buffer
      .fromString(bufferId, document.plainText)
      .copy(richText = RichTextState().withSyncedDocument(Some(document), 0L))

  private val finePrint = inPrint(_ => Some(6f))
  private val footnoted = inPrint(line => Option.when(line % 3 == 0)(6f))
  private val bodyText  = inPrint(_ => None)

  private def stateOf(buffer: Buffer): AppState =
    val base = AppState.initial
    val state = base.copy(
      persisted = base.persisted.copy(
        config = base.persisted.config.withWordWrap(true),
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = base.persisted.layout.copy(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), paneId)))
        ),
        focus = Focus.EditorPane(paneId)
      ),
      runtime = base.runtime.copy(viewportSize = Some(paneSize), anchorWraps = TestMeasure.anchorWraps())
    )
    LayoutEngine.syncViewportDimensions(state, paneSize)

  final private case class Shown(text: PaneTextLayout, metrics: TextRowMetrics):
    private val rows = text.snapshot.visualLines

    def count: Int     = rows.length
    def lastLine: Int  = rows.last.bufferLine
    def bottomPx: Int  = metrics.lineTopPx(count - 1) + metrics.rowHeightPx(count - 1)
    def roomBelow: Int = metrics.contentBottomPx - bottomPx
    def rowsThatFit: Int =
      ScrollLimits.rowsThatFit(metrics.contentBottomPx - metrics.lineTopPx(0), text.fontMetrics.lineHeight)

  private def shown(state: AppState): Shown =
    val layout     = LayoutEngine.calculateLayoutWithUI(state, paneSize)
    val rect       = LayoutEngine.calculateEditorPaneLayouts(state, layout)(paneId).contentRect
    val fontConfig = state.persisted.config.editorConfig.fontConfig
    val text = PaneTextLayout.build(
      state,
      state.persisted.buffers(bufferId),
      rect,
      FontLoader.previewSpecForRole(fontConfig, TypographyRole.Code),
      FontLoader.previewSpecForRole(fontConfig, TypographyRole.Prose),
      None,
      TestMeasure.wrapCache()
    )
    Shown(text, TextRowMetrics.forSnapshot(rect, text.gridMetrics, text.snapshot, text.snapshot.usesMeasuredLayout))

  private def wheeled(buffer: Buffer, rows: Int): Shown =
    shown(ScrollBoundary.scrollRows(stateOf(buffer), paneId, rows, TestMeasure.wrapCache()))

  "A pane of fine print" should "leave no room for another row at its foot" in {
    val page      = shown(stateOf(finePrint))
    val rowHeight = page.metrics.rowHeightPx(0)
    rowHeight should be < page.text.fontMetrics.lineHeight
    page.lastLine should be < lines - 1
    page.roomBelow should (be >= 0 and be < rowHeight)
  }

  it should "bring the document's last row onto the pane whole when wheeled to the end" in
    List("fine print" -> finePrint, "every third line in fine print" -> footnoted).foreach { (name, buffer) =>
      val end = wheeled(buffer, 100000)
      withClue(s"$name: ") {
        end.lastLine shouldBe lines - 1
        end.roomBelow should be >= 0
      }
    }

  "A pane of body text" should "show the rows of its own font that fit" in {
    val page = shown(stateOf(bodyText))
    page.count shouldBe page.rowsThatFit
  }
