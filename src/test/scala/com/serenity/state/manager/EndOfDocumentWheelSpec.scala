package com.serenity.state.manager

import com.serenity.lsp.config.LanguageId
import com.serenity.richtext.{ParagraphRole, RichTextDocument, RichTextParagraph, RichTextRun, RichTextStyle}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.{
  LayoutEngine,
  PaneTextLayout,
  TextRowMetrics,
  ViewportSize,
  WorkspaceNode,
  WorkspaceNodeId,
  WorkspaceTree
}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Regression coverage for #2506: the wheel at the end of a document brings its last row onto the pane whole, for each
  * shape the owner's hand tests stopped short on -- a long code file, one minified line of JSON, and a rich document
  * that ends on a heading, typewriter scrolling on as in the report. Fixed by #2875, which measures the last screen in
  * the pixels the rows paint to.
  */
class EndOfDocumentWheelSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)
  private val paneSize = ViewportSize(90, 40)

  private val longCode =
    Vector.tabulate(573)(line => s"  val value$line = compute($line) // line $line of the file").mkString("\n")

  private val minifiedJson =
    (1 to 1500).map(id => s"""{"id":$id,"name":"item $id","tags":["a","b","c"]}""").mkString("[", ",", "]")

  private val chapters = RichTextDocument(
    (1 to 6).toList.flatMap { chapter =>
      List(
        RichTextParagraph.plain(s"Chapter $chapter", role = ParagraphRole.Heading(1)),
        RichTextParagraph.plain(s"The words of chapter $chapter. " + "and so the story goes on " * 30)
      )
    } :+ RichTextParagraph.plain("Chapter 7", role = ParagraphRole.Heading(1))
  )

  /** Rows less tall than the pane's own, so that more of them fill the last screen than rows of its own would. */
  private val finePrint = RichTextDocument(
    (1 to 200).toList.map(line =>
      RichTextParagraph(List(RichTextRun(s"clause $line", RichTextStyle.empty.withFontSize(6f))))
    )
  )

  private def stateOf(buffer: Buffer, wordWrap: Boolean, typewriter: Boolean): AppState =
    val base = AppState.initial
    val surface = base.persisted.config.surfaceConfig
      .copy(wordWrapEnabled = wordWrap, typewriterScrollingEnabled = typewriter)
    val state = base.copy(
      persisted = base.persisted.copy(
        config = base.persisted.config.withSurfaceConfig(surface),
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

  private def code(text: String, language: LanguageId): Buffer =
    val plain = Buffer.fromString(bufferId, text)
    plain.copy(document = plain.document.copy(language = Some(language)))

  private def rich(document: RichTextDocument): Buffer =
    Buffer
      .fromString(bufferId, document.plainText)
      .copy(richText = RichTextState().withSyncedDocument(Some(document), 0L))

  private def buffer(state: AppState): Buffer = state.persisted.buffers(bufferId)

  /** Whether the pane, as it is painted, shows the document's last row whole. */
  private def showsLastRowWhole(state: AppState): Boolean =
    val layout     = LayoutEngine.calculateLayoutWithUI(state, paneSize)
    val rect       = LayoutEngine.calculateEditorPaneLayouts(state, layout)(paneId).contentRect
    val fontConfig = state.persisted.config.editorConfig.fontConfig
    val text = PaneTextLayout.build(
      state,
      buffer(state),
      rect,
      FontLoader.previewSpecForRole(fontConfig, TypographyRole.Code),
      FontLoader.previewSpecForRole(fontConfig, TypographyRole.Prose),
      None,
      TestMeasure.wrapCache()
    )
    val snapshot = text.snapshot
    val metrics  = TextRowMetrics.forSnapshot(rect, text.gridMetrics, snapshot, snapshot.usesMeasuredLayout)
    val content  = buffer(state).document.content
    val lastLine = content.lineCount - 1
    val lastText = content.getLine(lastLine).getOrElse("")
    val wordWrap = state.persisted.config.surfaceConfig.wordWrapEnabled
    val last     = snapshot.visualLines.lastIndexWhere(_.bufferLine == lastLine)
    last >= 0 && (!wordWrap || snapshot.visualLines(last).endColumn == lastText.length) &&
    metrics.lineTopPx(last) + metrics.rowHeightPx(last) <= metrics.contentBottomPx

  private def wheeledToTheEnd(state: AppState): AppState =
    ScrollBoundary.scrollRows(state, paneId, 1000000, TestMeasure.wrapCache())

  private val cases: List[(String, Buffer, Boolean, Boolean)] = List(
    ("a 573-line code file, word wrap on", code(longCode, LanguageId.Scala), true, false),
    ("a 573-line code file, word wrap off", code(longCode, LanguageId.Scala), false, false),
    ("one line of minified JSON, word wrap on", code(minifiedJson, LanguageId.JsonLang), true, false),
    ("a rich document ending on a heading, typewriter scrolling on", rich(chapters), true, true),
    ("a rich document ending on a heading, typewriter scrolling off", rich(chapters), true, false)
  )

  "The wheel at the end of a document" should "paint the document's last row whole" in {
    val misses = for
      (name, opened, wordWrap, typewriter) <- cases
      scrolled = wheeledToTheEnd(stateOf(opened, wordWrap, typewriter))
      top      = buffer(scrolled).viewport
      if !showsLastRowWhole(scrolled)
    yield s"$name: rests at (${top.topLine}, ${top.topVisualLine}) without the last row whole"
    misses shouldBe empty
  }

  it should "stop where the last screen starts, whatever step it comes in" in {
    def topOf(state: AppState): (Int, Int) =
      val viewport = buffer(state).viewport
      (viewport.topLine, viewport.topVisualLine)
    val misses = for
      (name, opened, wordWrap, typewriter) <-
        ("a rich document in fine print", rich(finePrint), true, false) :: cases
      start = stateOf(opened, wordWrap, typewriter)
      limit = CursorViewport.lastScreen(opened.copy(viewport = buffer(start).viewport), start, TestMeasure.wrapCache())
      step <- List(1, 7, 50)
      wraps = TestMeasure.wrapCache()
      stops = Iterator.iterate(start)(ScrollBoundary.scrollRows(_, paneId, step, wraps)).map(topOf).take(3000)
      rest  = stops.sliding(2).collectFirst { case Seq(before, after) if before == after => after }
      if !rest.contains((limit.line, limit.row))
    yield s"$name, $step rows a step: rests at $rest, the last screen starts at $limit"
    misses shouldBe empty
  }
