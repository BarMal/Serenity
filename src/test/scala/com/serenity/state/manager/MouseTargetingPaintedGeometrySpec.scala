package com.serenity.state.manager

import com.serenity.config.{AppConfig, HeadingsConfig, WrapColumn}
import com.serenity.frontend.FrontendCapabilities
import com.serenity.keystroke.events.MouseClick
import com.serenity.richtext.{ParagraphRole, RichTextDocument, RichTextParagraph}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A click lands where the painted layout says the pointer is (#2971): at every point of a pane, the caret position a
  * click resolves to is `TextGeometry.positionAt`'s, the query painting and assistive technology answer from.
  */
class MouseTargetingPaintedGeometrySpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val paneId             = PaneId(0)
  private val bufferId           = BufferId(0)
  private val authoritativeScene = AuthoritativeUiScene(TestMeasure.wrapCache())
  private val base               = AppConfig.default.withoutStatusLine

  private val prose = (0 until 40)
    .map(line => s"Line $line: the quick brown fox jumps over the lazy dog, again and again ${"x" * (line % 7)}")
    .mkString("\n")

  private val plain = Buffer.fromString(bufferId, prose)

  private val book = RichTextDocument(
    List(
      RichTextParagraph.plain("Opening words of the book, long enough to wrap over the line at least once or twice."),
      RichTextParagraph.plain("Chapter one", role = ParagraphRole.Heading(1)),
      RichTextParagraph.plain("The first paragraph under the chapter, which also runs on for quite a long way."),
      RichTextParagraph.plain("Section", role = ParagraphRole.Heading(2)),
      RichTextParagraph.plain("The last paragraph.")
    )
  )

  private val rich =
    Buffer.fromString(bufferId, book.plainText).copy(richText = RichTextState(richTextDocument = Some(book)))

  private val spacedHeadings = base
    .withLineNumbers(false)
    .withWordWrap(true)
    .withHeadingsConfig(
      HeadingsConfig()
        .withLevel(1)(_.copy(spaceBefore = Some(1.5f), spaceAfter = Some(1.0f)))
        .withLevel(2)(_.copy(spaceBefore = Some(1.0f), spaceAfter = Some(0.5f)))
    )

  private val columns = base
    .withLineNumbers(false)
    .withWordWrap(true)
    .withColumnMode(true)
    .withWrapColumn(WrapColumn.Cells(30))
    .withColumnGap(2)

  private def stateOf(buffer: Buffer, config: AppConfig, viewport: ViewportSize, tui: Boolean): AppState =
    val initial = AppState.initial
    val runtime = initial.runtime.copy(viewportSize = Some(viewport), anchorWraps = TestMeasure.anchorWraps())
    initial.copy(
      persisted = initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId("editor-0"), paneId)))
        ),
        focus = Focus.EditorPane(paneId),
        config = config
      ),
      runtime = if tui then runtime.copy(capabilities = FrontendCapabilities.tui()) else runtime
    )

  private def gui(buffer: Buffer, config: AppConfig, viewport: ViewportSize = ViewportSize(70, 30)): AppState =
    stateOf(buffer, config, viewport, tui = false)

  private def tui(buffer: Buffer, config: AppConfig, viewport: ViewportSize = ViewportSize(70, 30)): AppState =
    stateOf(buffer, config, viewport, tui = true)

  /** Every point of the pane where the click and the painted layout disagree, with both answers. */
  private def disagreements(state: AppState): IndexedSeq[(Int, Int, Option[CursorPosition], Option[CursorPosition])] =
    val viewport = state.runtime.viewportSize.getOrElse(fail("no viewport"))
    val cache    = MouseTargetCache.fromState(state, viewport, authoritativeScene)
    val pixels   = !state.runtime.capabilities.isCellGrid
    val metrics  = if pixels then MouseHitTestGeometry.floatingCellMetrics(state) else CellMetrics.cellUnit
    val rect     = cache.scene.paneLayouts.getOrElse(paneId, fail("no pane")).contentRect
    val step     = if pixels then 2 else 1
    val points = for
      x <- metrics.toPixelX(rect.x) until metrics.toPixelX(rect.right) by step
      y <- metrics.toPixelY(rect.y) until metrics.toPixelY(rect.bottom) by step
    yield (x, y)
    points.flatMap { (x, y) =>
      val click =
        if pixels then MouseClick(metrics.toCol(x), metrics.toRow(y), pixelX = Some(x), pixelY = Some(y))
        else MouseClick(x, y)
      val clicked = EditorMouseTargeting
        .targetAt(click, state, cache)
        .fold(missing => fail(s"missing snapshot ${missing.paneId}"), identity)
        .map(_._3)
      val painted = TextGeometry.positionAt(cache.scene, paneId, x, y, metrics, pixels)
      Option.when(clicked != painted)((x, y, clicked, painted))
    }

  private def landsWherePainted(state: AppState) =
    val found = disagreements(state)
    withClue(found.take(5).mkString("first disagreements (x, y, clicked, painted): ", ", ", "")) {
      found shouldBe empty
    }

  "A click in the GUI" should "land where the painted layout says, without wrapping and with a gutter" in
    landsWherePainted(gui(plain, base.withLineNumbers(true).withWordWrap(false)))

  it should "land where the painted layout says, wrapped with a gutter" in
    landsWherePainted(gui(plain, base.withLineNumbers(true).withWordWrap(true)))

  it should "land where the painted layout says, in rich text with space around its headings" in
    landsWherePainted(gui(rich, spacedHeadings, ViewportSize(70, 40)))

  it should "land where the painted layout says, across a page's columns" in
    landsWherePainted(gui(plain, columns, ViewportSize(140, 30)))

  it should "land where the painted layout says, across columns with a line-number rail each" in
    landsWherePainted(gui(plain, columns.withLineNumbers(true), ViewportSize(140, 30)))

  it should "land where the painted layout says, in an empty document" in
    landsWherePainted(gui(Buffer.fromString(bufferId, ""), base.withLineNumbers(true)))

  it should "land where the painted layout says, below a short wrapped document" in
    landsWherePainted(gui(Buffer.fromString(bufferId, "x" * 150 + "\nend"), base.withWordWrap(true)))

  it should "land where the painted layout says, scrolled down" in {
    val scrolled = plain.copy(viewport = plain.viewport.copy(topLine = 15, topVisualLine = 15))
    landsWherePainted(gui(scrolled, base.withLineNumbers(true).withWordWrap(false)))
  }

  it should "land where the painted layout says, scrolled sideways" in {
    val sideways = plain.copy(editing = EditingState(List(CursorPosition(39, 100))))
    landsWherePainted(gui(sideways, base.withLineNumbers(true).withWordWrap(false), ViewportSize(50, 30)))
  }

  it should "land where the painted layout says, wrapped and scrolled into a wrapped line" in {
    val scrolled = plain.copy(viewport = plain.viewport.copy(topLine = 10, topVisualLine = 17))
    landsWherePainted(gui(scrolled, base.withLineNumbers(true).withWordWrap(true)))
  }

  "A click in the terminal" should "land where the painted layout says, wrapped with a gutter" in
    landsWherePainted(tui(plain, base.withLineNumbers(true).withWordWrap(true)))

  it should "land where the painted layout says, across a page's columns" in
    landsWherePainted(tui(plain, columns, ViewportSize(140, 30)))

  it should "land where the painted layout says, across columns with a line-number rail each" in
    landsWherePainted(tui(plain, columns.withLineNumbers(true), ViewportSize(140, 30)))

  it should "land where the painted layout says, below a short wrapped document" in
    landsWherePainted(tui(Buffer.fromString(bufferId, "x" * 150 + "\nend"), base.withWordWrap(true)))
