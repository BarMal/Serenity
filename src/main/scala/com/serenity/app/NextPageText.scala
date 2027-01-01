package com.serenity.app

import java.util.concurrent.atomic.AtomicReference

import com.serenity.lsp.model.SemanticToken
import com.serenity.state.manager.{RenderCaches, SceneAhead}
import com.serenity.state.models.{AppState, Buffer, Focus, PaneId, SemanticTokensAvailability, TextVisualLine}
import com.serenity.ui.renderer.{
  ChromeRepaint,
  EditorPaneRenderPlan,
  FontSpec,
  RenderContext,
  RendererPaneContent,
  RendererPaneSetup
}
import com.serenity.ui.skia.{SkiaTextCaches, ThrowawayDrawing}
import com.serenity.ui.theme.Theme

/** Shapes the text of a page laid out ahead by drawing its rows with the painter that will show them. Shaped text is
  * found by its exact stretch and font, which a row's styling decides, so anything else that worked them out would have
  * to agree with that painter on every style.
  */
object NextPageText:

  /** Enough that a pane's set-up is a small part of drawing them, few enough that a newer state is not kept waiting. */
  private val RowsAtOnce = 8

  /** What a row's stretches depend on that differs from one key to the next. A row this takes for one already drawn
    * when something else restyled it is only shaped by its frame, as it would be with no page drawn ahead.
    */
  final private case class Row(text: String, tokens: List[SemanticToken])

  /** The rows of the last page drawn, and what all of them were drawn with. */
  final private case class Drawn(codeFont: FontSpec, textFont: FontSpec, theme: Theme, rows: Set[Row])

  /** Fills `caches` with the text of the focused pane, or of the active one while a panel or prompt has focus; nothing
    * for an owner that never drew with Skia, as a terminal's. Typing leaves most of the next page as it was, so each
    * call draws only the rows the last page drawn did not have.
    */
  def warmer(caches: RenderCaches): SceneAhead.Warmer =
    val last = new AtomicReference[Option[Drawn]](None)
    (page, current) =>
      for
        paneId <- paneOf(page.state)
        buffer <- bufferIn(page.state, paneId)
        if SkiaTextCaches.heldBy(caches.backendCaches) && current()
      do
        val lines = rowsOf(page, paneId)
        val rows  = lines.map(rowOf(page.state, buffer, _))
        val fresh = Drawn(page.codeFont, page.textFont, page.state.persisted.theme, Set.empty)
        val known = last.get.filter(_.copy(rows = Set.empty) == fresh).fold(Set.empty[Row])(_.rows)
        val drawn = drawRows(caches, page, paneId, rows.indices.filterNot(index => known(rows(index))), current)
        last.set(Some(fresh.copy(rows = rows.filter(known).toSet ++ drawn.map(rows))))

  private def paneOf(state: AppState): Option[PaneId] =
    state.persisted.focus match
      case Focus.EditorPane(paneId) => Some(paneId)
      case _                        => state.persisted.layout.activeEditorPaneId

  private def bufferIn(state: AppState, paneId: PaneId): Option[Buffer] =
    state.persisted.layout.editorPanes.get(paneId).flatMap(_.bufferId).flatMap(state.persisted.buffers.get)

  /** A pane in columns shows every column's rows, numbered on from one column to the next. */
  private def rowsOf(page: SceneAhead, paneId: PaneId): Vector[TextVisualLine] =
    val columns = page.scene.columnSnapshotsFor(paneId)
    if columns.nonEmpty then columns.flatMap(_.snapshot.visualLines)
    else page.scene.textSnapshots.get(paneId).fold(Vector.empty)(_.visualLines)

  private def rowOf(state: AppState, buffer: Buffer, line: TextVisualLine): Row =
    val tokens = state.semanticTokensAvailability(buffer.id) match
      case Some(SemanticTokensAvailability.Available(tokens)) if state.syntaxHighlightingEnabled =>
        tokens.onLine(line.bufferLine)
      case _ => Nil
    Row(line.text, tokens)

  /** Draws `wanted` of the pane's rows, a few at a time while `current`, and gives those it drew. */
  private def drawRows(
    caches: RenderCaches,
    page: SceneAhead,
    paneId: PaneId,
    wanted: IndexedSeq[Int],
    current: () => Boolean
  ): List[Int] =
    if wanted.isEmpty then Nil
    else
      val metrics = caches.cellMetricsOf(page.codeFont)
      ThrowawayDrawing.shaping(
        page.viewportSize,
        metrics,
        page.codeFont,
        SkiaTextCaches.of(caches.backendCaches),
        caches.surfaceText.styledFonts
      ) { surface =>
        val context = RenderContext(
          surface,
          page.scene.calculatedLayout,
          cursorVisible = false,
          codeFont = page.codeFont,
          textFont = page.textFont,
          uiFont = page.codeFont,
          cellMetrics = metrics,
          uiMetrics = metrics,
          caches = caches
        )
        val plan = onlyPane(RendererPaneSetup.prepareEditorPaneRenderPlan(page.state, context, page.scene), paneId)
        wanted
          .grouped(RowsAtOnce)
          .takeWhile(_ => current())
          .map { rows =>
            RendererPaneContent.renderEditorPanes(
              page.state,
              context,
              plan,
              Map(paneId -> rows.toSet),
              ChromeRepaint.Nothing,
              countsRows = false
            )
            rows
          }
          .toList
          .flatten
      }

  private def onlyPane(plan: EditorPaneRenderPlan, paneId: PaneId): EditorPaneRenderPlan =
    val workspace = plan.workspaceLayout
    plan.copy(workspaceLayout = workspace.copy(paneLayouts = workspace.paneLayouts.filter((id, _) => id == paneId)))
