package com.serenity.app

import com.serenity.state.manager.{RenderCaches, SceneAhead}
import com.serenity.state.models.Focus
import com.serenity.ui.renderer.{ChromeRepaint, RenderContext, RendererPaneContent, RendererPaneSetup}
import com.serenity.ui.skia.{SkiaTextCaches, ThrowawayDrawing}

/** Shapes the text of a page laid out ahead by drawing its rows with the painter that will show them. Shaped text is
  * found by its exact stretch and font, which a row's styling decides, so anything else that worked them out would have
  * to agree with that painter on every style.
  */
object NextPageText:

  /** Enough that a pane's set-up is a small part of drawing them, few enough that a newer state is not kept waiting. */
  private val RowsAtOnce = 8

  /** Fills `caches` with the focused pane's text; nothing for an owner that measures none, as a terminal's does. */
  def warmer(caches: RenderCaches): SceneAhead.Warmer =
    (page, current) =>
      page.state.persisted.focus match
        case Focus.EditorPane(paneId) if caches.measurer.isDefined && current() =>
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
            val plan      = RendererPaneSetup.prepareEditorPaneRenderPlan(page.state, context, page.scene)
            val workspace = plan.workspaceLayout
            val focused = plan.copy(workspaceLayout =
              workspace.copy(paneLayouts = workspace.paneLayouts.filter((id, _) => id == paneId))
            )
            plan.recordSnapshots
              .get(paneId)
              .toList
              .flatMap(_.visualLines.indices.grouped(RowsAtOnce))
              .iterator
              .takeWhile(_ => current())
              .foreach(rows =>
                RendererPaneContent.renderEditorPanes(
                  page.state,
                  context,
                  focused,
                  Map(paneId -> rows.toSet),
                  ChromeRepaint.Nothing,
                  countsRows = false
                )
              )
          }
        case _ => ()
