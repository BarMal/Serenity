package com.serenity.ui.renderer

import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, SurfaceId}
import com.serenity.ui.layout.{CellMetrics, PixelRect, UiSceneSnapshot}

/** A floating panel by itself, as a frame that has it `lifted` ([[RendererFramePlanner.renderFrame]]) leaves it to be
  * shown some other way.
  */
final case class RendererLiftedPanel(
    id: SurfaceId,
    state: AppState,
    view: SurfaceView,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    uiMetrics: CellMetrics,
    caches: RenderCaches
):

  private def scene: UiSceneSnapshot =
    caches.authoritativeScene.forState(state, view.viewportSize, codeFont, textFont)

  /** The logical pixels it paints, or `None` while the frame shows no such panel. */
  def area: Option[PixelRect] =
    OverlayViewModel
      .fromState(state, scene, caches.tabBarMeasures)
      .all
      .find(_.surfaceId.contains(id))
      .map { overlay =>
        val geometry = view.geometry
        val window   = PixelRect(0, 0, geometry.logicalWidthPx, geometry.logicalHeightPx)
        PanelSite(
          id,
          overlay.rect,
          overlay.verticalOffsetRows,
          view.metrics,
          window,
          overlay,
          overlay.framePx(view.metrics)
        ).painted
      }

  def paint(surface: RenderSurface): Unit =
    val shown = scene
    val context = RenderContext(
      surface,
      shown.calculatedLayout,
      cursorVisible = false,
      None,
      codeFont,
      textFont,
      uiFont,
      view.metrics,
      uiMetrics,
      caches,
      Some(view.viewportSize)
    )
    RendererFloatingPanels.renderLifted(id, state, context, shown)
