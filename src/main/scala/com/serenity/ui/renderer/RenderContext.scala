package com.serenity.ui.renderer

import com.serenity.state.models.*
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*

/** Everything a paint step needs that is neither `AppState` nor scene geometry: the surface being painted, the resolved
  * layout, the three fonts and their metrics, the per-frame cursor state, and this frame's owner-scoped render caches.
  * Threaded through every renderer in this package, so it lives on its own rather than belonging to any one of them.
  *
  * `caches` defaults to a freshly constructed [[com.serenity.state.manager.RenderCaches]] only so existing test
  * fixtures that build a `RenderContext` directly (and don't care about cache identity/sharing) keep compiling without
  * naming one explicitly -- every production render entry point supplies its owning [[StateManager]]'s single instance
  * instead (issue #1677), never this default.
  *
  * `lifted` are the floating panels this frame leaves out, as they are shown over it instead: see
  * [[RendererFramePlanner.renderFrame]].
  */
final case class RenderContext(
    surface: RenderSurface,
    layout: CalculatedLayout,
    cursorVisible: Boolean = true,
    cursorColorOverride: Option[RenderColor] = None,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    caches: com.serenity.state.manager.RenderCaches = com.serenity.state.manager.RenderCaches.create(),
    window: Option[ViewportSize] = None,
    lifted: Set[SurfaceId] = Set.empty
):

  /** The whole window in cells, which a layer or bounded surface drawing part of it cannot say: what chrome corners
    * measure "against the window's edge" from.
    */
  def windowSize(state: AppState): ViewportSize =
    window
      .orElse(state.runtime.viewportSize)
      .getOrElse(ViewportSize(surface.viewportWidth, surface.viewportHeight))

  /** What the text a measuring surface draws is measured with: the owner's measurer. None on a surface that measures
    * nothing (a terminal is on the cell grid), or an owner that has none.
    */
  def textMeasurer: Option[com.serenity.ui.layout.TextMeasurer] =
    if surface.text.measuresText then caches.measurer else None

  def fontForRole(role: TypographyRole): FontSpec =
    role match
      case TypographyRole.Code            => codeFont
      case TypographyRole.Prose           => textFont
      case TypographyRole.MarkdownSource  => textFont
      case TypographyRole.MarkdownPreview => textFont
      case TypographyRole.Ui              => uiFont
      case TypographyRole.Mixed           => textFont

  def fontForBuffer(buffer: Buffer): FontSpec =
    fontForRole(buffer.typographyRole)
