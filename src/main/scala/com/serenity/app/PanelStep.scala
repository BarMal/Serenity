package com.serenity.app

import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage, SurfaceId}
import com.serenity.ui.renderer.{RendererFramePlanner, RendererLiftedPanel, SurfaceView}

/** What a paint shows, as far as the panels over the page go. */
final private[app] case class PanelScene(
    state: AppState,
    view: SurfaceView,
    display: RuntimeDisplayState.Snapshot,
    caches: RenderCaches
):

  /** The palette, or Settings, which opens in its place. */
  def palette: Option[SurfaceId] = state.commandPickerSurface.orElse(state.commandRunnerSurface).map(_.id)

  def alone(id: SurfaceId): RendererLiftedPanel =
    RendererLiftedPanel(
      id,
      state,
      view,
      display.codeFont,
      display.textFont,
      display.uiFont,
      display.uiMetrics,
      caches
    )

  /** Whether a panel can go on moving from `earlier` to this: nothing under it or over it has changed place. */
  def continues(earlier: PanelScene): Boolean =
    display == earlier.display && view.metrics == earlier.view.metrics && view.geometry == earlier.view.geometry &&
      state.runtime.modalStack.isEmpty && earlier.state.runtime.modalStack.isEmpty

/** What a paint does about the palette's animation. */
private[app] enum PanelStep:

  /** The page has every panel there is. */
  case AllOnPage

  /** The palette appears, or turns back on its way out. */
  case Appear(id: SurfaceId)

  /** It goes on moving, with new content if it is to `redraw`. */
  case Carry(id: SurfaceId, redraw: Boolean)

  /** The palette `id` of the frame before leaves. */
  case Leave(id: SurfaceId)

  /** It is still leaving, and the page no longer has it. */
  case LeaveOn

private[app] object PanelStep:

  def of(
    animates: Boolean,
    before: Option[PanelScene],
    now: PanelScene,
    lifted: Option[LiftedPanel],
    damage: Damage
  ): PanelStep =
    before.filter(earlier => animates && now.continues(earlier)).fold(AllOnPage) { earlier =>
      (lifted, now.palette) match
        case (None, Some(id)) if earlier.palette.isEmpty => Appear(id)
        case (None, None)                                => earlier.palette.fold(AllOnPage)(Leave(_))
        case (Some(panel), Some(id)) if panel.leaving    => Appear(id)
        case (Some(panel), Some(id)) if !panel.settled   => Carry(id, id != panel.id || redrawn(id, damage))
        case (Some(panel), None) if panel.leaving        => LeaveOn
        case (Some(panel), None)                         => Leave(panel.id)
        case _                                           => AllOnPage
    }

  private def redrawn(id: SurfaceId, damage: Damage): Boolean =
    RendererFramePlanner.panelDirtyCheck(damage)(id)
