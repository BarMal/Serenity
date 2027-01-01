package com.serenity.ui.renderer

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.state.models.{Damage, SurfaceId, UiSurface}
import com.serenity.ui.layout.{BoundedRefCache, PixelRect}

/** Where each panel stood in the frame a screen last showed, so that a changed panel can be published as the pixels it
  * leaves and the pixels it takes.
  */
final private[renderer] class ScreenPanels(capacity: AtomicInteger):
  private val shown = new BoundedRefCache[ScreenIdentity, Map[SurfaceId, PanelSite]](capacity)

  /** What `sites` changes on `output`'s screen, which then shows them. */
  def exchange(output: Option[FrameOutput], sites: Map[SurfaceId, PanelSite]): ScreenPanelChange =
    val before = output.fold(Map.empty[SurfaceId, PanelSite])(value =>
      shown.modify(tracked =>
        (tracked.updated(value.screenToken, sites), tracked.getOrElse(value.screenToken, Map.empty))
      )
    )
    ScreenPanelChange(before, sites)

  def forget(screenToken: ScreenIdentity): Unit = shown.remove(screenToken)

final private[renderer] case class ScreenPanelChange(
    before: Map[SurfaceId, PanelSite],
    now: Map[SurfaceId, PanelSite]
):

  /** Whether the panels account for every surface `damage` names. A dialog does not: it dims the whole window. */
  def bounds(damage: Damage): Boolean =
    Damage.isBufferRowsOrChromeOnly(damage, id => before.contains(id) || now.contains(id))

  /** The tab strip and the menu bar are not among them: [[RendererRepaintRegion]] publishes those as the rects the
    * layout gives them, which need no margin.
    */
  def rects(damage: Damage): List[PixelRect] =
    (Damage.surfaceIds(damage) - UiSurface.TabBarSurfaceId - UiSurface.MenuBarSurfaceId).toList
      .flatMap(id => before.get(id).toList ++ now.get(id))
      .map(_.bounds)
      .distinct
