package com.serenity.ui.renderer

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.state.models.{Damage, SurfaceId, UiSurface}
import com.serenity.ui.layout.{BoundedRefCache, PixelRect}

/** Where each panel stood in the frame a screen last showed, so that a changed panel can be published as the pixels it
  * leaves and the pixels it takes.
  */
final private[renderer] class ScreenPanels(capacity: AtomicInteger):
  private val shown = new BoundedRefCache[ScreenIdentity, Map[SurfaceId, PixelRect]](capacity)

  /** What `sites` changes on `output`'s screen, which then shows them. The tab strip and the menu bar are published as
    * the rects the layout gives them ([[RendererRepaintRegion]]), which need no margin.
    */
  def exchange(output: Option[FrameOutput], sites: Map[SurfaceId, PanelSite]): ScreenPanelChange =
    val now = (sites -- ScreenPanels.placedByLayout).view.mapValues(_.bounds).toMap
    val before = output.fold(Map.empty[SurfaceId, PixelRect])(value =>
      shown.modify(tracked =>
        (tracked.updated(value.screenToken, now), tracked.getOrElse(value.screenToken, Map.empty))
      )
    )
    ScreenPanelChange(before, now)

  def forget(screenToken: ScreenIdentity): Unit = shown.remove(screenToken)

private[renderer] object ScreenPanels:
  private val placedByLayout: Set[SurfaceId] = Set(UiSurface.TabBarSurfaceId, UiSurface.MenuBarSurfaceId)

final private[renderer] case class ScreenPanelChange(
    before: Map[SurfaceId, PixelRect],
    now: Map[SurfaceId, PixelRect]
):

  /** Whether the panels account for every surface `damage` names. A dialog does not: it dims the whole window. */
  def bounds(damage: Damage): Boolean =
    Damage.isBufferRowsOrChromeOnly(damage, before.keySet ++ now.keySet)

  def rects(damage: Damage): List[PixelRect] =
    Damage.surfaceIds(damage).toList.flatMap(id => before.get(id).toList ++ now.get(id))
