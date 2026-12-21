package com.serenity.app

import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.renderer.{FrameSurfaceFactory, RenderTarget}

/** Paints the application's frames into a window. The render loop is written against this, not against the window's
  * [[RenderTarget]], so a window with another way of presenting a frame supplies its own.
  */
trait FramePainter:

  def paintFull(
    state: AppState,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    display: RuntimeDisplayState.Snapshot,
    damage: Damage,
    caches: RenderCaches,
    surfaces: FrameSurfaceFactory
  ): Unit

  /** Repaints only the cursor overlay, falling back to a whole frame when there is no base frame to paint it over. */
  def paintCursor(
    state: AppState,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    display: RuntimeDisplayState.Snapshot,
    damage: Damage,
    caches: RenderCaches,
    surfaces: FrameSurfaceFactory
  ): Unit

/** Paints into a [[RenderTarget]] the way the Swing window always has. */
final case class TargetFramePainter(target: RenderTarget) extends FramePainter:

  def paintFull(
    state: AppState,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    display: RuntimeDisplayState.Snapshot,
    damage: Damage,
    caches: RenderCaches,
    surfaces: FrameSurfaceFactory
  ): Unit =
    GuiFramePainting.paintFullFrame(state, cursorVisible, cursorColor, target, display, damage, caches, surfaces)

  def paintCursor(
    state: AppState,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    display: RuntimeDisplayState.Snapshot,
    damage: Damage,
    caches: RenderCaches,
    surfaces: FrameSurfaceFactory
  ): Unit =
    GuiFramePainting.paintCursorFrame(state, cursorVisible, cursorColor, target, display, damage, caches, surfaces)
