package com.serenity.ui.tui

import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage}
import com.serenity.ui.layout.ViewportSize

/** The full frame a terminal session paints, for specs outside its package. */
object TuiFrames:

  def paint(state: AppState, surface: TerminalRenderSurface, size: ViewportSize, caches: RenderCaches): Unit =
    TuiRuntime.paintFrame(state, surface, size, cursorVisible = true, None, Damage.Everything, caches)
