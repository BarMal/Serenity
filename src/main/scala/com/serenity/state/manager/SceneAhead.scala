package com.serenity.state.manager

import com.serenity.state.models.AppState
import com.serenity.ui.layout.{UiSceneSnapshot, ViewportSize}
import com.serenity.ui.renderer.FontSpec

/** A scene laid out before any frame asked for it, and what the frame that shows it will draw with. */
final case class SceneAhead(
    state: AppState,
    scene: UiSceneSnapshot,
    viewportSize: ViewportSize,
    codeFont: FontSpec,
    textFont: FontSpec
)

object SceneAhead:

  /** Further work on a scene laid out ahead, given up between steps once `current` says a newer state was committed. */
  type Warmer = (page: SceneAhead, current: () => Boolean) => Unit

  val leaveAsLaidOut: Warmer = (_, _) => ()
