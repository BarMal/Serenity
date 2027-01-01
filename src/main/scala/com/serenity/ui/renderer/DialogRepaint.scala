package com.serenity.ui.renderer

import cats.syntax.semigroup.catsSyntaxSemigroup
import com.serenity.state.models.{AppState, Damage}

/** What a frame has to repaint because a dialog is open. A dialog is painted again in every frame, over a backdrop that
  * dims only what the frame repainted ([[RendererFloatingPanels.renderModalLayer]]).
  */
private[renderer] object DialogRepaint:

  /** `damage`, and every open dialog: its antialiased corners would be composited twice over a row the frame kept. */
  def withDialogs(state: AppState, damage: Damage): Damage =
    state.runtime.modalStack.foldLeft(damage)((all, dialog) => all |+| Damage.Surface(dialog.id))

  /** The line numbers repaint a neighbouring row's marker inside a band they keep. That is what the band holds already,
    * until a backdrop has dimmed it, so chrome is not kept then.
    */
  def keepsNoChrome(state: AppState): Boolean = state.runtime.modalStack.nonEmpty
