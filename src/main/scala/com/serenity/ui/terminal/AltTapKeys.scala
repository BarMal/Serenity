package com.serenity.ui.terminal

import java.awt.event.{InputEvent, KeyEvent}

import com.serenity.input.AltTap.Input

/** What a Swing key event means to [[com.serenity.input.AltTap.step]]. */
object AltTapKeys:

  private val otherModifiers = InputEvent.CTRL_DOWN_MASK | InputEvent.SHIFT_DOWN_MASK | InputEvent.META_DOWN_MASK |
    InputEvent.ALT_GRAPH_DOWN_MASK

  /** A release of any key but Alt, and a typed character, mean nothing to a tap. */
  def inputOf(event: KeyEvent): Option[Input] =
    (event.getID, event.getKeyCode) match
      case (KeyEvent.KEY_PRESSED, KeyEvent.VK_ALT) =>
        Some(Input.AltDown(alone = (event.getModifiersEx & otherModifiers) == 0))
      case (KeyEvent.KEY_RELEASED, KeyEvent.VK_ALT) => Some(Input.AltUp)
      case (KeyEvent.KEY_PRESSED, _)                => Some(Input.OtherDown)
      case _                                        => None
