package com.serenity.ui.terminal

import java.awt.im.InputMethodRequests
import java.util.concurrent.atomic.AtomicReference
import javax.swing.JPanel

import com.serenity.input.{ImeRequests, ImeRequestsHost}

/** A panel that answers the platform's input method from construction. X11 fixes who draws the pre-edit when the panel
  * takes focus, which happens as the window is shown and before any input handler exists: with no answer by then, the
  * first focus gets no inline pre-edit (#2349).
  */
abstract private[terminal] class ImeCanvas extends JPanel with ImeRequestsHost:

  private val requestsRef =
    new AtomicReference[InputMethodRequests](ImeRequests.forComponent(this, () => caretBounds, _ => ()))

  override def installInputMethodRequests(requests: InputMethodRequests): Unit = requestsRef.set(requests)

  override def getInputMethodRequests: InputMethodRequests = requestsRef.get()
