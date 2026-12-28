package com.serenity.ui.terminal

import java.awt.Frame
import java.util.concurrent.atomic.AtomicReference
import javax.swing.{JComponent, JFrame, SwingUtilities}

import com.serenity.state.models.FullScreenRequest
import com.serenity.ui.host.WindowControl

/** Borderless full screen for the Swing window (#1999): `GraphicsDevice.setFullScreenWindow` with the display mode left
  * alone, which X11 hands to the window manager as its full-screen state. AWT keeps the windowed bounds and puts them
  * back on the way out; what is left to remember is whether the frame was maximized. The custom title bar, which is
  * part of the frame's content, is hidden while the frame fills the screen.
  */
trait SwingFullScreen extends WindowControl:

  import SwingFullScreen.{Placement, Step}

  /** The frame to fill the screen with, and the title bar it draws itself, if any. */
  protected def fullScreenParts: (JFrame, Option[JComponent])

  private val placement = new AtomicReference[Placement](Placement.Windowed)

  override def isFullScreen: Boolean = placement.get() != Placement.Windowed

  override def requestFullScreen(request: FullScreenRequest): Unit =
    SwingUtilities.invokeLater { () =>
      val (frame, titleBar) = fullScreenParts
      val device            = frame.getGraphicsConfiguration.getDevice
      val maximized         = (frame.getExtendedState & Frame.MAXIMIZED_BOTH) == Frame.MAXIMIZED_BOTH
      SwingFullScreen.plan(request, placement.get(), maximized).foreach {
        case Step.Enter(next) =>
          placement.set(next)
          titleBar.foreach(_.setVisible(false))
          device.setFullScreenWindow(frame)
        case Step.Leave(remaximize) =>
          placement.set(Placement.Windowed)
          device.setFullScreenWindow(null)
          titleBar.foreach(_.setVisible(true))
          if remaximize then frame.setExtendedState(frame.getExtendedState | Frame.MAXIMIZED_BOTH)
      }
    }

object SwingFullScreen:

  enum Placement:
    case Windowed
    case FullScreen(wasMaximized: Boolean)

  enum Step:
    case Enter(next: Placement.FullScreen)
    case Leave(remaximize: Boolean)

  /** What `request` asks of a window at `current`; none when it is already there. */
  def plan(request: FullScreenRequest, current: Placement, maximizedNow: Boolean): Option[Step] =
    (current, request.wantsFullScreen(current != Placement.Windowed)) match
      case (Placement.Windowed, true)                  => Some(Step.Enter(Placement.FullScreen(maximizedNow)))
      case (Placement.FullScreen(wasMaximized), false) => Some(Step.Leave(wasMaximized))
      case _                                           => None
