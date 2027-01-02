package com.serenity.ui.terminal

import java.awt.event.{ComponentAdapter, ComponentEvent}
import java.awt.{Frame, GraphicsEnvironment, Rectangle, Toolkit}
import java.util.concurrent.atomic.AtomicReference
import javax.swing.{JFrame, SwingUtilities}

import scala.util.Try

import com.serenity.config.PreferredWindowSize
import com.serenity.ui.host.{ScreenArea, WindowControl, WindowPlacement}

/** The Swing window's place and size, to reopen where it was (#3231). */
trait SwingWindowPlacing extends WindowControl:

  protected def placedFrame: JFrame

  private lazy val tracker = SwingPlacementTracker(placedFrame, () => isFullScreen)

  def currentPreferredWindowSize: PreferredWindowSize =
    val d = placedFrame.getSize
    PreferredWindowSize(d.width, d.height).normalized

  override def currentPlacement: Option[WindowPlacement] = tracker.current

  /** Puts the frame at `placement`, if any, and starts following its bounds: before it is shown, so its first place and
    * size are these and it does not open centred and then jump.
    */
  def placeAndFollow(placement: Option[WindowPlacement]): Unit = tracker.placeAndFollow(placement)

/** Follows a frame's bounds. The bounds it restores to are kept while it is neither maximized nor in full screen, so a
  * maximize the window manager makes, which no call here sees coming, still leaves them to save.
  */
final class SwingPlacementTracker(frame: JFrame, fullScreen: () => Boolean):

  private val restoredBounds = new AtomicReference[Option[Rectangle]](None)

  def current: Option[WindowPlacement] =
    restoredBounds.get().map(b => WindowPlacement(b.x, b.y, b.width, b.height, maximizedNow))

  def placeAndFollow(placement: Option[WindowPlacement]): Unit =
    SwingPlacementTracker.onEventDispatch { () =>
      placement.foreach { saved =>
        frame.setBounds(saved.x, saved.y, saved.width, saved.height)
        if saved.maximized then frame.setExtendedState(frame.getExtendedState | Frame.MAXIMIZED_BOTH)
      }
      restoredBounds.set(placement.map(saved => new Rectangle(saved.x, saved.y, saved.width, saved.height)))
      frame.addComponentListener(
        new ComponentAdapter:
          override def componentMoved(e: ComponentEvent): Unit   = remember()
          override def componentResized(e: ComponentEvent): Unit = remember()
      )
      if placement.isEmpty then remember()
    }

  private def remember(): Unit =
    if !maximizedNow && !fullScreen() then restoredBounds.set(Some(frame.getBounds))

  private def maximizedNow: Boolean = (frame.getExtendedState & Frame.MAXIMIZED_BOTH) == Frame.MAXIMIZED_BOTH

object SwingPlacementTracker:

  private def onEventDispatch(action: Runnable): Unit =
    if SwingUtilities.isEventDispatchThread then action.run() else SwingUtilities.invokeAndWait(action)

object SwingWindowPlacing:

  /** Gives a frame that is not yet displayable its first place: `saved`, set before the native window exists so it is
    * created there and has no earlier place for a toolkit without a window manager to hand back later; or, with none,
    * its preferred size, centred.
    */
  def placeNew(frame: JFrame, saved: Option[WindowPlacement]): Unit =
    saved match
      case Some(placement) => frame.setBounds(placement.x, placement.y, placement.width, placement.height)
      case None =>
        frame.pack()
        frame.setLocationRelativeTo(null)

  /** The part of each screen a window may use, the first being the default screen; none without a display. */
  def screenAreas(): List[ScreenArea] =
    if GraphicsEnvironment.isHeadless then Nil
    else
      val environment = GraphicsEnvironment.getLocalGraphicsEnvironment
      val default     = environment.getDefaultScreenDevice
      (default :: environment.getScreenDevices.toList.filterNot(_ == default)).map { device =>
        val configuration              = device.getDefaultConfiguration
        val bounds                     = configuration.getBounds
        val insets                     = Try(Toolkit.getDefaultToolkit.getScreenInsets(configuration)).toOption
        val (left, top, right, bottom) = insets.fold((0, 0, 0, 0))(i => (i.left, i.top, i.right, i.bottom))
        ScreenArea(bounds.x + left, bounds.y + top, bounds.width - left - right, bounds.height - top - bottom)
      }
