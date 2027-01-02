package com.serenity.ui.terminal

import java.awt.{Frame, GraphicsEnvironment}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import javax.swing.{JFrame, SwingUtilities}

import com.serenity.ui.host.WindowPlacement
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the Swing window saves of its place (#3231): the bounds it restores to, and whether it is maximized. Xvfb has
  * no window manager to maximize a frame, so these frames take the state they are given, as a window manager would.
  */
class SwingPlacementTrackerSpec extends AnyFlatSpec with Matchers:

  final private class ManagedFrame extends JFrame:
    private lazy val managedState               = new AtomicInteger(Frame.NORMAL)
    override def getExtendedState: Int          = managedState.get()
    override def setExtendedState(s: Int): Unit = managedState.set(s)

  private val saved = WindowPlacement(120, 90, 900, 600, maximized = false)

  /** Runs `change` on the event thread, then waits for the component events it posted to be delivered. */
  private def onEventThread(change: => Unit): Unit =
    SwingUtilities.invokeAndWait(() => change)
    SwingUtilities.invokeAndWait(() => ())
    SwingUtilities.invokeAndWait(() => ())

  private def withFrame[A](body: (ManagedFrame, AtomicBoolean, SwingPlacementTracker) => A): A =
    assume(!GraphicsEnvironment.isHeadless, "A frame needs a display")
    val frame      = new ManagedFrame
    val fullScreen = new AtomicBoolean(false)
    try body(frame, fullScreen, SwingPlacementTracker(frame, () => fullScreen.get()))
    finally SwingUtilities.invokeAndWait(() => frame.dispose())

  "A frame placed maximized" should "ask to be maximized and keep the bounds it restores to" in
    withFrame { (frame, _, tracker) =>
      tracker.placeAndFollow(Some(saved.copy(maximized = true)))

      (frame.getExtendedState & Frame.MAXIMIZED_BOTH) shouldBe Frame.MAXIMIZED_BOTH
      tracker.current shouldBe Some(saved.copy(maximized = true))
    }

  "A frame the window manager maximizes" should "still save the bounds it had before" in
    withFrame { (frame, _, tracker) =>
      tracker.placeAndFollow(Some(saved))
      onEventThread {
        frame.setExtendedState(Frame.MAXIMIZED_BOTH)
        frame.setBounds(0, 0, 1920, 1080)
      }

      tracker.current shouldBe Some(saved.copy(maximized = true))
    }

  it should "save where it was moved to once it is restored" in
    withFrame { (frame, _, tracker) =>
      tracker.placeAndFollow(Some(saved.copy(maximized = true)))
      onEventThread {
        frame.setExtendedState(Frame.NORMAL)
        frame.setBounds(50, 60, 800, 500)
      }

      tracker.current shouldBe Some(WindowPlacement(50, 60, 800, 500, maximized = false))
    }

  "A frame in full screen" should "save the bounds it will come back to, not the screen's" in
    withFrame { (frame, fullScreen, tracker) =>
      tracker.placeAndFollow(Some(saved))
      fullScreen.set(true)
      onEventThread(frame.setBounds(0, 0, 1920, 1080))

      tracker.current shouldBe Some(saved)
    }

  "A frame with nothing saved" should "save the place it opened at" in
    withFrame { (frame, _, tracker) =>
      onEventThread(frame.setBounds(30, 40, 700, 450))
      tracker.placeAndFollow(None)

      tracker.current shouldBe Some(WindowPlacement(30, 40, 700, 450, maximized = false))
    }
