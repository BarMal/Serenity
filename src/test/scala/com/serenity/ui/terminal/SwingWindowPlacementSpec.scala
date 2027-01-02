package com.serenity.ui.terminal

import java.awt.{Frame, GraphicsEnvironment, Rectangle}
import javax.swing.SwingUtilities

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.config.WindowChromeMode
import com.serenity.testkit.DisplayExclusive
import com.serenity.ui.host.{WindowControl, WindowPlacement, WindowPlacementStore}
import com.serenity.ui.layout.CellMetrics
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.{Millis, Seconds, Span}

/** The Swing window reopens where it was closed (#3231): the host reads the placement file before the window is shown,
  * so its first place and size are the saved ones, and writes the window's placement back when it is released. Under
  * Xvfb there is no window manager to move or maximize it, so what is asked for is what the frame gets; maximizing is
  * pinned in SwingPlacementTrackerSpec.
  */
class SwingWindowPlacementSpec extends AnyFlatSpec with Matchers with Eventually:

  implicit override val patienceConfig: PatienceConfig =
    PatienceConfig(timeout = Span(5, Seconds), interval = Span(20, Millis))

  private val metrics = CellMetrics(8, 16, 12)
  private val saved   = WindowPlacement(120, 90, 900, 600, maximized = false)

  /** Runs `body` with the window a host opened over `store`, and its frame, then releases the host. */
  private def withHost[A](store: WindowPlacementStore)(body: (WindowControl, Frame) => A): A =
    assume(!GraphicsEnvironment.isHeadless, "A window needs a display")
    DisplayExclusive {
      // A title no other window in this JVM has had: a disposed frame stays listed under its title until collected.
      val title = s"Serenity placement spec ${java.util.UUID.randomUUID()}"
      SwingWindowHost
        .resource(
          metrics,
          metrics,
          WindowChromeMode.Auto,
          None,
          com.serenity.diagnostics.FrameTimings(),
          title,
          placements = Some(store)
        )
        .use { host =>
          cats.effect.IO.blocking {
            val frame = Frame.getFrames.find(f => f.getTitle == title && f.isDisplayable).getOrElse(fail("no window"))
            eventually(frame.isShowing shouldBe true)
            body(host.control, frame)
          }
        }
        .unsafeRunSync()
    }

  private def boundsOf(frame: Frame): Rectangle =
    val bounds = new java.util.concurrent.atomic.AtomicReference[Rectangle]()
    SwingUtilities.invokeAndWait(() => bounds.set(frame.getBounds))
    bounds.get()

  private def store(name: String): WindowPlacementStore =
    WindowPlacementStore(TestTemp.directory(name).resolve("window.json"))

  "A Swing window" should "open at the place and size it was saved at" in {
    val placements = store("swing-placement-open")
    placements.write(saved).unsafeRunSync()

    withHost(placements) { (control, frame) =>
      eventually(boundsOf(frame) shouldBe new Rectangle(120, 90, 900, 600))
      eventually(control.currentPlacement shouldBe Some(saved))
    }
  }

  it should "write its placement back when it closes" in {
    // The window is not moved here: with no window manager the toolkit can hand a new frame its first place back after
    // a move (see SwingWindowResizeSpec). What a move records is pinned in SwingPlacementTrackerSpec; this pins that the
    // placement the window holds is what its release writes.
    val placements = store("swing-placement-close")
    val elsewhere  = WindowPlacement(300, 200, 1000, 700, maximized = false)
    placements.write(saved).unsafeRunSync()

    withHost(placements) { (control, frame) =>
      eventually(boundsOf(frame) shouldBe new Rectangle(120, 90, 900, 600))
      eventually(control.currentPlacement shouldBe Some(saved))
      placements.write(elsewhere).unsafeRunSync()
    }

    placements.readBlocking() shouldBe Some(saved)
  }

  it should "open where it always has when nothing was saved, and save its place when it closes" in {
    val placements = store("swing-placement-first")

    withHost(placements)((control, _) => eventually(control.currentPlacement.isDefined shouldBe true))

    placements.readBlocking().map(_.maximized) shouldBe Some(false)
  }

  // Packing made the native window at (0,0) and centring moved it, before the saved place was set; with no window
  // manager the toolkit could hand either place back after it, and the window then saved that (#3231).
  "A Swing window given a saved place" should "have that place before it has a native window" in {
    assume(!GraphicsEnvironment.isHeadless, "A window needs a display")
    DisplayExclusive {
      val title = s"Serenity placement spec ${java.util.UUID.randomUUID()}"
      val window = new SwingWindow(
        new java.awt.Dimension(1024, 768),
        metrics,
        WindowChromeMode.Auto,
        metrics,
        windowTitle = title,
        initialPlacement = Some(saved)
      )
      try
        val frame = Frame.getFrames.find(_.getTitle == title).getOrElse(fail("no window"))
        (frame.isDisplayable, frame.getBounds) shouldBe (false, new Rectangle(120, 90, 900, 600))
      finally window.stop()
    }
  }
