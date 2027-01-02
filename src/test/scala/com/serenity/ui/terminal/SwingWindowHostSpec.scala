package com.serenity.ui.terminal

import java.awt.GraphicsEnvironment
import java.awt.event.MouseEvent
import java.util.Locale
import java.util.concurrent.{CompletableFuture, TimeUnit}
import javax.swing.SwingUtilities

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.command.CommandId
import com.serenity.command.menu.MenuDispatch
import com.serenity.config.{FileDialogMode, MenuBarMode, WindowChromeMode}
import com.serenity.diagnostics.FrameTimings
import com.serenity.input.{FileDropHandler, InputHandler, InputRouter}
import com.serenity.io.FileDialogSelection
import com.serenity.keystroke.events.{Escape, Event, InsertChar, PageDown}
import com.serenity.keystroke.translators.TextEntryTranslator
import com.serenity.testkit.DisplayExclusive
import com.serenity.ui.host.{InputSettings, WindowHost}
import com.serenity.ui.layout.CellMetrics
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The Swing window as the host the application is written against: one window answers for painting and for control. */
class SwingWindowHostSpec extends AnyFlatSpec with Matchers:

  private def withHost[A](use: SwingWindowHost => A): A =
    assume(!GraphicsEnvironment.isHeadless, "A Swing window needs a display")
    DisplayExclusive:
      SwingWindowHost
        .resource(
          SwingWindow.DefaultMetrics,
          SwingWindow.DefaultMetrics,
          WindowChromeMode.Auto,
          None,
          FrameTimings(),
          "host spec"
        )
        .use(host => IO(use(host)))
        .unsafeRunSync()

  /** A real window's stream can carry pointer moves the test did not make, so the typed character is the first
    * `InsertChar`, not the first event.
    */
  private def firstTyped(handler: InputHandler[IO]): Option[List[Event]] =
    handler.eventStream.filter(_.isInstanceOf[InsertChar]).take(1L).compile.toList.unsafeRunTimed(10.seconds)

  "SwingWindowHost" should "serve one window as both the render target and the control" in
    withHost(host => host.target should be theSameInstanceAs host.control)

  it should "report the window's metrics and viewport through the render target" in
    withHost { host =>
      host.target.metrics shouldBe SwingWindow.DefaultMetrics
      host.target.viewportSize.width should be > 0
    }

  // X11 decides as the canvas takes focus whether it draws pre-edit itself, and the window is shown before the input
  // handler exists, so an answer that only came with the handler left the first focus without inline pre-edit (#2349).
  it should "answer the input method from the moment the window is shown, before any input handler" in {
    assume(!GraphicsEnvironment.isHeadless, "A Swing window needs a display")
    DisplayExclusive:
      SwingWindow
        .resource(title = "input method spec")
        .use(window => IO(Option(window.canvas.getInputMethodRequests) should not be empty))
        .unsafeRunSync()
  }

  it should "show the surface it paints on as its view" in
    withHost(host => host.view should be theSameInstanceAs host.target)

  it should "offer dialogs of its own" in
    withHost { host =>
      host.fileDialog(FileDialogSelection.decide(FileDialogMode.Swing, "Linux", false)) should not be empty
    }

  it should "run a task on the event thread it names" in
    withHost { host =>
      val ranOn = new CompletableFuture[Boolean]()
      host.eventThread(() =>
        val _ = ranOn.complete(SwingUtilities.isEventDispatchThread)
      )
      ranOn.get(10, TimeUnit.SECONDS) shouldBe true
    }

  it should "say which windows AWT still holds, for a quit that does not finish" in
    withHost { host =>
      val lines = host.shutdownState("after 8 s")
      lines.head should startWith("[SHUTDOWN] awt after 8 s: ")
      lines.exists(line => line.contains("JFrame") && line.contains("displayable=true")) shouldBe true
    }

  it should "offer no menu bar when the mode is hidden" in
    withHost(host => host.menus(MenuBarMode.Hidden) shouldBe empty)

  it should "offer a menu bar on every system but macOS, which has its own" in {
    val onMac = System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("mac")
    withHost(host => host.menus(MenuBarMode.Visible).isDefined shouldBe !onMac)
  }

  it should "take a file-drop handler through the control, not only on the Swing window" in
    withHost(host => noException should be thrownBy host.control.installFileDrop(FileDropHandler(_ => (), _ => ())))

  it should "still queue the typed character when a pointer move reaches the stream first" in
    withHost { host =>
      val router  = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
      val metrics = () => CellMetrics(8, 16, 13)
      val handler =
        host.inputHandler(router, InputSettings(metrics, metrics, () => 3, FrameTimings(), None)).unsafeRunSync()
      val canvas = host.control match
        case window: SwingWindow => window.canvas
        case other               => fail(s"expected a SwingWindow, got $other")

      canvas.getMouseMotionListeners.foreach(
        _.mouseMoved(MouseEvent(canvas, MouseEvent.MOUSE_MOVED, 1L, 0, 8, 16, 0, false))
      )
      host.typeCharacter('a').unsafeRunSync()

      firstTyped(handler) shouldBe Some(List(InsertChar('a')))
    }

  it should "queue a typed character into the input handler it built, for the start-up probe" in
    withHost { host =>
      val router  = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
      val metrics = () => CellMetrics(8, 16, 13)
      val handler =
        host.inputHandler(router, InputSettings(metrics, metrics, () => 3, FrameTimings(), None)).unsafeRunSync()

      host.typeCharacter('a').unsafeRunSync()

      firstTyped(handler) shouldBe Some(List(InsertChar('a')))
    }

  private def handlerOf(host: WindowHost): InputHandler[IO] =
    val router  = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()
    val metrics = () => CellMetrics(8, 16, 13)
    host.inputHandler(router, InputSettings(metrics, metrics, () => 3, FrameTimings(), None)).unsafeRunSync()

  private def firstEvent(handler: InputHandler[IO], wanted: Event): Option[List[Event]] =
    handler.eventStream.filter(_ == wanted).take(1L).compile.toList.unsafeRunTimed(10.seconds)

  it should "queue a page-down key into the input handler it built, for the renderer trial" in
    withHost { host =>
      val handler = handlerOf(host)
      host.pressPageDown.unsafeRunSync()
      firstEvent(handler, PageDown) shouldBe Some(List(PageDown))
    }

  it should "queue the toggle-theme command into the input handler it built, for the renderer trial" in
    withHost { host =>
      val handler = handlerOf(host)
      val toggle  = MenuDispatch.eventFor(CommandId("toggle-theme"))
      host.toggleTheme.unsafeRunSync()
      firstEvent(handler, toggle) shouldBe Some(List(toggle))
    }

  it should "queue an escape key into the input handler it built, to dismiss the notice a safe-mode start shows" in
    withHost { host =>
      val handler = handlerOf(host)
      host.pressEscape.unsafeRunSync()
      firstEvent(handler, Escape) shouldBe Some(List(Escape))
    }
