package com.serenity.app

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import com.serenity.PersistedFrameFixture
import com.serenity.config.{FileDialogMode, MenuBarMode, PreferredWindowSize}
import com.serenity.diagnostics.FrameTimings
import com.serenity.frontend.FrontendRuntime
import com.serenity.input.{InputHandler, InputRouter}
import com.serenity.io.FileDialogSelection
import com.serenity.keystroke.events.{Escape, Event, InsertChar, MenuBarDrawnInApp, PageDown}
import com.serenity.keystroke.translators.TextEntryTranslator
import com.serenity.state.models.{CursorPosition, Damage}
import com.serenity.testkit.{RecordingLogger, SdlNativeTest, TestMeasure}
import com.serenity.ui.host.InputSettings
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.sdl.{Sdl, SdlGlWindow}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The SDL window as the application runs in it (#2380): its host and its painter over one real window, on SDL's
  * `offscreen` driver and, where there is one, a Wayland compositor. Run with `sbt sdlNativeTest`.
  */
@DoNotDiscover
class SdlGuiWindowNativeSpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  // Read apart from `assume`, which would print the whole environment into the log of a run without one.
  private val onWayland = sys.env.contains("WAYLAND_DISPLAY")

  private lazy val sdl: Sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
    case Right(loaded) => loaded
    case Left(error)   => fail(s"libSDL3 did not load: ${error.describe}")

  private val display =
    RuntimeDisplayState.Snapshot(
      codeFont,
      textFont,
      uiFont,
      cellMetrics,
      cellMetrics,
      cellMetrics
    )

  /** Gives `use` a new window, and what the window reported while it ran beside its answer. */
  private def withWindow[A](driver: String = "offscreen")(use: GuiWindow => IO[A]): (A, Vector[String]) =
    val reported = new AtomicReference(Vector.empty[String])
    SdlGuiWindow
      .open(
        sdl,
        SdlGlWindow.Settings("host spec", 640, 480, Some(driver)),
        cellMetrics,
        reason =>
          val _ = reported.updateAndGet(_ :+ reason)
        ,
        FrameTimings(),
        _ => ()
      )
      .evalMap(opened => IO.fromEither(opened.leftMap(error => new AssertionError(error.describe))))
      .use(use)
      .timeout(30.seconds)
      .map(answer => (answer, reported.get))
      .unsafeRunSync()

  private def paint(window: GuiWindow): IO[Unit] =
    IO.blocking(
      window.painter.paintFull(
        stateOf("hello\nworld", CursorPosition(0, 2), dirty = false),
        cursorVisible = true,
        None,
        display,
        Damage.Everything,
        TestMeasure.renderCaches()
      )
    )

  private def handlerOf(window: GuiWindow): IO[InputHandler[IO]] =
    InputRouter
      .create[IO, Event](new TextEntryTranslator)
      .flatMap(
        window.host.inputHandler(_, InputSettings(() => cellMetrics, () => cellMetrics, () => 3, FrameTimings(), None))
      )

  private def eventsFrom(window: GuiWindow, asked: IO[Unit], count: Long): IO[List[Event]] =
    handlerOf(window).flatMap { handler =>
      val typed = handler.eventStream.filter {
        case _: InsertChar | PageDown | Escape => true
        case _                                 => false
      }
      asked *> typed.take(count).compile.toList
    }

  private def eventually[A](read: => Option[A]): IO[A] =
    IO(read).flatMap(_.fold(IO.sleep(5.millis) *> eventually(read))(IO.pure)).timeout(5.seconds)

  "The SDL window" should "show the size it opened with, in the cells it was given" taggedAs SdlNativeTest in {
    val (view, reported) = withWindow()(window => IO(window.host.view))
    view.metrics shouldBe cellMetrics
    view.viewportSize shouldBe cellMetrics.viewportSize(640, 480)
    reported shouldBe empty
  }

  it should "paint frames before and after it is resized" taggedAs SdlNativeTest in {
    val (viewport, reported) = withWindow() { window =>
      for
        _        <- paint(window)
        _        <- IO(window.host.control.resizeToPreferred(PreferredWindowSize(800, 600)))
        viewport <- eventually(window.host.control.doResizeIfNecessary())
        _        <- paint(window)
      yield viewport
    }
    viewport shouldBe cellMetrics.viewportSize(800, 600)
    reported shouldBe empty
  }

  it should "take the keys the start-up probe and the renderer trial inject as if they were typed" taggedAs SdlNativeTest in {
    val (events, _) = withWindow() { window =>
      eventsFrom(window, window.host.typeCharacter('a') *> window.host.pressPageDown *> window.host.pressEscape, 3)
    }
    events shouldBe List(InsertChar('a'), PageDown, Escape)
  }

  it should "take a key the renderer trial sends while the window is busy without waiting for it, as real input arrives" taggedAs SdlNativeTest in {
    val (events, _) = withWindow() { window =>
      val busy = new java.util.concurrent.CountDownLatch(1)
      eventsFrom(
        window,
        IO(window.host.eventThread(() => busy.await())) *>
          (window.host.typeCharacter('a') *> window.host.pressPageDown)
            .timeout(5.seconds)
            .guarantee(IO(busy.countDown())),
        2
      )
    }
    events shouldBe List(InsertChar('a'), PageDown)
  }

  it should "have no menu bar of its own, so the application draws one, and offer SDL's file dialogs" taggedAs SdlNativeTest in {
    val ((sent, dialog), _) = withWindow() { window =>
      for
        events <- IO.ref(List.empty[Event])
        host = FrontendRuntime.MenuHost(IO.never, _ => (), event => events.update(_ :+ event))
        _   <- MenuBarMode.values.toList.flatMap(window.host.menus).traverse_(open => open(host).use_)
        all <- events.get
      yield (all, window.host.fileDialog(FileDialogSelection.decide(FileDialogMode.Native, "Linux", true)))
    }
    sent shouldBe List.fill(MenuBarMode.values.length)(MenuBarDrawnInApp)
    dialog should not be empty
  }

  it should "run a task on the thread its events come from" taggedAs SdlNativeTest in {
    val (name, _) = withWindow() { window =>
      Deferred[IO, String].flatMap { ranOn =>
        IO(window.host.eventThread { () =>
          val _ = ranOn.complete(Thread.currentThread.getName).unsafeRunSync()
        }) *> ranOn.get
      }
    }
    name shouldBe "serenity-sdl"
  }

  it should "say what its thread is doing, for a quit that does not finish" taggedAs SdlNativeTest in {
    val (lines, _) = withWindow()(window => paint(window) *> IO(window.host.shutdownState("after 8 s")))
    lines.head should startWith("[SHUTDOWN] sdl after 8 s: serenity-sdl ")
  }

  it should "say why it cannot be opened, and leave nothing behind" taggedAs SdlNativeTest in {
    val settings = SdlGlWindow.Settings("host spec", 640, 480, Some("no such driver"))
    val refused =
      SdlGuiWindow.open(sdl, settings, cellMetrics, _ => (), FrameTimings(), _ => ()).use(IO.pure).unsafeRunSync()
    refused.left.map(_.describe).left.getOrElse("opened") should include("SDL_Init")
    withWindow()(window => IO(window.host.view.viewportSize))._1 shouldBe a[ViewportSize]
  }

  it should "say in the log what it is drawn with, once it shows a frame" taggedAs SdlNativeTest in {
    val (lines, _) = withWindow() { window =>
      RecordingLogger.create.flatMap(logger =>
        paint(window) *> window.host.control.reportFirstPaints(logger) *> logger.messages
      )
    }
    lines should have size 1
    lines.head should fullyMatch regex
      """info \[WINDOW\] host=sdl3 window=640x480px scale=1\.0 swap_interval=1 render_thread=(shared|separate) driver=offscreen renderer=.*"""
  }

  "The SDL window on a Wayland compositor" should "paint and take keys" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to open a window on")
    val (events, reported) = withWindow("wayland") { window =>
      paint(window) *> eventsFrom(window, window.host.typeCharacter('a'), 1) <* paint(window)
    }
    events shouldBe List(InsertChar('a'))
    reported shouldBe empty
  }
