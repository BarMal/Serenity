package com.serenity.ui.sdl

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*
import scala.sys.process.Process

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.config.PreferredWindowSize
import com.serenity.state.models.PointerShape
import com.serenity.testkit.{RecordingLogger, SdlNativeTest}
import com.serenity.ui.layout.{CellMetrics, PixelRect, ViewportSize}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** An SDL window's control against the real library, on the `offscreen` driver and, where there is one, a Wayland
  * compositor. Run with `sbt sdlNativeTest`; see [[SdlGlWindowSpec]].
  */
@DoNotDiscover
class SdlWindowControlNativeSpec extends AnyFlatSpec with Matchers:

  // Read apart from `assume`, which would print the whole environment into the log of a run without one.
  private val onWayland = sys.env.contains("WAYLAND_DISPLAY")

  private lazy val onX11 = sys.env.contains("DISPLAY") && sdl.videoDrivers.contains("x11")

  private lazy val sdl: Sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
    case Right(loaded) => loaded
    case Left(error)   => fail(s"libSDL3 did not load: ${error.describe}")

  private val cells = CellMetrics(charWidth = 10, lineHeight = 20, ascent = 15)

  /** Gives `use` the control of a new window, and what SDL refused while it ran beside its answer. */
  private def controlling[A](driver: String)(use: (SdlGlWindow, SdlWindowControl) => IO[A]): (A, List[SdlError]) =
    val refused = new AtomicReference(List.empty[SdlError])
    SdlGlWindow
      .open(sdl, SdlGlWindow.Settings("window control spec", 640, 480, Some(driver)))
      .evalMap(opened => IO.fromEither(opened.leftMap(error => new AssertionError(error.describe))))
      .use { window =>
        for
          made <- SdlWindowControl.of(
            window,
            cells,
            error =>
              val _ = refused.updateAndGet(error :: _)
          )
          control <- IO.fromEither(made.leftMap(error => new AssertionError(error.describe)))
          answer  <- use(window, control)
          _       <- window.onSdlThread(_ => ())
        yield (answer, refused.get)
      }
      .timeout(30.seconds)
      .unsafeRunSync()

  private def eventually[A](read: => Option[A]): IO[A] =
    IO(read).flatMap(_.fold(IO.sleep(5.millis) *> eventually(read))(IO.pure)).timeout(5.seconds)

  "The control of an SDL window" should "start at the size the window opened with" taggedAs SdlNativeTest in {
    val (size, refused) = controlling("offscreen")((_, control) => IO(control.currentPreferredWindowSize))
    size shouldBe PreferredWindowSize(640, 480)
    refused shouldBe empty
  }

  it should "resize the window and report it in cells" taggedAs SdlNativeTest in {
    val ((viewport, size), refused) = controlling("offscreen") { (window, control) =>
      for
        _        <- IO(control.resizeToPreferred(PreferredWindowSize(800, 600)))
        viewport <- eventually(control.doResizeIfNecessary())
        size     <- window.onSdlThread(_.windowSize(window.handle))
      yield (viewport, size)
    }
    viewport shouldBe ViewportSize(80, 30)
    size shouldBe Right((800, 600))
    refused shouldBe empty
  }

  it should "hand a close request to the callback" taggedAs SdlNativeTest in {
    val (asked, _) = controlling("offscreen") { (window, control) =>
      val seen = new AtomicReference(0)
      IO(control.setOnCloseRequested { () =>
        val _ = seen.updateAndGet(_ + 1)
      }) *>
        window.onSdlThread(_.pushQuit()) *> eventually(Option(seen.get).filter(_ > 0)) *>
        window.onSdlThread(_.pushQuit()) *> eventually(Option(seen.get).filter(_ > 1))
    }
    asked shouldBe 2
  }

  "The control of a window on a Wayland compositor" should "have everything it asks for accepted" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to open a window on")
    val (_, refused) = controlling("wayland") { (_, control) =>
      IO {
        control.setTitle("notes")
        PointerShape.values.foreach(control.updatePointerShape)
        control.textInputAt(PixelRect(10, 20, 2, 16))
        control.endInputMethodComposition()
        control.bringToFront()
        control.hide()
      }
    }
    refused shouldBe empty
  }

  it should "hand one close request to the callback for one close of the window" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to close a window on")
    // SDL follows the last window's close with a quit of its own unless told not to; both reach the callback.
    val (asked, _) = controlling("wayland") { (window, control) =>
      val seen = new AtomicReference(0)
      for
        _ <- IO(control.setOnCloseRequested { () =>
          val _ = seen.updateAndGet(_ + 1)
        })
        _ <- window.clearAndSwap(0f, 0f, 0f) *> IO.sleep(300.millis)
        _ <- IO.blocking(Process(List("swaymsg", "[app_id=serenity]", "kill")).!!)
        _ <- eventually(Option(seen.get).filter(_ > 0))
        _ <- IO.sleep(500.millis) *> window.onSdlThread(_ => ())
      yield seen.get
    }
    asked shouldBe 1
  }

  it should "have a surface of exactly the framebuffer's pixels, whatever scale the compositor asks for" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to open a window on")
    val (sizes, _) = controlling("wayland") { (window, control) =>
      List((641, 483), (802, 605), (1003, 607)).traverse { (width, height) =>
        for
          _      <- IO(control.resizeToPreferred(PreferredWindowSize(width, height)))
          _      <- window.clearAndSwap(0f, 0f, 0f)
          _      <- IO.sleep(300.millis)
          _      <- window.clearAndSwap(0f, 0f, 0f)
          pixels <- window.onSdlThread(_.windowSizeInPixels(window.handle))
          geometry = control.surface.geometry
        yield (Right((geometry.deviceWidthPx, geometry.deviceHeightPx)), pixels)
      }
    }
    sizes.foreach((surface, pixels) => surface shouldBe pixels)
  }

  it should "say where an X11 window is, and the frame around it" taggedAs SdlNativeTest in {
    assume(onX11, "no X server to open a window on")
    val (placed, refused) = controlling("x11") { (_, control) =>
      val seen = new AtomicReference(Option.empty[WindowBounds])
      IO(control.observeBounds(bounds => seen.set(Some(bounds)))) *> eventually(seen.get)
    }
    (placed.inner.width, placed.inner.height) shouldBe (640, 480)
    placed.outer.x should be <= placed.inner.x
    placed.outer.y should be <= placed.inner.y
    placed.outer.x + placed.outer.width should be >= placed.inner.x + placed.inner.width
    placed.outer.y + placed.outer.height should be >= placed.inner.y + placed.inner.height
    refused shouldBe empty
  }

  it should "show an icon on an X11 window" taggedAs SdlNativeTest in {
    assume(onX11, "no X server to open a window on")
    val (lines, refused) = controlling("x11") { (window, control) =>
      for
        _      <- IO(control.setIcon(SdlIcon(2, 1, IArray[Byte](-1, 0, 0, -1, 0, 0, -1, -1))))
        _      <- window.onSdlThread(_ => ())
        logger <- RecordingLogger.create
        _      <- control.reportFirstPaints(logger)
        lines  <- logger.messages
      yield lines
    }
    lines.map(_.split(' ').last) shouldBe Vector("icon=shown")
    refused shouldBe empty
  }

  // Sway tiles a Wayland window and so never maximises it; its X server does.
  it should "be maximised and restored on an X server, as SDL reports" taggedAs SdlNativeTest in {
    assume(onX11, "no X server to open a window on")
    val ((maximised, restored), refused) = controlling("x11") { (window, control) =>
      for
        _         <- window.clearAndSwap(0f, 0f, 0f) *> IO.sleep(300.millis)
        _         <- window.onSdlThread(_.maximizeWindow(window.handle))
        maximised <- eventually(Option.when(control.isMaximized)(true))
        _         <- window.onSdlThread(_.restoreWindow(window.handle))
        restored  <- eventually(Option.when(!control.isMaximized)(true))
      yield (maximised, restored)
    }
    (maximised, restored) shouldBe (true, true)
    refused shouldBe empty
  }
