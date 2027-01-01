package com.serenity.ui.sdl

import java.lang.foreign.{FunctionDescriptor, Linker, MemorySegment, ValueLayout}
import java.lang.invoke.MethodHandles

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.testkit.SdlNativeTest
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a window drawing its own title bar asks of SDL, against the real library: its border taken away and given back,
  * a hit-test, and the window manager's menu. Run with `sbt sdlNativeTest`; see [[SdlGlWindowSpec]].
  */
@DoNotDiscover
class SdlWindowChromeNativeSpec extends AnyFlatSpec with Matchers:

  // Read apart from `assume`, which would print the whole environment into the log of a run without one.
  private val onWayland = sys.env.contains("WAYLAND_DISPLAY")

  private lazy val onX11 = sys.env.contains("DISPLAY") && sdl.videoDrivers.contains("x11")

  private lazy val sdl: Sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
    case Right(loaded) => loaded
    case Left(error)   => fail(s"libSDL3 did not load: ${error.describe}")

  // A hit-test that calls every point normal, living as long as the library.
  private lazy val normalEverywhere: MemorySegment =
    val answer = MethodHandles.dropArguments(
      MethodHandles.constant(Integer.TYPE, SdlLayouts.HitTest.Normal.id),
      0,
      classOf[MemorySegment],
      classOf[MemorySegment],
      classOf[MemorySegment]
    )
    val descriptor =
      FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.ADDRESS)
    Linker.nativeLinker().upcallStub(answer, descriptor, java.lang.foreign.Arena.global())

  private def onWindow[A](driver: String)(use: (Sdl, SdlWindow) => A): A =
    SdlGlWindow
      .open(sdl, SdlGlWindow.Settings("window chrome spec", 320, 240, Some(driver)))
      .evalMap(opened => IO.fromEither(opened.leftMap(error => new AssertionError(error.describe))))
      .use(window => window.onSdlThread(sdl => use(sdl, window.handle)))
      .timeout(30.seconds)
      .unsafeRunSync()

  private def borderless(sdl: Sdl, window: SdlWindow): Boolean =
    (sdl.windowFlags(window) & SdlLayouts.WindowBorderless) != 0L

  private def bordersAndHitTest(driver: String): Unit =
    val (taken, restored, installed, cleared) = onWindow(driver) { (sdl, window) =>
      val taken     = sdl.setWindowBordered(window, bordered = false).map(_ => borderless(sdl, window))
      val restored  = sdl.setWindowBordered(window, bordered = true).map(_ => borderless(sdl, window))
      val installed = sdl.setWindowHitTest(window, normalEverywhere)
      val cleared   = sdl.clearWindowHitTest(window)
      (taken, restored, installed, cleared)
    }
    taken shouldBe Right(true)
    restored shouldBe Right(false)
    installed shouldBe Right(())
    cleared shouldBe Right(())

  "An SDL window" should "refuse a hit-test on a driver that has none, with SDL's reason" taggedAs SdlNativeTest in {
    val refused = onWindow("offscreen")((sdl, window) => sdl.setWindowHitTest(window, normalEverywhere))
    refused.leftMap(_.describe) should matchPattern {
      case Left(reason: String) if reason.contains("SetWindowHitTest") =>
    }
  }

  it should "lose its border, get it back, and take a hit-test on a Wayland compositor" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to open a window on")
    bordersAndHitTest("wayland")
  }

  it should "lose its border, get it back, and take a hit-test on an X server" taggedAs SdlNativeTest in {
    assume(onX11, "no X server to open a window on")
    bordersAndHitTest("x11")
  }

  it should "ask a Wayland compositor for the window manager's menu" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to open a window on")
    onWindow("wayland")((sdl, window) => sdl.showWindowSystemMenu(window, 10, 10)) shouldBe Right(())
  }

  /** A window asked to be borderless, its flags once open, and what SDL refused while its control was made. */
  private def borderlessWindow(driver: String): (Long, List[SdlError]) =
    val refused = new java.util.concurrent.atomic.AtomicReference(List.empty[SdlError])
    SdlGlWindow
      .open(sdl, SdlGlWindow.Settings("borderless spec", 320, 240, Some(driver), borderless = true))
      .evalMap(opened => IO.fromEither(opened.leftMap(error => new AssertionError(error.describe))))
      .use { window =>
        for
          made <- SdlWindowControl.of(
            window,
            cells,
            error =>
              val _ = refused.updateAndGet(error :: _)
          )
          _     <- IO.fromEither(made.leftMap(error => new AssertionError(error.describe)))
          flags <- window.onSdlThread(_.windowFlags(window.handle))
        yield (flags, refused.get)
      }
      .timeout(30.seconds)
      .unsafeRunSync()

  private val cells = com.serenity.ui.layout.CellMetrics(charWidth = 10, lineHeight = 20, ascent = 15)

  "A window that draws its own title bar" should "open without a border and take its hit-test on a Wayland compositor" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to open a window on")
    val (flags, refused) = borderlessWindow("wayland")
    (flags & SdlLayouts.WindowBorderless) should not be 0L
    refused shouldBe empty
  }

  it should "open without a border and take its hit-test on an X server" taggedAs SdlNativeTest in {
    assume(onX11, "no X server to open a window on")
    val (flags, refused) = borderlessWindow("x11")
    (flags & SdlLayouts.WindowBorderless) should not be 0L
    refused shouldBe empty
  }

  it should "still open on a driver without hit-testing, which says so" taggedAs SdlNativeTest in {
    val (_, refused) = borderlessWindow("offscreen")
    refused.map(_.describe).mkString should include("SetWindowHitTest")
  }

  "A window on a Wayland compositor" should "give its display, surface and toplevel" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to open a window on")
    onWindow("wayland")((sdl, window) => sdl.waylandWindow(window)) should matchPattern {
      case Some(SdlChromeCalls.WaylandWindow(display, surface, toplevel))
          if display != 0L && surface != 0L && toplevel != 0L =>
    }
  }

  "A window on an X server" should "give no Wayland objects" taggedAs SdlNativeTest in {
    assume(onX11, "no X server to open a window on")
    onWindow("x11")((sdl, window) => sdl.waylandWindow(window)) shouldBe None
  }

  "A window on a Wayland compositor" should "find the libwayland-client SDL loaded, with the interfaces a seat of its own needs" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to open a window on")
    onWindow("wayland")((_, _) =>
      SdlWayland.open(java.lang.foreign.Arena.global()).map(_.interfaceNames)
    ) shouldBe Right(List("wl_registry", "wl_seat", "wl_pointer"))
  }

  // The registry's globals arrive as SDL pumps events, which it does between the tasks of its thread.
  private def settledSeats(window: SdlGlWindow, seats: SdlWaylandSeats): IO[(Int, Boolean)] =
    window
      .onSdlThread(_ => (seats.seatCount, seats.canMove))
      .flatMap(now => if now._1 > 0 then IO.pure(now) else IO.sleep(50.millis) *> settledSeats(window, seats))

  private def seatsOn(driver: String): Either[SdlError, Option[(Int, Boolean)]] =
    SdlGlWindow
      .open(sdl, SdlGlWindow.Settings("window chrome spec", 320, 240, Some(driver), borderless = true))
      .evalMap(opened => IO.fromEither(opened.leftMap(error => new AssertionError(error.describe))))
      .flatMap(window => SdlWaylandSeats.of(window).evalMap(_.traverse(_.traverse(settledSeats(window, _)))))
      .use(IO.pure)
      .timeout(30.seconds)
      .unsafeRunSync()

  it should "bind the compositor's seat beside SDL's, and let it go before the window; headless it has no pointer" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to open a window on")
    seatsOn("wayland") shouldBe Right(Some((1, false)))
  }

  "A borderless window on an X server" should "bind no seats of its own, as SDL moves it" taggedAs SdlNativeTest in {
    assume(onX11, "no X server to open a window on")
    seatsOn("x11") shouldBe Right(None)
  }
