package com.serenity.perf

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.testkit.SdlNativeTest
import com.serenity.ui.sdl.SdlGlWindow
import com.serenity.ui.skia.SkiaGlWindowFixture
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The fullscreen calls the present benchmark makes from the test, on the `offscreen` driver, through
  * `sbt sdlNativeTest`.
  */
@DoNotDiscover
class SdlPresentWindowNativeSpec extends AnyFlatSpec with Matchers with SkiaGlWindowFixture:

  "FullscreenCalls" should "make the window as large as the display it is on" taggedAs SdlNativeTest in {
    val calls = SdlPresentWindow.FullscreenCalls.load(sys.props.toMap).fold(fail(_), identity)
    val (entered, pixels, display) = onWindow { window =>
      for
        before  <- window.pixelSize
        entered <- window.onSdlThread(_ => calls.enter(window.handle))
        pixels  <- SdlPresentWindow.settledPixels(window, 5, 100, 20.millis, awayFrom = Some(before))
        display <- window.onSdlThread(_ => calls.displaySize(window.handle))
        scale   <- window.deviceScale
      yield (entered, pixels, display.map(shown => (shown, scale)))
    }

    entered shouldBe true
    val (shown, scale) = display.getOrElse(fail("SDL gave no display size"))
    shown.logicalWidth should be > 0
    shown.density should be > 0.0
    pixels shouldBe (math.round(shown.logicalWidth * scale).toInt, math.round(shown.logicalHeight * scale).toInt)
  }

  // A tiling compositor sizes the window's tile once its first frame is on screen, not when it is created (sway).
  "A granted window" should "be read at the size the compositor gives it, not the size it was created with" taggedAs SdlNativeTest in {
    assume(sys.env.get("WAYLAND_DISPLAY").isDefined, "no Wayland compositor to give the window a size")
    val created = (640, 480)
    val (read, shown) = SdlGlWindow
      .open(sdl, SdlGlWindow.Settings("granted window spec", created._1, created._2, Some("wayland")))
      .use {
        case Left(error) => IO.raiseError(new AssertionError(s"no GL window: ${error.describe}"))
        case Right(window) =>
          for
            _     <- SkiaGlPresentBenchmarks.arrange(window, WindowRequest.Granted)
            read  <- window.pixelSize
            _     <- window.clearAndSwap(0.0f, 0.0f, 0.0f) >> IO.sleep(1.second)
            shown <- window.pixelSize
          yield (read, shown)
      }
      .unsafeRunSync()

    shown should not be created
    read shouldBe shown
  }
