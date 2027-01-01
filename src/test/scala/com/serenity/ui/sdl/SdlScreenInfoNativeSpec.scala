package com.serenity.ui.sdl

import cats.effect.unsafe.implicits.global
import com.serenity.testkit.SdlNativeTest
import com.serenity.ui.display.DisplayScale
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The screen SDL reports, on the headless sway `ci/sdl3/with-sway.sh` starts with one 1920x1080 output at scale 1. Run
  * with `sbt sdlNativeTest`.
  */
@DoNotDiscover
class SdlScreenInfoNativeSpec extends AnyFlatSpec with Matchers:

  // Read apart from `assume`, which would print the whole environment into the log of a run without one.
  private val onWayland = sys.env.contains("WAYLAND_DISPLAY")

  private lazy val sdl: Sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
    case Right(loaded) => loaded
    case Left(error)   => fail(s"libSDL3 did not load: ${error.describe}")

  "SDL's screen" should "be the compositor's output, at its scale" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to ask")
    val screen = SdlScreenInfo(sdl, Some("wayland")).defaultScreen.unsafeRunSync()
    screen.map(found => (found.width, found.height, found.scale)) shouldBe Some((1920, 1080, DisplayScale.One))
  }

  it should "be what the SDL render benchmark sizes its windows by" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to ask")
    val screen = SdlBenchmarkWindows(sdl, swapInterval = 0, videoDriver = Some("wayland")).screens.defaultScreen
    screen.unsafeRunSync().map(found => (found.width, found.height)) shouldBe Some((1920, 1080))
  }
