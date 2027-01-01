package com.serenity.ui.sdl

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.app.{TrialHost, TrialWindowSize}
import com.serenity.command.CommandId
import com.serenity.command.menu.MenuDispatch
import com.serenity.diagnostics.FrameTimings
import com.serenity.input.InputRouter
import com.serenity.keystroke.events.Event
import com.serenity.keystroke.translators.TextEntryTranslator
import com.serenity.testkit.SdlNativeTest
import com.serenity.ui.host.InputSettings
import com.serenity.ui.layout.CellMetrics
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The renderer trial's hold on an SDL window (#2660 J), against the real library on the `offscreen` driver, which
  * takes the sizes it is asked for. The trial itself is host-neutral and specified in RendererTrialSetupSpec; this is
  * what the SDL window gives it. Run with `sbt sdlNativeTest`; see [[SdlGlWindowSpec]].
  */
@DoNotDiscover
class SdlTrialHostNativeSpec extends AnyFlatSpec with Matchers:

  private val cells = CellMetrics(charWidth = 10, lineHeight = 20, ascent = 15)

  private lazy val sdl: Sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
    case Right(loaded) => loaded
    case Left(error)   => fail(s"libSDL3 did not load: ${error.describe}")

  private def withTrial[A](use: (SdlGlWindow, SdlWindowHost, TrialHost) => IO[A]): A =
    SdlGlWindow
      .open(sdl, SdlGlWindow.Settings("trial host spec", 640, 480, Some("offscreen")))
      .evalMap(opened => IO.fromEither(opened.leftMap(error => new AssertionError(error.describe))))
      .use { window =>
        for
          made    <- SdlWindowControl.of(window, cells, _ => ())
          control <- IO.fromEither(made.leftMap(error => new AssertionError(error.describe)))
          host    <- SdlWindowHost(window, control)
          trial   <- IO.fromOption(host.trial)(new AssertionError("the SDL window offers no trial"))
          answer  <- use(window, host, trial)
        yield answer
      }
      .timeout(30.seconds)
      .unsafeRunSync()

  private def settledWidth(host: SdlWindowHost): IO[Int] =
    IO.sleep(300.millis) *> IO(host.control.currentPreferredWindowSize.width)

  "An SDL window" should "offer the trial its window, timed by the app's own stamps as its screen is not read" taggedAs SdlNativeTest in {
    val (screen, api, device, scale, pixels) = withTrial { (_, _, trial) =>
      (trial.renderApi, trial.device, trial.canvasPixels).mapN((api, device, pixels) =>
        (trial.pixelScreen.isDefined, api, device, trial.scale, pixels)
      )
    }
    screen shouldBe false
    api shouldBe Some("OPENGL")
    device.exists(_.nonEmpty) shouldBe true
    scale should be > 0.0
    pixels shouldBe 640L * 480L
  }

  it should "move its edge out and back when the trial resizes it" taggedAs SdlNativeTest in {
    val (start, grown, back) = withTrial { (_, host, trial) =>
      (settledWidth(host), trial.driver.resize *> settledWidth(host), trial.driver.resize *> settledWidth(host)).tupled
    }
    grown shouldBe start + 80
    back shouldBe start
  }

  it should "fit itself to the display it is on, less the width a resize grows it by" taggedAs SdlNativeTest in {
    val (fitted, display) = withTrial { (window, host, trial) =>
      trial.fitToScreen *> IO.sleep(300.millis) *>
        (IO(host.control.currentPreferredWindowSize), window.onSdlThread(_.displaySize(window.handle))).tupled
    }
    val (width, height) = display.getOrElse(fail("SDL reported no display mode"))
    fitted shouldBe TrialWindowSize.forScreen(width, height, 80)
  }

  it should "run the toggle-theme command through its input, as the Swing window does" taggedAs SdlNativeTest in {
    val wanted = MenuDispatch.eventFor(CommandId("toggle-theme"))
    val seen = withTrial { (_, host, _) =>
      for
        router <- InputRouter.create[IO, Event](new TextEntryTranslator)
        metrics = () => cells
        handler <- host.inputHandler(router, InputSettings(metrics, metrics, () => 3, FrameTimings(), None))
        reading <- handler.eventStream.find(_ == wanted).compile.last.start
        _       <- IO.sleep(100.millis) *> host.toggleTheme
        found   <- reading.joinWithNever.timeout(5.seconds)
        _       <- handler.shutdown
      yield found
    }
    seen shouldBe Some(wanted)
  }
