package com.serenity.app

import java.awt.GraphicsEnvironment

import scala.concurrent.duration.DurationInt

import cats.effect.std.Dispatcher
import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO}
import com.serenity.config.AppConfig
import com.serenity.diagnostics.FrameTimings
import com.serenity.testkit.DisplayExclusive
import com.serenity.ui.renderer.PresentationSite
import com.serenity.ui.sdl.SdlError
import com.serenity.ui.terminal.{SwingWindow, SwingWindowHost}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class GuiWindowSelectionSpec extends AnyFlatSpec with Matchers:

  private val opening = GuiWindowSelection.Opening(
    SwingWindow.DefaultMetrics,
    SwingWindow.DefaultMetrics,
    AppConfig.conventional,
    FrameTimings(),
    "selection spec",
    _ => IO.unit,
    _ => ()
  )

  private def iconsWanted(choice: WindowHostChoice, windowed: Boolean): Boolean =
    IO.ref(false)
      .flatMap(asked => GuiWindowSelection.prepare(choice, windowed, asked.set(true)) >> asked.get)
      .unsafeRunSync()

  "Preparing for a window" should "start on the Swing frame's icons only for a Swing window" in {
    iconsWanted(WindowHostChoice.Swing, windowed = true) shouldBe true
    iconsWanted(WindowHostChoice.Swing, windowed = false) shouldBe false
    iconsWanted(WindowHostChoice.Sdl3, windowed = true) shouldBe false
  }

  "Choosing the SDL window" should "fail with SDL's reason when it cannot be opened, rather than show the Swing one" in {
    val missing = SdlError.LibraryUnavailable(List("Cannot open library: libSDL3.so.0"))
    val failure = GuiWindowSelection
      .open(WindowHostChoice.Sdl3, opening, () => Left(missing))
      .use(IO.pure)
      .attempt
      .unsafeRunSync()
    failure.left.map(_.getMessage) shouldBe Left(
      "the SDL3 window could not be opened: libSDL3 did not load (Cannot open library: libSDL3.so.0)"
    )
  }

  "Choosing the Swing window" should "open it without loading SDL" in {
    assume(!GraphicsEnvironment.isHeadless, "A Swing window needs a display")
    DisplayExclusive:
      GuiWindowSelection
        .open(WindowHostChoice.Swing, opening, () => fail("SDL was loaded"))
        .use(window => IO((window.host, window.painter)))
        .unsafeRunSync() match
        case (host: SwingWindowHost, TargetFramePainter(target)) => target should be theSameInstanceAs host.target
        case other                                               => fail(s"expected the Swing window, got $other")
  }

  it should "have its surface prepared beside the rest of start-up" in {
    assume(!GraphicsEnvironment.isHeadless, "A Swing window needs a display")
    DisplayExclusive:
      val prepared =
        for
          dispatcher <- Dispatcher.sequential[IO]
          site       <- Deferred[IO, PresentationSite].toResource
          preparing = opening.copy(prepareSurface = asked => dispatcher.unsafeRunSync(site.complete(asked).void))
          _     <- GuiWindowSelection.open(WindowHostChoice.Swing, preparing, () => fail("SDL was loaded"))
          shown <- site.get.timeout(30.seconds).toResource
        yield shown
      noException should be thrownBy prepared.use_.unsafeRunSync()
  }
