package com.serenity.ui.sdl

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.rope.Balance
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.Damage
import com.serenity.testkit.{SdlNativeTest, TestMeasure}
import com.serenity.ui.benchmark.{BenchmarkDocument, RenderBenchmarkOptions, RenderBenchmarkRunner, Scenario, WindowPx}
import com.serenity.ui.skia.SynchronousSkiaLayerSurfaceFactory
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The render benchmark in SDL's windows (#2660 J), against the real library on the `offscreen` driver, which takes the
  * sizes it is asked for. Run with `sbt sdlNativeTest`; see [[SdlGlWindowSpec]].
  */
@DoNotDiscover
class SdlBenchmarkWindowsNativeSpec extends AnyFlatSpec with Matchers:

  private val small = RenderBenchmarkOptions(widthPx = 640, heightPx = 400, frames = 3, warmup = 1)

  private lazy val sdl: Sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
    case Right(loaded) => loaded
    case Left(error)   => fail(s"libSDL3 did not load: ${error.describe}")

  private lazy val windows = SdlBenchmarkWindows(sdl, swapInterval = 0, videoDriver = Some("offscreen"))

  private lazy val report =
    RenderBenchmarkRunner
      .run(
        small,
        TestMeasure.layoutMeasurerFor,
        windows,
        SynchronousSkiaLayerSurfaceFactory,
        rasterFactory = None
      )
      .unsafeRunSync()

  "The render benchmark in SDL's windows" should "time every scenario on the GL presenter, with the frames asked for" taggedAs SdlNativeTest in {
    report.results.map(_.scenario) shouldBe Scenario.values.toVector
    report.results.foreach { result =>
      withClue(result.scenario.label) {
        result.skia.map(_.count) shouldBe Some(3)
        result.skia.map(_.dropped) shouldBe Some(0)
        result.skia.map(_.p50Ms).getOrElse(0.0) should be > 0.0
        result.raster shouldBe None
      }
    }
  }

  it should "say what drew, and that a frame is timed to the swap returning, not to the screen" taggedAs SdlNativeTest in {
    report.environment.toolkit should startWith("SDL3")
    report.environment.skiaRenderApi shouldBe Right("OPENGL")
    report.environment.drawnWindows.map(_._1) shouldBe List(windows.gpuArm)
    windows.gpuArm should include("swap")
  }

  it should "name the swap interval its windows were given, which the Swing arm's vsync setting decides" taggedAs SdlNativeTest in {
    windows.gpuArm should include("swap interval 0")
    SdlBenchmarkWindows(sdl, swapInterval = 1).gpuArm should include("swap interval 1")
  }

  it should "show a caret blink by presenting the frame with its carets, without drawing a frame, as the app does" taggedAs SdlNativeTest in {
    given Balance = Balance.default
    val state     = BenchmarkDocument.initial
    val caches    = RenderCaches.create(measurerFor = TestMeasure.layoutMeasurerFor)
    val (drawnByBlink, blinkTimed, presentedByBlink) =
      windows
        .openWindow("caret", WindowPx(640, 400), RenderBenchmarkRunner.loadFonts())
        .use(window =>
          IO.blocking {
            val _         = window.timed(window.drawFull(state, Damage.Everything, caches))
            val drawn     = window.framesDrawn
            val presented = window.framesPresented
            val sample    = window.timed(window.drawCaret(state, visible = false, caches))
            (window.framesDrawn - drawn, sample, window.framesPresented - presented)
          }
        )
        .unsafeRunSync()
    drawnByBlink shouldBe 0
    presentedByBlink shouldBe 1
    blinkTimed should not be empty
  }

  it should "offer no raster arm: SDL's window draws only with GL" taggedAs SdlNativeTest in {
    windows.rasterArm shouldBe false
  }
