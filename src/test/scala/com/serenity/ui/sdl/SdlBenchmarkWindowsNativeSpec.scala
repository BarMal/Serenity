package com.serenity.ui.sdl

import cats.effect.unsafe.implicits.global
import com.serenity.testkit.{SdlNativeTest, TestMeasure}
import com.serenity.ui.benchmark.{RenderBenchmarkOptions, RenderBenchmarkRunner, Scenario}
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

  it should "offer no raster arm: SDL's window draws only with GL" taggedAs SdlNativeTest in {
    windows.rasterArm shouldBe false
  }
