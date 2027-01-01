package com.serenity.ui.benchmark

import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Resource}
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.TestMeasure
import com.serenity.ui.display.ScreenInfo
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.renderer.FrameSurfaceFactory
import com.serenity.ui.skia.{SkiaRasterSurfaceFactory, SynchronousSkiaLayerSurfaceFactory}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The benchmark's own logic against a window that is no window system's, so it runs without a display (#2660): what it
  * asks of a window is all it gets.
  */
class RenderBenchmarkWindowsSpec extends AnyFlatSpec with Matchers:

  private val small = RenderBenchmarkOptions(widthPx = 640, heightPx = 400, frames = 3, warmup = 1)

  final private class FakeWindow(name: String, asked: WindowPx) extends BenchmarkWindow:
    private val size   = new AtomicReference(asked)
    val drawn          = new AtomicInteger(0)
    val closed         = new AtomicInteger(0)
    def viewportSize   = ViewportSize(80, 24)
    def currentSize    = size.get
    def canvasPixels   = WindowPx(size.get.width * 2, size.get.height * 2)
    def deviceScale    = 2.0
    def facts          = BenchmarkWindow.Facts(Some(s"FAKE $name"), Some(1), None)
    def settle(): Unit = ()

    def resize(wanted: WindowPx): Unit = size.set(wanted)

    def drawFull(state: AppState, damage: Damage, caches: RenderCaches): Unit =
      val _ = drawn.incrementAndGet()

    def drawCaret(state: AppState, visible: Boolean, caches: RenderCaches): Boolean =
      val _ = drawn.incrementAndGet()
      true

    def timed(draw: => Unit): Option[FrameTimer.Sample] =
      draw
      Some(FrameTimer.Sample(2_000_000L, endedBeforeReturn = false))

  final private class FakeWindows extends BenchmarkWindows:
    val opened               = new AtomicReference(Vector.empty[(String, FakeWindow)])
    def windowSystem: String = "fake window system"
    def screens: ScreenInfo  = ScreenInfo.none

    def open(
      name: String,
      factory: FrameSurfaceFactory,
      size: WindowPx,
      fonts: BenchmarkFonts
    ): Resource[IO, BenchmarkWindow] =
      Resource.make(IO {
        val window = FakeWindow(name, size)
        val _      = opened.updateAndGet(_ :+ (name -> window))
        window
      })(window => IO(window.closed.incrementAndGet()).void)

  private def run(windows: FakeWindows, raster: Option[FrameSurfaceFactory] = None): BenchmarkReport =
    RenderBenchmarkRunner
      .run(
        small,
        TestMeasure.layoutMeasurerFor,
        windows,
        SynchronousSkiaLayerSurfaceFactory,
        rasterFactory = raster
      )
      .unsafeRunSync()

  "The render benchmark" should "time every scenario in whatever window it is given, with the frames asked for" in {
    val report = run(FakeWindows())
    report.results.map(_.scenario) shouldBe Scenario.values.toVector
    report.results.foreach { result =>
      withClue(result.scenario.label) {
        result.skia.map(_.count) shouldBe Some(3)
        result.skia.map(_.p50Ms) shouldBe Some(2.0)
      }
    }
  }

  it should "report the window system and what the window says of itself" in {
    val report = run(FakeWindows())
    report.environment.toolkit shouldBe "fake window system"
    report.environment.skiaRenderApi shouldBe Right("FAKE Skia layer")
    report.environment.deviceScale shouldBe 2.0
    report.environment.drawnCanvases shouldBe List("Skia layer" -> WindowPx(1280, 800))
  }

  it should "open one window for each arm, at the size asked for, and close each" in {
    val windows = FakeWindows()
    val _       = run(windows, raster = Some(SkiaRasterSurfaceFactory))
    windows.opened.get.map(_._1) shouldBe Vector("Skia layer", "Skia raster")
    windows.opened.get.foreach { (name, window) =>
      withClue(name) {
        window.closed.get shouldBe 1
        window.drawn.get should be > 0
      }
    }
  }
