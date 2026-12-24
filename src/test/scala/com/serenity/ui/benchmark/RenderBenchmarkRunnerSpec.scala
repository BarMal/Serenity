package com.serenity.ui.benchmark

import java.awt.{GraphicsEnvironment, Window}

import cats.effect.unsafe.implicits.global
import com.serenity.testkit.{DisplayExclusive, TestMeasure}
import com.serenity.ui.renderer.FrameSurfaceFactory
import com.serenity.ui.skia.{LayerSurfaceFactory, SkiaRasterSurfaceFactory, SynchronousSkiaLayerSurfaceFactory}
import com.serenity.ui.terminal.SwingBenchmarkWindows
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The harness itself, on a display (Xvfb on Linux, a desktop session on Windows and macOS): what is checked is the
  * mechanics, the figures' shape and the 'GPU NOT USED' guard, never a GPU's speed.
  */
class RenderBenchmarkRunnerSpec extends AnyFlatSpec with Matchers:

  private val small = RenderBenchmarkOptions(widthPx = 640, heightPx = 400, frames = 3, warmup = 1)

  /** The windows the run opens show on the shared display, so other specs' screen captures must not overlap them. */
  private def runExclusively(
    options: RenderBenchmarkOptions,
    skiaFactory: FrameSurfaceFactory,
    skiaProbe: Either[String, Unit] = Right(()),
    startup: String = "",
    rasterFactory: Option[FrameSurfaceFactory] = None
  ): BenchmarkReport =
    DisplayExclusive(
      RenderBenchmarkRunner
        .run(
          options,
          TestMeasure.layoutMeasurerFor,
          SwingBenchmarkWindows,
          skiaFactory,
          skiaProbe,
          startup,
          rasterFactory
        )
        .unsafeRunSync()
    )

  /** The report with every window still showing when the run is done, listed while the lock is still held, so none is
    * another spec's.
    */
  private def runExclusivelyListingOpenWindows(
    options: RenderBenchmarkOptions,
    skiaFactory: FrameSurfaceFactory,
    rasterFactory: Option[FrameSurfaceFactory] = None
  ): (BenchmarkReport, List[Window]) =
    DisplayExclusive.withShowingWindowsAfter(
      RenderBenchmarkRunner
        .run(
          options,
          TestMeasure.layoutMeasurerFor,
          SwingBenchmarkWindows,
          skiaFactory,
          Right(()),
          "",
          rasterFactory
        )
        .unsafeRunSync()
    )

  private def withDisplay(): Unit =
    assume(!GraphicsEnvironment.isHeadless, "The benchmark opens real windows, which needs a display")

  /** The default run, made once for the tests that only read what it reports: each run opens real windows for every
    * scenario, about 35 s apiece, and eleven tests ran it again, about 7 of this spec's 10 minutes (#2464). Read only
    * after `withDisplay()`. The repeat-run test below runs it afresh, so a run that leaves state behind is still
    * caught.
    */
  private lazy val defaultRun: BenchmarkReport = runExclusively(small, SynchronousSkiaLayerSurfaceFactory)

  private def shapeOf(report: BenchmarkReport) =
    (
      report.results.map(result =>
        (result.scenario, result.skia.map(_.count), result.skia.map(_.dropped), result.raster.isDefined)
      ),
      (report.environment.widthPx, report.environment.heightPx, report.environment.toolkit),
      report.environment.skiaRenderApi.isRight
    )

  "RenderBenchmarkRunner.run" should "time every scenario on the Skia layer, with exactly the frames asked for" in {
    withDisplay()
    val report = defaultRun
    report.results.map(_.scenario) shouldBe Scenario.values.toVector
    report.results.foreach { result =>
      withClue(result.scenario.label) {
        result.skia.map(_.count) shouldBe Some(3)
        result.skia.map(_.dropped) shouldBe Some(0)
        result.skia.map(_.p50Ms).getOrElse(0.0) should be > 0.0
      }
    }
    (report.environment.widthPx, report.environment.heightPx) shouldBe (640, 400)
  }

  it should "record the size each window was drawn at, and time the resize when the window can be resized" in {
    withDisplay()
    val report = defaultRun
    report.environment.drawnWindows.map(_._1) shouldBe List("Skia layer")
    report.environment.drawnWindows.foreach { (arm, size) =>
      withClue(arm)((size.width, size.height) should not be (0, 0))
    }
    report.environment.notTimed shouldBe empty
    report.results.map(_.scenario) should contain(Scenario.ResizeWindow)
  }

  it should "record the scale the Skia layer drew at" in {
    withDisplay()
    val report = defaultRun
    report.environment.deviceScale should be > 0.0
  }

  it should "count the shapings of every scenario's frames on the Skia layer, and the cold frame's" in {
    withDisplay()
    val environment = defaultRun.environment
    Scenario.values.foreach { scenario =>
      withClue(scenario.label) {
        environment.skiaShapeTraffic.get(scenario).map(_.frames) shouldBe Some(3)
      }
    }
    environment.skiaShapeTraffic(Scenario.ColdFullFrame).shapingsMean should be > 0.0
  }

  it should "build its scenes as the app does" in {
    withDisplay()
    val report = defaultRun
    report.environment.scenesLikeTheApp shouldBe true
  }

  // Changed with #2465 M1, by the owner's decision (c6572431154): a cold frame no longer builds the faces again, since
  // the app makes them once. The test used to require a face built in every cold frame.
  it should "measure what the Skia caches did in each cold frame: no face built, a shaper made, text shaped" in {
    withDisplay()
    val report = defaultRun
    val phases = report.environment.coldPhases.getOrElse(fail("no cold-frame phases"))
    phases.frames shouldBe 3
    phases.facesPerFrame shouldBe 0.0
    phases.faceMsPerFrame shouldBe 0.0
    phases.shapersPerFrame shouldBe 1.0
    phases.shapingsPerFrame should be > 0.0
  }

  it should "split the Skia layer's cold frame into layout and drawing, whose sum is within the render call" in {
    withDisplay()
    val report = defaultRun
    val splits = List("Skia layer" -> report.environment.skiaColdSplit)
    splits.foreach { (arm, split) =>
      withClue(arm) {
        val measured = split.getOrElse(fail("no cold-frame split"))
        measured.frames shouldBe 3
        measured.layoutMs should be > 0.0
        measured.drawMs should be > 0.0
        (measured.layoutMs + measured.drawMs) should be <= measured.renderMs
        measured.otherMs should be >= 0.0
        measured.presentMs should be >= 0.0
      }
    }
  }

  it should "check the fallback runs against TextLine on the fonts it draws with, and find them identical" in {
    withDisplay()
    val report    = defaultRun
    val agreement = report.environment.fallbackAgreement.getOrElse(fail("no fallback agreement"))
    agreement.checked should be > 0
    agreement.identical shouldBe agreement.checked
  }

  it should "round every scenario's time up to the display's refresh intervals" in {
    withDisplay()
    val report = defaultRun
    report.environment.refresh.hz should be > 0.0
    report.results.foreach { result =>
      withClue(result.scenario.label) {
        result.skia.map(_.p50Frames).getOrElse(0) should be >= 1
        result.skia.map(_.missedRefresh).getOrElse(0) should be <= result.skia.map(_.count).getOrElse(0)
      }
    }
  }

  it should "end with one Skia layer, say which toolkit drew, and count the layer's draws" in {
    withDisplay()
    val report = runExclusively(small, SynchronousSkiaLayerSurfaceFactory, startup = "X11 (test)")
    report.environment.skiaLayers shouldBe Some(1)
    report.environment.toolkit should include("Toolkit")
    report.environment.startup shouldBe "X11 (test)"
    val draws = report.environment.skiaDraws.getOrElse(fail("the layer's draws were not counted"))
    draws.publishes should be > 0
    draws.renders should be >= 1
    draws.renders should be <= (draws.publishes * 3)
  }

  it should "name the render API and refuse a verdict when Skiko drew in software" in {
    withDisplay()
    val report = defaultRun
    report.environment.skiaRenderApi.isRight shouldBe true
    if !report.environment.gpuUsed then
      report.verdict match
        case Verdict.NotMeasured(reason) => reason should include("GPU NOT USED")
        case other                       => fail(s"a software run got a verdict: $other")
  }

  it should "report the layer as unavailable, with no figures, when the window fell back to its raster" in {
    withDisplay()
    val failing =
      new LayerSurfaceFactory(_ => throw new IllegalStateException("no GL context"), SkiaRasterSurfaceFactory)
    val report = runExclusively(small, failing)
    report.environment.skiaRenderApi.isLeft shouldBe true
    report.results.foreach(result => result.skia shouldBe None)
    report.environment.skiaLayers shouldBe None
    report.verdict match
      case Verdict.NotMeasured(reason) => reason should include("Skia layer unavailable")
      case other                       => fail(s"expected no verdict, got $other")
  }

  it should "not time Skia, and say why, when the native library did not load" in {
    withDisplay()
    val report = runExclusively(small, SynchronousSkiaLayerSurfaceFactory, skiaProbe = Left("no libGL"))
    report.environment.skiaRenderApi shouldBe Left("no libGL")
    report.results.foreach(result => result.skia shouldBe None)
  }

  it should "time the Skia raster arm with exactly the frames asked for, beside the layer" in {
    withDisplay()
    val report =
      runExclusively(small, SynchronousSkiaLayerSurfaceFactory, rasterFactory = Some(SkiaRasterSurfaceFactory))
    report.results.foreach { result =>
      withClue(result.scenario.label) {
        result.raster.map(_.count) shouldBe Some(3)
        result.raster.map(_.dropped) shouldBe Some(0)
        result.raster.map(_.p50Ms).getOrElse(0.0) should be > 0.0
        result.skia.map(_.count) shouldBe Some(3)
      }
    }
    report.environment.rasterNote shouldBe None
  }

  it should "leave the raster arm out, and say so, when none was asked for" in {
    withDisplay()
    val report = defaultRun
    report.results.foreach(result => result.raster shouldBe None)
    report.environment.rasterNote shouldBe Some("no raster arm was asked for")
  }

  it should "report a raster arm that fails, and still report the layer" in {
    withDisplay()
    val failing: FrameSurfaceFactory = _ => throw new IllegalStateException("no raster surface")
    val (report, open) =
      runExclusivelyListingOpenWindows(small, SynchronousSkiaLayerSurfaceFactory, rasterFactory = Some(failing))
    report.results.foreach { result =>
      result.raster shouldBe None
      result.skia.map(_.count) shouldBe Some(3)
    }
    report.environment.rasterNote.getOrElse("") should include("no raster surface")
    open shouldBe empty
  }

  it should "report the same shape when the default run is repeated in the same JVM" in {
    withDisplay()
    shapeOf(runExclusively(small, SynchronousSkiaLayerSurfaceFactory)) shouldBe shapeOf(defaultRun)
  }

  it should "leave no window open" in {
    withDisplay()
    val (_, open) = runExclusivelyListingOpenWindows(small, SynchronousSkiaLayerSurfaceFactory)
    open shouldBe empty
  }
