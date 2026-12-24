package com.serenity.ui.benchmark

import java.util.concurrent.atomic.AtomicLong

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.rope.Balance
import com.serenity.state.manager.RenderCaches
import com.serenity.ui.display.RefreshRate
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.TextMeasurer
import com.serenity.ui.renderer.{BackendCaches, FontSpec, FrameSurfaceFactory}
import com.serenity.ui.skia.{FallbackAgreement, SkiaTextCaches, SynchronousSkiaLayerSurfaceFactory, WarmupStats}
import com.serenity.ui.terminal.LayerDrawStats

/** Times the same scripted document on the Skia layer, and optionally on the Skia CPU raster, each in a real window of
  * its own, opened by the [[BenchmarkWindows]] of whichever window system is benchmarked.
  *
  * A frame is timed from the moment the renderer is called to the last time the canvas painted (raster) or the layer
  * drew (layer) for it, and the next frame starts only once nothing has been presented for a moment, so what a frame
  * spread over several paints or draws costs is all counted, and in the same way on both. A frame nothing ever
  * presented is counted as dropped.
  */
object RenderBenchmarkRunner:

  final private case class Timed(
      stats: FrameStats,
      coldPhases: Option[ColdFramePhases],
      coldSplit: Option[ColdFrameSplit],
      shapeTraffic: Option[ShapingTraffic]
  )

  final private case class ColdFrame(
      sample: Option[FrameTimer.Sample],
      warmup: Option[WarmupStats.Snapshot],
      split: Option[ColdFrameSplit.Sample],
      shaping: ShapingTraffic.Frame
  )

  final private case class Measured(
      name: String,
      drawn: WindowPx,
      drawnCanvas: WindowPx,
      notTimed: Map[Scenario, String],
      stats: Map[Scenario, FrameStats],
      deviceScale: Double,
      renderApi: Option[String],
      layers: Option[Int],
      draws: Option[LayerDrawStats],
      coldPhases: Option[ColdFramePhases],
      coldSplit: Option[ColdFrameSplit],
      shapeTraffic: Map[Scenario, ShapingTraffic]
  )

  def run(
    options: RenderBenchmarkOptions,
    measurerFor: BackendCaches => Option[TextMeasurer],
    windows: BenchmarkWindows,
    skiaFactory: FrameSurfaceFactory = SynchronousSkiaLayerSurfaceFactory,
    skiaProbe: Either[String, Unit] = Right(()),
    startup: String = "",
    rasterFactory: Option[FrameSurfaceFactory] = None,
    refresh: RefreshRate = RefreshRate.Assumed60
  ): IO[BenchmarkReport] =
    given Balance = Balance.default
    for
      fonts <- IO.blocking(loadFonts())
      skia <- skiaProbe.traverse(_ =>
        measure(options, windows, windows.gpuArm, skiaFactory, fonts, refresh, measurerFor)
      )
      raster <- rasterFactory.fold(IO.pure("no raster arm was asked for".asLeft[Measured])) { factory =>
        skiaProbe.left
          .map(cause => s"Skia is not available: $cause")
          .flatTraverse(_ =>
            measure(options, windows, "Skia raster", factory, fonts, refresh, measurerFor).attempt.map(
              _.left.map(failure => s"the raster arm failed: ${Option(failure.getMessage).getOrElse(failure.toString)}")
            )
          )
      }
    yield report(windows, options, refresh, fonts, startup, skia, raster)

  private def report(
    windows: BenchmarkWindows,
    options: RenderBenchmarkOptions,
    refresh: RefreshRate,
    fonts: BenchmarkFonts,
    startup: String,
    skia: Either[String, Measured],
    raster: Either[String, Measured]
  ): BenchmarkReport =
    val api = skia.flatMap(
      _.renderApi.toRight("the layer could not be made, so the window painted with its fallback surface")
    )
    val measuredSkia = skia.toOption.filter(_ => api.isRight)
    val arms         = List(measuredSkia, raster.toOption).flatten
    val notTimed = arms.flatMap(_.notTimed.toList).groupMap(_._1)(_._2).view.mapValues(_.distinct.mkString("; ")).toMap
    val results = Scenario.values.toVector
      .filterNot(notTimed.contains)
      .map(scenario =>
        ScenarioResult(
          scenario,
          measuredSkia.flatMap(_.stats.get(scenario)),
          raster.toOption.flatMap(_.stats.get(scenario))
        )
      )
    val environment = BenchmarkEnvironment(
      s"${System.getProperty("os.name", "?")} ${System.getProperty("os.version", "")}".trim,
      s"Java ${System.getProperty("java.version", "?")}",
      options.widthPx,
      options.heightPx,
      arms.headOption.fold(1.0)(_.deviceScale),
      api,
      toolkit = windows.windowSystem,
      startup = startup,
      skiaLayers = measuredSkia.flatMap(_.layers),
      skiaDraws = measuredSkia.flatMap(_.draws),
      refresh = refresh,
      rasterNote = raster.left.toOption,
      machine = MachineState.current,
      coldPhases = measuredSkia.flatMap(_.coldPhases),
      skiaColdSplit = measuredSkia.flatMap(_.coldSplit),
      fallbackAgreement = measuredSkia.map(_ => FallbackAgreement.checkSpecs(drawnFonts(fonts))),
      drawnWindows = arms.map(arm => arm.name -> arm.drawn),
      drawnCanvases = arms.map(arm => arm.name -> arm.drawnCanvas),
      notTimed = notTimed,
      scenesLikeTheApp = true,
      skiaShapeTraffic = measuredSkia.fold(Map.empty[Scenario, ShapingTraffic])(_.shapeTraffic)
    )
    BenchmarkReport(environment, results, BenchmarkVerdict.of(results, environment))

  /** The fonts the window draws its text with, under the names the report gives them. */
  private def drawnFonts(fonts: BenchmarkFonts): Vector[(String, FontSpec)] =
    Vector("code" -> fonts.code, "text" -> fonts.text, "ui" -> fonts.ui)

  private[ui] def loadFonts(): BenchmarkFonts =
    val config = FontLoader.FontConfig()
    val spec =
      (FontLoader.previewCodeSpec(config), FontLoader.previewTextSpec(config), FontLoader.previewUiSpec(config))
    val grid = SkiaTextCaches.fresh().fonts
    BenchmarkFonts(spec._1, spec._2, spec._3, grid.cellMetrics(spec._1), grid.cellMetrics(spec._3))

  private def measure(
    options: RenderBenchmarkOptions,
    windows: BenchmarkWindows,
    name: String,
    factory: FrameSurfaceFactory,
    fonts: BenchmarkFonts,
    refresh: RefreshRate,
    measurerFor: BackendCaches => Option[TextMeasurer]
  )(using Balance): IO[Measured] =
    windows
      .open(name, factory, WindowPx(options.widthPx, options.heightPx), fonts)
      .use(window => IO.blocking(measureIn(window, options, name, refresh, measurerFor)))

  private def measureIn(
    window: BenchmarkWindow,
    options: RenderBenchmarkOptions,
    name: String,
    refresh: RefreshRate,
    measurerFor: BackendCaches => Option[TextMeasurer]
  )(using Balance): Measured =
    val viewportLines = window.viewportSize.height
    val asked         = WindowPx(options.widthPx, options.heightPx)
    // The first scenario draws for seconds, by which time the window manager has had its say; the size the window
    // reports before then can still be the one it was made with.
    val (results, drawn) = Scenario.values.toList match
      case first :: rest =>
        val firstResult =
          timeScenario(window, first, options, viewportLines, asked, refresh, measurerFor)
        val kept = window.currentSize
        (
          (first -> firstResult) :: rest.map(scenario =>
            scenario -> timeScenario(
              window,
              scenario,
              options,
              viewportLines,
              kept,
              refresh,
              measurerFor
            )
          ),
          kept
        )
      case Nil => (Nil, asked)
    val timed    = results.collect { case (scenario, Right(result)) => scenario -> result }.toMap
    val notTimed = results.collect { case (scenario, Left(reason)) => scenario -> reason }.toMap
    val stats    = timed.view.mapValues(_.stats).toMap
    val facts    = window.facts
    Measured(
      name,
      drawn,
      window.canvasPixels,
      notTimed,
      stats,
      window.deviceScale,
      facts.renderApi,
      facts.layers,
      facts.draws,
      timed.get(Scenario.ColdFullFrame).flatMap(_.coldPhases),
      timed.get(Scenario.ColdFullFrame).flatMap(_.coldSplit),
      timed.flatMap((scenario, result) => result.shapeTraffic.map(scenario -> _))
    )

  private def timeScenario(
    window: BenchmarkWindow,
    scenario: Scenario,
    options: RenderBenchmarkOptions,
    viewportLines: Int,
    startSize: WindowPx,
    refresh: RefreshRate,
    measurerFor: BackendCaches => Option[TextMeasurer]
  )(using Balance): Either[String, Timed] =
    probeResize(window, scenario, startSize).map(_ =>
      timeFrames(window, scenario, options, viewportLines, startSize, refresh, measurerFor)
    )

  /** The resize scenario asks once, before any frame is timed, for the smaller size: a window the manager keeps at its
    * size is not asked again and its frames are not timed as a resize that never happened (#2480).
    */
  private def probeResize(window: BenchmarkWindow, scenario: Scenario, startSize: WindowPx): Either[String, Unit] =
    if scenario != Scenario.ResizeWindow then Right(())
    else
      val wanted = startSize.smaller
      window.resize(wanted)
      WindowSizing.await(() => window.currentSize, wanted) match
        case WindowSizing.Outcome.Applied(_) => Right(())
        case WindowSizing.Outcome.Kept(kept) => Left(WindowSizing.keptReason(wanted, kept))

  private def timeFrames(
    window: BenchmarkWindow,
    scenario: Scenario,
    options: RenderBenchmarkOptions,
    viewportLines: Int,
    startSize: WindowPx,
    refresh: RefreshRate,
    measurerFor: BackendCaches => Option[TextMeasurer]
  )(using Balance): Timed =
    val steps  = BenchmarkScript.steps(scenario, options.warmup + options.frames, viewportLines, startSize)
    val bench  = new BenchmarkCaches(measurerFor)
    val shared = bench.shared()
    def cachesFor(step: BenchmarkScript.Step) =
      if step.frame == BenchmarkScript.FrameKind.ColdFull then bench.cold(shared) else shared
    // A frame for the caret to blink over, and a starting point that is the same on both backends.
    steps.headOption.foreach { first =>
      window.timed(
        draw(
          window,
          first.copy(damage = com.serenity.state.models.Damage.Everything, frame = BenchmarkScript.FrameKind.Full),
          shared
        )
      )
    }
    steps.take(options.warmup).foreach { step =>
      resizeIfAsked(window, step)
      window.timed(draw(window, step, cachesFor(step)))
    }
    val _ = shared.frameCounters.drain()
    val measured = steps.drop(options.warmup).map { step =>
      resizeIfAsked(window, step)
      val caches      = cachesFor(step)
      val renderNanos = new AtomicLong(0L)
      val sample = window.timed {
        val started = System.nanoTime()
        draw(window, step, caches)
        renderNanos.set(System.nanoTime() - started)
      }
      val shaping = ShapingTraffic.Frame.of(caches.frameCounters.drain())
      val cold    = step.frame == BenchmarkScript.FrameKind.ColdFull
      ColdFrame(
        sample,
        Option.when(cold)(SkiaTextCaches.warmupOf(caches.backendCaches)).flatten,
        Option
          .when(cold)(sample)
          .flatten
          .map(s => ColdFrameSplit.Sample(renderNanos.get, s.nanos, caches.framePhases.snapshot)),
        shaping
      )
    }
    if scenario == Scenario.ResizeWindow then resize(window, startSize)
    val samples = measured.map(_.sample)
    val warmups = measured.flatMap(_.warmup)
    Timed(
      FrameStats.of(
        samples.flatten.map(_.nanos),
        dropped = samples.count(_.isEmpty),
        endedBeforeReturn = samples.flatten.count(_.endedBeforeReturn),
        refreshNanos = refresh.nanos
      ),
      ColdFramePhases.of(warmups.size, warmups.foldLeft(WarmupStats.Snapshot.empty)(_ + _)),
      ColdFrameSplit.of(measured.flatMap(_.split)),
      ShapingTraffic.of(measured.map(_.shaping))
    )

  private def draw(window: BenchmarkWindow, step: BenchmarkScript.Step, caches: RenderCaches): Unit =
    def full(): Unit = window.drawFull(step.state, step.damage, caches)
    step.frame match
      case BenchmarkScript.FrameKind.Full | BenchmarkScript.FrameKind.ColdFull | BenchmarkScript.FrameKind.Resized(_) =>
        full()
      case BenchmarkScript.FrameKind.CaretOnly(visible) =>
        if !window.drawCaret(step.state, visible, caches) then full()

  /** The window is brought to the size before the frame is timed, so the figure is the first frame at the new size,
    * from the render call to its presentation; the toolkit's own resize and the compositor are not in it.
    */
  private def resizeIfAsked(window: BenchmarkWindow, step: BenchmarkScript.Step): Unit =
    step.frame match
      case BenchmarkScript.FrameKind.Resized(size) => resize(window, size)
      case _                                       => ()

  private def resize(window: BenchmarkWindow, size: WindowPx): Unit =
    window.resize(size)
    val _ = WindowSizing.await(() => window.currentSize, size)
    window.settle()
