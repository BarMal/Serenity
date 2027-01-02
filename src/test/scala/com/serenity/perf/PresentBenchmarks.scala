package com.serenity.perf

import java.awt.geom.AffineTransform
import java.awt.image.ColorModel
import java.awt.{GraphicsConfiguration, GraphicsDevice, GraphicsEnvironment, Rectangle}
import java.nio.charset.StandardCharsets
import java.util.concurrent.atomic.AtomicReference
import javax.swing.JPanel

import scala.util.Using

import cats.effect.unsafe.IORuntime
import com.serenity.config.AppConfig
import com.serenity.diagnostics.{FrameCounter, FrameCounts}
import com.serenity.keystroke.events.{ModalInsertChar, ScrollDown, ToggleCommandRunner}
import com.serenity.rope.Balance
import com.serenity.state.manager.{DamageProducer, StateManager}
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{StateManagerOwner, TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.{
  FontSpec,
  FrameImage,
  FrameOutput,
  FrameSurfaceFactory,
  FrameSurfaceRequest,
  RendererFramePlanner,
  ScreenIdentity
}
import com.serenity.ui.skia.{DiscardingImageLayer, PresentPhase, SkiaRasterSurfaceFactory}
import com.serenity.ui.terminal.SwingWindow.ReusableImagePool
import com.serenity.ui.terminal.{SwingCanvasGeometry, SwingPresentationSite}

/** Scratch benchmark for #2380: a window's frame through `SkiaRasterSurfaceFactory` or the layer's image frames, end to
  * end from the surface request to the published image (so including the raster copy-out), with the
  * `RendererFramePlanner` and every state, damage and cache identical on both sides.
  *
  * One JVM runs one backend at one window size and scale, so `bench/abba.sh`-style A B B A runs can alternate JVMs. Row
  * names do not mention the backend, so the two sides' CSVs compare. Settings are system properties:
  * `present.backend=skia|layer-image`, `present.width`, `present.height` (logical), `present.scale`.
  */
private[perf] object PresentBenchmarks:

  given Balance = Balance.default

  private val codeFont  = LaptopFrameBenchmarks.codeFont
  private val textFont  = TestFontSpecs.logical("Serif", 14f)
  private val uiFont    = TestFontSpecs.logical("SansSerif", 12f)
  private val metrics   = TestMeasure.cellMetrics(codeFont)
  private val uiMetrics = TestMeasure.cellMetrics(uiFont)

  /** A canvas that reports a device scale without being on screen. The screen's own configuration is read only if
    * something asks for more than the scale, so a frame renders without a display.
    */
  final private class ScaledConfiguration(scale: Double) extends GraphicsConfiguration:
    private lazy val underlying =
      GraphicsEnvironment.getLocalGraphicsEnvironment.getDefaultScreenDevice.getDefaultConfiguration
    def getDevice: GraphicsDevice                = underlying.getDevice
    def getColorModel: ColorModel                = underlying.getColorModel
    def getColorModel(t: Int): ColorModel        = underlying.getColorModel(t)
    def getDefaultTransform: AffineTransform     = AffineTransform.getScaleInstance(scale, scale)
    def getNormalizingTransform: AffineTransform = AffineTransform.getScaleInstance(scale, scale)
    def getBounds: Rectangle                     = underlying.getBounds

  /** The fonts a window draws with; the cell metrics follow the code font. */
  final private[perf] case class Fonts(code: FontSpec, text: FontSpec):
    val metrics: CellMetrics = TestMeasure.cellMetrics(code)

  private[perf] object Fonts:
    val default: Fonts = Fonts(codeFont, textFont)

  final private[perf] class Window(
      factory: FrameSurfaceFactory,
      widthPx: Int,
      heightPx: Int,
      scale: Double,
      grid: ViewportSize,
      fonts: Fonts = Fonts.default
  ):

    private val canvas = new JPanel:
      override def getGraphicsConfiguration: GraphicsConfiguration =
        if scale == 1.0 then super.getGraphicsConfiguration else ScaledConfiguration(scale)

    canvas.setSize(widthPx, heightPx)
    private val pool   = new ReusableImagePool()
    private val caches = TestMeasure.renderCaches()
    caches.frameCounters.setEnabled(true)
    private val screen    = ScreenIdentity(canvas)
    private val published = new AtomicReference[FrameImage]()

    def backendCaches: com.serenity.ui.renderer.BackendCaches = caches.backendCaches

    def lastFrame: FrameCounts = caches.frameCounters.lastFrame

    /** What the Skia raster path spent in each present phase since this was last asked. */
    def drainPhases(): Map[PresentPhase, Long] =
      SkiaRasterSurfaceFactory.drainPhases(caches.backendCaches).getOrElse(Map.empty)

    def lastFrameCounts: String =
      val counts =
        lastFrame.values.toList.sortBy(_._1.toString).map((k, v) => s"$k=$v").mkString(" ")
      val copied = SkiaRasterSurfaceFactory.lastCopiedPixels(caches.backendCaches).fold("")(px => s" copiedPx=$px")
      counts + copied

    /** Whether the frame just drawn drew anything: from the image it handed back, or, on the layer's image frames,
      * which hand back none, from the frame the layer was given.
      */
    def drew(image: FrameImage): Boolean =
      if factory eq DiscardingImageLayer.factory then DiscardingImageLayer.latestHasInk else hasPixels(image)

    def render(state: AppState, damage: Damage): FrameImage =
      val repaintRegion = new AtomicReference[Option[List[com.serenity.ui.layout.PixelRect]]](None)
      val surface = factory.create(
        FrameSurfaceRequest(
          fonts.metrics,
          fonts.code,
          SwingCanvasGeometry.of(canvas),
          SwingPresentationSite(canvas),
          image =>
            pool.publish(image)
            published.set(image)
          ,
          pool.acquire,
          caches.surfaceText,
          caches.backendCaches,
          () => repaintRegion.get()
        )
      )
      val _ = RendererFramePlanner.renderFrame(
        state,
        cursorVisible = false,
        surface,
        grid,
        caches.authoritativeScene.forState(state, grid, fonts.code, fonts.text),
        fonts.code,
        fonts.text,
        uiFont,
        fonts.metrics,
        uiMetrics,
        None,
        Some(FrameOutput(screen, repaintRegion)),
        damage,
        caches = caches
      )
      Option(published.get).getOrElse(NoReadback)

  /** What a frame's window hands back where the frame leaves no image to read: the layer's image frames. */
  private val NoReadback = FrameImage(1, 1, opaque = true)

  private def hasPixels(image: FrameImage): Boolean =
    val row = image.heightPx / 2 * image.widthPx
    (0 until image.widthPx).exists(x => image.argb(row + x) != image.argb(row))

  /** Shows `states` in turn, forever, each frame damaged by the transition from the state before it. */
  final private[perf] class Cycling private (window: Window, first: AppState, transitions: Vector[(AppState, Damage)]):

    private val steps = Iterator.continually(transitions).flatten
    private val _     = window.render(first, Damage.Everything)

    def forwardDamage: Damage                  = transitions.head._2
    def lastFrame: FrameCounts                 = window.lastFrame
    def lastFrameCounts: String                = window.lastFrameCounts
    def drainPhases(): Map[PresentPhase, Long] = window.drainPhases()

    def next(): FrameImage =
      val (state, damage) = steps.next()
      window.render(state, damage)

    def drew(image: FrameImage): Boolean = window.drew(image)

  object Cycling:

    /** `states` in turn, each frame damaged as the step from the one before. */
    def apply(window: Window, states: Vector[AppState]): Cycling =
      new Cycling(
        window,
        states.head,
        states.indices.toVector.map { i =>
          val following = states((i + 1) % states.size)
          following -> DamageProducer.forTransition(states(i), following)
        }
      )

    /** A key typed and taken back in turn ([[TypingTransition.typedAndDeleted]]), each frame damaged as that edit
      * damages it: the key as typed after `before`, whose text, caret and diagnostics `deleted` shares.
      */
    def typing(window: Window, typing: (AppState, AppState, AppState)): Cycling =
      val (before, typed, deleted) = typing
      new Cycling(
        window,
        deleted,
        Vector(
          typed   -> DamageProducer.forTransition(before, typed),
          deleted -> DamageProducer.forTransition(typed, deleted)
        )
      )

  /** The prose window's states a benchmark shows: the typing pair, and the same document scrolled three lines at a
    * time. The scroll states are three, not two, because the window's pool hands out two images in turn: two states
    * would give each image the same state every time, and a surface that keeps what an image shows would draw nothing.
    */
  final private[perf] class ProseStates(prose: StateManager)(using IORuntime):
    val typedAndDeleted                = TypingTransition.typedAndDeleted(prose)
    val (beforeTyping, afterTyping, _) = typedAndDeleted

    private def scrolled(): AppState =
      prose.applyEvent(ScrollDown(3)).unsafeRunSync()
      prose.getCurrentState.unsafeRunSync()

    val proseFull: AppState           = scrolled()
    val scrollCycle: Vector[AppState] = Vector(afterTyping, proseFull, scrolled())

    /** The palette over the last of those, its text a letter longer in each state, then shortened again. */
    val paletteCycle: Vector[AppState] =
      prose.applyEvent(ToggleCommandRunner).unsafeRunSync()
      "sav".toVector.map { letter =>
        prose.applyEvent(ModalInsertChar(letter)).unsafeRunSync()
        prose.runtimeLifecycle.awaitEffects.unsafeRunSync()
        prose.getCurrentState.unsafeRunSync()
      }

  /** The `scroll_frame` row's frames on `factory`, for a spec to count what each one draws. */
  private[perf] def scrollCycle(factory: FrameSurfaceFactory, widthPx: Int, heightPx: Int, scale: Double)(using
    IORuntime
  )(using StateManagerOwner): Cycling =
    val grid       = ViewportSize(widthPx / metrics.charWidth, heightPx / metrics.lineHeight)
    val (prose, _) = LaptopFrameBenchmarks.proseStateManager(grid = grid)
    val states     = ProseStates(prose)
    Cycling(Window(factory, widthPx, heightPx, scale, grid), states.scrollCycle)

  private val CodeFixtureResource = "/perf/present-code-fixture.txt"

  /** A frozen copy of the first 6,000 lines of the renderer sources, so the rows measure the same text on every run,
    * machine and commit; reading the live sources made the input drift with the code being measured.
    */
  private def codeText: String =
    Option(getClass.getResourceAsStream(CodeFixtureResource)) match
      case Some(stream) =>
        Using.resource(stream)(in => new String(in.readAllBytes(), StandardCharsets.UTF_8)).stripSuffix("\n")
      case None => sys.error(s"$CodeFixtureResource is not on the classpath")

  /** The states and windows every row draws, made once for a window size and scale. */
  final private class Scenarios(factory: FrameSurfaceFactory, widthPx: Int, heightPx: Int, scale: Double)(using
      IORuntime,
      StateManagerOwner
  ):
    val grid = ViewportSize(widthPx / metrics.charWidth, heightPx / metrics.lineHeight)

    private val (prose, _)  = LaptopFrameBenchmarks.proseStateManager(grid = grid)
    private val states      = ProseStates(prose)
    val proseFull: AppState = states.proseFull

    private val (code, _) = LaptopFrameBenchmarks.stateManagerHolding(
      codeText,
      AppConfig.conventional,
      cursorLine = 200,
      cursorColumn = 10,
      grid = grid
    )

    val codeFull: AppState = code.getCurrentState.unsafeRunSync()

    private def window() = Window(factory, widthPx, heightPx, scale, grid)
    val typing           = Cycling.typing(window(), states.typedAndDeleted)
    val scroll           = Cycling(window(), states.scrollCycle)
    val palette          = Cycling(window(), states.paletteCycle)
    val proseWin         = window()
    val codeWin          = window()
    val _                = proseWin.render(proseFull, Damage.Everything)
    val __               = codeWin.render(codeFull, Damage.Everything)

    private val (long, _) = LaptopFrameBenchmarks.proseStateManager(paragraphs = 6000, grid = grid)
    val longWindow        = window()
    val longShown         = new AtomicReference(long.getCurrentState.unsafeRunSync())
    val _____             = longWindow.render(longShown.get, Damage.Everything)

    def scrollDown(): FrameImage =
      val before = longShown.get
      long.applyEvent(ScrollDown(3)).unsafeRunSync()
      val after = long.getCurrentState.unsafeRunSync()
      longShown.set(after)
      longWindow.render(after, DamageProducer.forTransition(before, after))

    /** What each kind of frame drew, by the renderer's own counters. */
    def printCounters(): Unit =
      (0 until 4).foreach { i =>
        val _ = scrollDown()
        println(s"DIAG scroll_down ${widthPx}x$heightPx@${scale}x frame $i: ${longWindow.lastFrameCounts}")
      }
      List("typing" -> typing, "scroll" -> scroll).foreach { (label, alt) =>
        (0 until 4).foreach { i =>
          val _ = alt.next()
          println(s"DIAG $label ${widthPx}x$heightPx@${scale}x frame $i: ${alt.lastFrameCounts}")
        }
      }
      List("prose" -> proseWin -> proseFull, "code" -> codeWin -> codeFull).foreach {
        case ((label, win), state) =>
          val _ = win.render(state, Damage.Everything)
          println(s"DIAG full_$label: ${win.lastFrameCounts}")
      }

  /** The phase times of a row's most recent frames, which are the ones its samples were taken from. */
  final private[perf] class PhaseLog(drain: () => Map[PresentPhase, Long], counts: () => FrameCounts):
    def this(source: PhaseSource) = this(source.drain, source.counts)

    private val RecentFrames = 200
    private val recent       = new AtomicReference(Vector.empty[PresentReport.FramePhases])
    private val shapes       = new AtomicReference(Vector.empty[PresentReport.ShapeFigures])

    def timing(run: () => Any): () => Any = () =>
      val started    = System.nanoTime()
      val result     = run()
      val frameNanos = System.nanoTime() - started
      val phases     = drain()
      val frame      = counts()
      val _ = shapes.updateAndGet(
        _.appended(
          PresentReport.ShapeFigures(frame(FrameCounter.ShapingCalls), frame(FrameCounter.ShapePromotions))
        ).takeRight(RecentFrames)
      )
      val _ = recent.updateAndGet { frames =>
        (frames :+ PresentReport.FramePhases(
          phases.getOrElse(PresentPhase.Plan, 0L),
          phases.getOrElse(PresentPhase.SurfaceMove, 0L),
          phases.getOrElse(PresentPhase.ImageShift, 0L),
          phases.getOrElse(PresentPhase.CopyOut, 0L),
          frameNanos
        )).takeRight(RecentFrames)
      }
      result

    def breakdown: PresentReport.PhaseBreakdown = PresentReport.PhaseBreakdown.median(recent.get())

    def traffic: PresentReport.ShapeTrafficStats = PresentReport.ShapeTrafficStats.of(shapes.get())

  /** Where a row reads the phases and the counters of the frame it has just timed. */
  final private[perf] case class PhaseSource(drain: () => Map[PresentPhase, Long], counts: () => FrameCounts)

  private[perf] object PhaseSource:
    def of(window: Window): PhaseSource   = PhaseSource(window.drainPhases, () => window.lastFrame)
    def of(cycling: Cycling): PhaseSource = PhaseSource(cycling.drainPhases, () => cycling.lastFrame)

  /** The rows to run, and the phase breakdown of each once it has run. */
  final private[perf] class Rows(
      val benchmarks: List[BenchmarkRunner.Benchmark],
      logs: Map[String, PhaseLog]
  ):
    def breakdownOf(name: String): Option[PresentReport.PhaseBreakdown] = logs.get(name).map(_.breakdown)

    def trafficOf(name: String): Option[PresentReport.ShapeTrafficStats] = logs.get(name).map(_.traffic)

  /** The frame surfaces a `present.backend` names: the Skia raster surface, or the GPU layer's image frames. */
  private[perf] def factoryFor(backend: String): Either[String, FrameSurfaceFactory] =
    backend match
      case "skia"        => Right(SkiaRasterSurfaceFactory)
      case "layer-image" => Right(DiscardingImageLayer.factory)
      case other         => Left(s"present.backend must be skia or layer-image, not '$other'")

  def benchmarks(using IORuntime, StateManagerOwner): Rows =
    val backend   = sys.props.getOrElse("present.backend", "skia")
    val widthPx   = sys.props.getOrElse("present.width", "1920").toInt
    val heightPx  = sys.props.getOrElse("present.height", "1080").toInt
    val scale     = sys.props.getOrElse("present.scale", "1").toDouble
    val label     = s"${heightPx}p_${scale.toInt}x"
    val factory   = factoryFor(backend).fold(message => throw IllegalArgumentException(message), identity)
    val scenarios = Scenarios(factory, widthPx, heightPx, scale)
    import scenarios.{
      codeFull,
      codeWin,
      longShown,
      longWindow,
      palette,
      proseFull,
      proseWin,
      scroll,
      scrollDown,
      typing
    }

    def named(name: String): String = s"render.present.$label.$name"

    def row(
      name: String,
      source: PhaseSource,
      verify: () => Unit,
      run: () => Any
    ): (BenchmarkRunner.Benchmark, (String, PhaseLog)) =
      val log = PhaseLog(source)
      BenchmarkRunner.Benchmark(named(name), 3, 20, verify, log.timing(run), settleJit = true) -> (named(name) -> log)

    def cyclingRow(name: String, cycling: Cycling) =
      row(
        name,
        PhaseSource.of(cycling),
        () =>
          assert(cycling.forwardDamage != Damage.Everything, s"$name damaged the whole frame")
          assert(cycling.drew(cycling.next()), s"$name drew nothing")
        ,
        () => cycling.next()
      )

    if sys.props.contains("present.diag") then scenarios.printCounters()

    val scrollDownRow =
      val log = PhaseLog(PhaseSource.of(longWindow))
      BenchmarkRunner.Benchmark(
        named("scroll_down_frame"),
        30,
        60,
        () =>
          val before = longShown.get
          assert(longWindow.drew(scrollDown()), "scroll down drew nothing")
          assert(longShown.get != before, "scroll down did not scroll")
        ,
        log.timing(() => scrollDown()),
        fixedSampleCount = true
      ) -> (named("scroll_down_frame") -> log)

    val rows = List(
      cyclingRow("typing_frame", typing),
      cyclingRow("scroll_frame", scroll),
      scrollDownRow,
      cyclingRow("palette_key_frame", palette),
      row(
        "full_prose_frame",
        PhaseSource.of(proseWin),
        () => assert(proseWin.drew(proseWin.render(proseFull, Damage.Everything)), "prose frame drew nothing"),
        () => proseWin.render(proseFull, Damage.Everything)
      ),
      row(
        "full_code_frame",
        PhaseSource.of(codeWin),
        () => assert(codeWin.drew(codeWin.render(codeFull, Damage.Everything)), "code frame drew nothing"),
        () => codeWin.render(codeFull, Damage.Everything)
      )
    )
    Rows(rows.map(_._1), rows.map(_._2).toMap)

  def main(args: Array[String]): Unit =
    BenchmarkMain.run:
      StateManagerOwner.scoped:
        import cats.effect.unsafe.implicits.global
        val rows    = benchmarks
        val results = BenchmarkRunner.runMatching(args.toList, rows.benchmarks)
        PresentReport.print(results, rows.breakdownOf, rows.trafficOf)
      sys.exit(0)
