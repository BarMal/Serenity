package com.serenity.perf

import java.awt.Font
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.{AtomicInteger, AtomicLong}

import scala.concurrent.ExecutionContext
import scala.jdk.CollectionConverters.*

import cats.effect.{Deferred, IO, Resource}
import cats.syntax.all.*
import com.serenity.app.{AppRuntime, OffscreenWarmUpFrames, RuntimeDisplayState, SdlFramePainter, StartupWarmUp}
import com.serenity.diagnostics.{FrameKind, FrameTimings}
import com.serenity.perf.TypingWhileIndexingProfile.Summary
import com.serenity.rope.Balance
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.{PaintExecutionContext, ScreenIdentity, SurfaceGeometry, SurfaceView}
import com.serenity.ui.sdl.{SdlError, SdlGlWindow}
import com.serenity.ui.skia.SkiaGlPresenter

/** When a frame's draw started on the render thread and when the paint that drew it returned, in nanoseconds. */
final private[perf] case class DrawStamps(started: Long, drawn: Long):
  def drawMs: Double = FrameTimes.ms(started, drawn)

private[perf] object DrawStamps:
  def summary(draws: Vector[DrawStamps]): Summary = Summary.of(draws.map(_.drawMs))

/** The key-to-swap harness's frames, painted as the SDL app paints them (#2380, Stage A3): by the app's own
  * [[SdlFramePainter]], caret included, on a presenter that times its presents into the app's trace, inside
  * `FrameTimings.timedFrame` on a paint thread of its own. So a key's `render` ends once its frame is drawn, as in the
  * app, and the present and swap are in its `paint` (`paint_swap` is the swap).
  */
final private[perf] class SdlAppFrames private (
    presenter: SkiaGlPresenter,
    painter: SdlFramePainter,
    val view: SurfaceView,
    val display: RuntimeDisplayState.Snapshot,
    frameTimings: FrameTimings,
    paintEc: ExecutionContext,
    caretLines: AtomicInteger,
    undrawn: ConcurrentLinkedQueue[String]
):
  private val draws = new ConcurrentLinkedQueue[DrawStamps]()

  def setSwapInterval(interval: Int): IO[Either[SdlError, Unit]] =
    IO.fromFuture(IO(presenter.setSwapInterval(interval)))

  /** `Main`'s `renderFull` for the GUI, less the display, theme and accessibility syncs, which have no window state to
    * follow here.
    */
  val renderFull: AppRuntime.RenderFn = (state, cursorVisible, cursorColor, damage, caches) =>
    frameTimings.timedFrame(FrameKind.Full, paintEc)(
      IO.unit,
      IO(paint(state, cursorVisible, cursorColor, damage, caches))
    )

  /** The draw is queued behind the stamp, so the stamp is taken on the render thread as the draw begins. */
  private def paint(
    state: AppState,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    damage: Damage,
    caches: RenderCaches
  ): Unit =
    val started = new AtomicLong(0L)
    presenter.afterQueued(() => started.set(System.nanoTime()))
    painter.paintFull(state, cursorVisible, cursorColor, display, damage, caches)
    val _ = draws.add(DrawStamps(started.get, System.nanoTime()))

  /** The frames painted since the last call. */
  def takeDraws(): Vector[DrawStamps] =
    val kept = draws.asScala.toVector
    draws.clear()
    kept

  /** How many frames were shown with the focused document's caret on them. */
  def caretFrames: Int = caretLines.get

  /** Why frames could not be drawn, if any could not. */
  def undrawnReasons: List[String] = undrawn.asScala.toList

  /** The app's startup warm-up, run to the end: on a throwaway editor drawn off-screen at this window's size, as
    * `AppRuntime` runs it once the first frame is up. Nothing interrupts it, since no key is typed until it ends.
    */
  def startupWarmUp(initial: AppState)(using Balance): IO[StartupWarmUp.Outcome] =
    Deferred[IO, Unit].flatMap { neverTyped =>
      StartupWarmUp.run(
        initial.persisted.config,
        initial.persisted.theme,
        view.viewportSize,
        OffscreenWarmUpFrames.forTarget(view, () => view.viewportSize, () => display),
        neverTyped
      )
    }

private[perf] object SdlAppFrames:

  private val TextFont = Font(Font.SERIF, Font.PLAIN, 14)
  private val UiFont   = Font(Font.SANS_SERIF, Font.PLAIN, 12)

  def open(
    window: SdlGlWindow,
    geometry: SdlKeyToSwapBenchmark.Geometry,
    codeFont: Font,
    metrics: CellMetrics,
    grid: ViewportSize,
    frameTimings: FrameTimings
  ): Resource[IO, Either[SdlError, SdlAppFrames]] =
    val view    = surfaceView(geometry, metrics, grid)
    val display = snapshot(codeFont, metrics)
    (SkiaGlPresenter.open(window, timings = frameTimings), PaintExecutionContext.resource).tupled.map {
      (opened, paintEc) =>
        opened.map { presenter =>
          val caretLines = new AtomicInteger(0)
          val undrawn    = new ConcurrentLinkedQueue[String]()
          val painter = SdlFramePainter(
            presenter,
            () => view,
            reason =>
              val _ = undrawn.add(reason)
            ,
            frameTimings,
            _ => (),
            line =>
              if line.isDefined then
                val _ = caretLines.incrementAndGet()
          )
          new SdlAppFrames(presenter, painter, view, display, frameTimings, paintEc, caretLines, undrawn)
        }
    }

  private def surfaceView(
    window: SdlKeyToSwapBenchmark.Geometry,
    cells: CellMetrics,
    grid: ViewportSize
  ): SurfaceView =
    val pixels = SurfaceGeometry(
      window.logicalWidth,
      window.logicalHeight,
      DeviceScale(window.scale, window.scale),
      ScreenIdentity(new Object)
    )
    new SurfaceView:
      val metrics: CellMetrics       = cells
      val viewportSize: ViewportSize = grid
      val geometry: SurfaceGeometry  = pixels

  private def snapshot(codeFont: Font, metrics: CellMetrics): RuntimeDisplayState.Snapshot =
    RuntimeDisplayState.Snapshot(
      AwtFonts.spec(codeFont),
      AwtFonts.spec(TextFont),
      AwtFonts.spec(UiFont),
      metrics,
      TestMeasure.cellMetrics(TextFont),
      TestMeasure.cellMetrics(UiFont)
    )
