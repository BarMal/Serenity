package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*
import scala.concurrent.{Await, Future}

import cats.effect.unsafe.implicits.global
import com.serenity.ChromeOn
import com.serenity.app.{PanelAnimator, PanelClock, RuntimeDisplayState, SdlFramePainter, SdlGuiWindow}
import com.serenity.config.AppConfig
import com.serenity.diagnostics.FrameTimings
import com.serenity.keystroke.events.Event
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{StateManagerOwner, TestFontSpecs, TestMeasure}
import com.serenity.ui.animation.{AnimationPose, AnimationSchedule, PanelMove, Transition}
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.display.RefreshRate
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.{DevicePixels, ScreenIdentity, SurfaceGeometry, SurfaceView}
import com.serenity.ui.skia.SkiaGlPresenter

/** An editor painted into `presenter` by the application's own painter, with the clock left to the caller. */
final private[perf] class FadingEditor(
    presenter: SkiaGlPresenter,
    widthPx: Int,
    heightPx: Int,
    scale: Double,
    config: AppConfig = FadingEditor.animated,
    systemReducesMotion: Boolean = false
)(using StateManagerOwner):
  import FadingEditor.{given, *}

  private val identity = ScreenIdentity(new Object)
  private val grid     = metrics.viewportSize(widthPx, heightPx)

  private val view = new SurfaceView:
    def metrics: CellMetrics       = LaptopFrameBenchmarks.cellMetrics
    def viewportSize: ViewportSize = grid
    def geometry: SurfaceGeometry =
      SurfaceGeometry(
        widthPx,
        heightPx,
        DeviceScale(scale, scale),
        identity,
        Some(DevicePixels((widthPx * scale).toInt, (heightPx * scale).toInt))
      )

  private val (manager, _) =
    LaptopFrameBenchmarks.proseStateManager(paragraphs = 30, config, cursorLine = 2, grid = grid)
  private val asked    = new AtomicReference(Option.empty[PanelMove])
  private val posed    = new AtomicReference(Option.empty[AnimationPose])
  private val failures = new AtomicReference(Vector.empty[String])
  private val shown    = new AtomicReference(manager.getCurrentState.unsafeRunSync())

  val caches   = TestMeasure.renderCaches()
  val animator = PanelAnimator(SdlGuiWindow.stageOf(presenter))
  presenter.panelFrom(() => animator.shown)

  private val painter = SdlFramePainter(
    presenter,
    () => view,
    reason => failures.updateAndGet(_ :+ reason): Unit,
    FrameTimings(),
    _ => (),
    _ => (),
    animator,
    new PanelClock:
      def play(move: PanelMove): Unit = asked.set(Some(move))
      def stop(): Unit                = asked.set(None)
    ,
    () => systemReducesMotion
  )

  def moves: Option[PanelMove] = asked.get

  def reported: Vector[String] = failures.get

  private def await[A](future: Future[A]): A = Await.result(future, 60.seconds)

  private def paint(state: AppState, damage: Damage, cursorVisible: Boolean): Unit =
    painter.paintFull(state, cursorVisible, None, display, damage, caches)
    await(presenter.drained())

  def start(): Unit = paint(shown.get, Damage.Everything, cursorVisible = true)

  def after(event: Event): Unit =
    handle(event)
    paintLatest()

  /** What the editor makes of `event`, not painted yet. */
  def handle(event: Event): Unit =
    manager.applyEvent(event).unsafeRunSync()
    manager.runtimeLifecycle.awaitEffects.unsafeRunSync()

  /** Waits until the GPU has nothing left to do, so that what is timed next does not wait for what came before. */
  def settle(): Unit =
    presenter.presentPanel()
    await(presenter.drained())

  def paintLatest(): Unit =
    val next   = manager.getCurrentState.unsafeRunSync()
    val before = shown.getAndSet(next)
    paint(next, DamageProducer.forTransition(before, next), cursorVisible = true)

  def blink(cursorVisible: Boolean): Unit =
    painter.paintCursor(shown.get, cursorVisible, None, display, Damage.Nothing, caches)
    await(presenter.drained())

  private def transition(): (PanelMove, Transition) =
    val move = asked.get.getOrElse(sys.error("no move was asked for"))
    move -> Transition(posed.get.getOrElse(move.from), move.to, move.duration, fadeShare = move.fadeShare)

  /** Every pose of the move asked for, as the clock ticks them at `hz`. */
  def poses(hz: Double): Vector[AnimationPose] =
    val (move, path) = transition()
    val interval     = AnimationSchedule.frameInterval(RefreshRate(hz, assumed = false))
    (0L to AnimationSchedule.lastTick(interval, move.duration)).toVector.map(tick =>
      path.poseAt(AnimationSchedule.timeOf(tick, interval, move.duration))
    )

  def pose(next: AnimationPose): Unit =
    posed.set(Some(next))
    animator.onPose(Some(next)).unsafeRunSync()

  def finish(): Unit =
    posed.set(None)
    animator.onPose(None).unsafeRunSync()
    asked.set(None)

  def play(hz: Double): Int =
    val all = poses(hz)
    all.foreach(pose)
    finish()
    all.size

private[perf] object FadingEditor:

  given Balance = Balance.default

  val animated: AppConfig = ChromeOn.config
  val still: AppConfig    = animated.withSurfaceConfig(animated.surfaceConfig.copy(panelAnimation = false))

  private val metrics = LaptopFrameBenchmarks.cellMetrics
  private val uiFont  = TestFontSpecs.logical("SansSerif", 12f)

  private val display = RuntimeDisplayState.Snapshot(
    LaptopFrameBenchmarks.codeFont,
    LaptopFrameBenchmarks.textFont,
    uiFont,
    metrics,
    metrics,
    TestMeasure.cellMetrics(uiFont)
  )
