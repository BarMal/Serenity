package com.serenity.perf

import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.{ConcurrentLinkedQueue, Semaphore, TimeUnit}

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.{IO, Resource}
import com.serenity.diagnostics.FrameTimings
import com.serenity.ui.layout.PixelRect
import com.serenity.ui.renderer.{CaretPaint, RenderSurface}
import com.serenity.ui.sdl.{Sdl, SdlError, SdlGlWindow, SdlWindow, WindowBuffers}
import com.serenity.ui.skia.{GlFrameSettings, SkiaGlPresenter}

/** The clock readings the presenter's own hooks give: `beforeSwap` runs on the render thread just before the swap and
  * `onRendered` just after it. `finish` is `glFinish` or nothing; run after the draw and before the swap, it moves the
  * GPU's work into those rows instead of leaving it to surface in the swap. With `timings`, the app's own key-latency
  * trace is told when the frame was handed over, when its present started and when the swap returned.
  */
final private[perf] class SdlPresentWatch(
    clock: () => Long,
    finish: () => Unit,
    timings: Option[FrameTimings] = None
):
  private val paintStartedAt = new AtomicLong(0L)
  private val drawn          = new AtomicLong(0L)
  private val presentStart   = new AtomicLong(0L)
  private val presentEnd     = new AtomicLong(0L)
  private val swapEnd        = new AtomicLong(0L)
  private val rendered       = new Semaphore(0)

  def markDrawn(): Unit =
    finish()
    drawn.set(clock())

  /** Published first: a paint shows only the frames already published when it starts, so a present that began first
    * would leave its own frame, and the keys in it, waiting for a paint that may never come.
    */
  def beginPresent(): Unit =
    timings.foreach(_.framePublished())
    presentStart.set(clock())
    timings.foreach(frameTimings => paintStartedAt.set(frameTimings.paintStarted()))

  def beforeSwap(sdl: Sdl): Unit =
    finish()
    presentEnd.set(clock())

  def afterSwap(): Unit =
    swapEnd.set(clock())
    timings.foreach(_.paintFinished(paintStartedAt.get))
    rendered.release()

  def awaitRendered(timeout: FiniteDuration): Boolean = rendered.tryAcquire(timeout.toMillis, TimeUnit.MILLISECONDS)

  def stamps(requested: Long): FrameStamps =
    FrameStamps(requested, drawn.get, presentStart.get, presentEnd.get, swapEnd.get)

/** A presenter on a real GL window, driven one frame at a time and stamped at each step (#2380). Every step is queued
  * on the render thread behind the one before it, so the stamps are taken where the work happens; the benchmark's own
  * thread only waits for the swap to return before it starts the next frame.
  */
final private[perf] class SdlPresentedFrames private (
    presenter: SkiaGlPresenter,
    watch: SdlPresentWatch,
    settings: GlFrameSettings,
    clock: () => Long
):
  private val taken = new ConcurrentLinkedQueue[FrameStamps]()

  def presentedFrames: Int = presenter.presentedFrames

  def setSwapInterval(interval: Int): IO[Either[SdlError, Unit]] =
    IO.fromFuture(IO(presenter.setSwapInterval(interval)))

  /** Draws one frame with `render`, presents it and waits for the swap to return. */
  def frame(render: RenderSurface => Unit): Unit =
    val requested = clock()
    val drawing   = presenter.draw(settings)(render)
    presenter.afterQueued(() => watch.markDrawn())
    Await.result(drawing, SdlPresentedFrames.FrameTimeout) match
      case Left(reason) => throw new IllegalStateException(reason)
      case Right(())    => ()
    Await.result(presenter.drained(), SdlPresentedFrames.FrameTimeout)
    presentAt(requested)(presenter.requestPresent())

  /** Presents the last frame again with `carets` over it and waits for the swap to return: a blink draws no frame. */
  def carets(carets: List[CaretPaint]): Unit =
    val requested = clock()
    presenter.afterQueued(() => watch.markDrawn())
    presentAt(requested)(presenter.showCarets(carets))

  /** What `render` draws, as a picture that covers the whole window. Run `use` with what shows it at an
    * opacity over the last frame: presents that draw no frame.
    */
  def withWholePicture[A](render: RenderSurface => Unit)(use: (Float => Unit) => A): A =
    val area = PixelRect(0, 0, settings.logicalWidthPx, settings.logicalHeightPx)
    val picture = Await.result(presenter.pictured(settings, area)(render), SdlPresentedFrames.FrameTimeout) match
      case Left(reason)   => throw new IllegalStateException(reason)
      case Right(picture) => picture
    def showAt(opacity: Float): Unit =
      val requested = clock()
      presenter.afterQueued(() => watch.markDrawn())
      presentAt(requested)(presenter.showPanel(Some(picture.copy(opacity = opacity))))
    try use(showAt)
    finally
      presentAt(clock())(presenter.showPanel(None))
      presenter.release(picture)

  private def presentAt(requested: Long)(present: => Unit): Unit =
    presenter.afterQueued(() => watch.beginPresent())
    present
    if !watch.awaitRendered(SdlPresentedFrames.FrameTimeout) then
      throw new IllegalStateException("the frame was never swapped")
    val _ = taken.add(watch.stamps(requested))

  /** The stamps of the frames presented since the last call, which starts the next run. */
  def takeStamps(): Vector[FrameStamps] =
    val kept = taken.asScala.toVector
    taken.clear()
    kept

  /** The stamps of `frames` runs of `step`, after `warmup` runs that are not kept. */
  def measure(warmup: Int, frames: Int)(step: () => Unit): Vector[FrameStamps] =
    Vector.fill(warmup)(()).foreach(_ => step())
    taken.clear()
    Vector.fill(frames)(()).foreach(_ => step())
    taken.asScala.toVector

private[perf] object SdlPresentedFrames:

  private val FrameTimeout = 10.seconds

  /** `finish` runs on the render thread after each draw and before each swap. */
  def open(
    window: SdlGlWindow,
    settings: GlFrameSettings,
    finish: Option[() => Unit],
    frameTimings: Option[FrameTimings] = None,
    buffers: (Sdl, SdlWindow) => WindowBuffers = WindowBuffers.of
  ): Resource[IO, Either[SdlError, SdlPresentedFrames]] =
    val watch = SdlPresentWatch(System.nanoTime, finish.getOrElse(() => ()), frameTimings)
    SkiaGlPresenter
      .open(window, watch.beforeSwap, buffers = buffers)
      .map(_.map { presenter =>
        presenter.onRendered(() => watch.afterSwap())
        new SdlPresentedFrames(presenter, watch, settings, System.nanoTime)
      })
