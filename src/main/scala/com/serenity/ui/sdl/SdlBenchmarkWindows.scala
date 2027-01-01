package com.serenity.ui.sdl

import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong, AtomicReference}
import java.util.concurrent.{CountDownLatch, Semaphore, TimeUnit}

import scala.concurrent.Await
import scala.concurrent.duration.*

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import com.serenity.config.PreferredWindowSize
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage}
import com.serenity.ui.benchmark.{BenchmarkFonts, BenchmarkWindow, BenchmarkWindows, FrameTimer, WindowPx}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.display.ScreenInfo
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.renderer.{FrameOverlay, FrameSurfaceFactory, RenderSurface, RendererCursorOverlay}
import com.serenity.ui.skia.{GlFrameSettings, SkiaCaretCanvases, SkiaGlPresenter}

/** The render benchmark's windows as SDL GL windows of their own (#2660 J). A frame is drawn by the window's GL
  * presenter, the one the application paints with, and timed from the render call to the return of the swap that shows
  * it, through the presenter's after-swap hook. The GL work is not waited for (no `glFinish`), and with no vsync the
  * swap's return is not the frame on the screen: the arm's name says what it times. The swap interval is the
  * application's, from `ui.render.skia_vsync`, as the Swing arm's vsync is. SDL's window draws only with GL, so there
  * is no raster arm, and the surface factory each arm names is not used.
  */
final class SdlBenchmarkWindows(sdl: Sdl, swapInterval: Int, videoDriver: Option[String] = None)
    extends BenchmarkWindows:
  import SdlBenchmarkWindows.*

  private val driverSeen = new AtomicReference[Option[String]](None)

  def windowSystem: String = s"SDL3 (${driverSeen.get.orElse(videoDriver).getOrElse("default video driver")})"

  def screens: ScreenInfo = SdlScreenInfo(sdl, videoDriver)

  override def gpuArm: String     = s"Skia GL (SDL3, swap interval $swapInterval), timed to the swap returning"
  override def rasterArm: Boolean = false

  def open(
    name: String,
    factory: FrameSurfaceFactory,
    size: WindowPx,
    fonts: BenchmarkFonts
  ): Resource[IO, BenchmarkWindow] = openWindow(name, size, fonts)

  private[sdl] def openWindow(
    name: String,
    size: WindowPx,
    fonts: BenchmarkFonts
  ): Resource[IO, SdlBenchmarkWindow] =
    Resource.eval(IO(new SwapWatch)).flatMap { swaps =>
      for
        made <- SdlGlWindow.open(
          sdl,
          SdlGlWindow.Settings(
            s"Serenity render benchmark: $name",
            size.width,
            size.height,
            videoDriver,
            swapInterval,
            RenderThreading.choice(sys.props.toMap)
          )
        )
        window    <- Resource.eval(IO.fromEither(made.leftMap(error => IllegalStateException(error.describe))))
        madeCtl   <- Resource.eval(SdlWindowControl.of(window, fonts.codeMetrics, _ => ()))
        control   <- Resource.eval(IO.fromEither(madeCtl.leftMap(error => IllegalStateException(error.describe))))
        presented <- SkiaGlPresenter.open(window)
        presenter <- Resource.eval(IO.fromEither(presented.leftMap(error => IllegalStateException(error.describe))))
        _         <- Resource.eval(IO(presenter.onRendered(() => swaps.swapped())))
        driver    <- Resource.eval(window.onSdlThread(_.currentVideoDriver))
      yield
        driverSeen.set(driver)
        SdlBenchmarkWindow(window, control, presenter, swaps, fonts)
    }

object SdlBenchmarkWindows:

  private val FrameTimeout = 10.seconds

  /** Released by the presenter's after-swap hook, on the SDL thread, with the time it ran. */
  final private class SwapWatch:
    private val done = new Semaphore(0)
    private val at   = new AtomicLong(0L)

    def swapped(): Unit =
      at.set(System.nanoTime())
      done.release()

    def forget(): Unit =
      val _ = done.drainPermits()

    def await(timeout: FiniteDuration): Option[Long] =
      Option.when(done.tryAcquire(timeout.toMillis, TimeUnit.MILLISECONDS))(at.get)

  /** Carets are kept out of the drawn frame and filled over it as it is presented, as the application's SDL window does
    * ([[com.serenity.app.SdlFramePainter]]), so a caret blink presents the frame again without drawing one.
    */
  final private[sdl] class SdlBenchmarkWindow private[SdlBenchmarkWindows] (
      window: SdlGlWindow,
      control: SdlWindowControl,
      presenter: SkiaGlPresenter,
      swaps: SwapWatch,
      fonts: BenchmarkFonts
  ) extends BenchmarkWindow:

    /** Set when the GL window could not draw a frame: that frame is dropped, never timed. */
    private val failed = new AtomicBoolean(false)

    private val overlay       = new AtomicReference(FrameOverlay.Empty)
    private val caretCanvases = new SkiaCaretCanvases

    private[sdl] def framesDrawn: Int = presenter.drawnFrames

    private[sdl] def framesPresented: Int = presenter.presentedFrames

    def viewportSize: ViewportSize = control.surface.viewportSize

    private def draw(caches: RenderCaches, page: RenderColor)(render: RenderSurface => Unit): Unit =
      val view     = control.surface
      val geometry = view.geometry
      val settings = GlFrameSettings(
        view.metrics,
        fonts.code,
        geometry.logicalWidthPx,
        geometry.logicalHeightPx,
        geometry.deviceScale.x,
        caches.surfaceText,
        caches.backendCaches,
        geometry.identity,
        geometry.windowPixels,
        page
      )
      if Await.result(presenter.draw(settings)(render), FrameTimeout).isLeft then failed.set(true)

    def drawFull(state: AppState, damage: Damage, caches: RenderCaches): Unit =
      draw(caches, state.persisted.theme.background) { surface =>
        overlay.set(
          RendererCursorOverlay.renderWithOverlay(
            state,
            surface,
            control.surface,
            caretCanvases,
            fonts.code,
            fonts.text,
            fonts.ui,
            fonts.uiMetrics,
            BenchmarkWindow.CaretColor,
            damage,
            caches
          )
        )
      }

    def drawCaret(state: AppState, visible: Boolean, caches: RenderCaches): Boolean =
      Option
        .when(presenter.drawnFrames > 0)(
          RendererCursorOverlay.caretsOver(
            state,
            control.surface,
            caretCanvases,
            fonts.code,
            fonts.text,
            fonts.ui,
            fonts.uiMetrics,
            BenchmarkWindow.CaretColor,
            caches
          )
        )
        .flatten
        .map(over => overlay.updateAndGet(_.copy(carets = if visible then over else Nil)))
        .isDefined

    /** One frame at a time: the draw, then a present of it with its carets, then the swap's return, as
      * SdlPresentedFrames does.
      */
    def timed(render: => Unit): Option[FrameTimer.Sample] =
      failed.set(false)
      val start = System.nanoTime()
      render
      Await.result(presenter.drained(), FrameTimeout)
      if failed.get then None
      else
        swaps.forget()
        val shown = overlay.get
        presenter.showOverlay(shown.thumbs, shown.carets)
        swaps.await(FrameTimeout).map(at => FrameTimer.Sample(at - start, endedBeforeReturn = false))

    def resize(size: WindowPx): Unit = control.resizeToPreferred(PreferredWindowSize(size.width, size.height))

    def currentSize: WindowPx =
      val size = control.currentPreferredWindowSize
      WindowPx(size.width, size.height)

    def canvasPixels: WindowPx =
      val geometry = control.surface.geometry
      WindowPx(geometry.deviceWidthPx, geometry.deviceHeightPx)

    def deviceScale: Double          = control.surface.geometry.deviceScale.x
    def facts: BenchmarkWindow.Facts = BenchmarkWindow.Facts(Some("OPENGL"), None, None)

    /** SDL runs posted tasks in order, so once this one has run, every resize asked before it has been handed to SDL.
      */
    def settle(): Unit =
      val reached = new CountDownLatch(1)
      window.post(_ => reached.countDown())
      val _ = reached.await(FrameTimeout.toMillis, TimeUnit.MILLISECONDS)
