package com.serenity.ui.terminal

import java.awt.Dimension
import java.util.concurrent.locks.LockSupport
import javax.swing.SwingUtilities

import cats.effect.{IO, Resource}
import com.serenity.config.{PreferredWindowSize, WindowChromeMode}
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage}
import com.serenity.ui.benchmark.{BenchmarkFonts, BenchmarkWindow, BenchmarkWindows, FrameTimer, WindowPx}
import com.serenity.ui.display.ScreenInfo
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.renderer.{FrameSurfaceFactory, RendererCursorOverlay}
import com.serenity.ui.skia.SkiaLayerHost

/** The render benchmark's windows as Swing windows of their own, one per arm. */
object SwingBenchmarkWindows extends BenchmarkWindows:

  def windowSystem: String = java.awt.Toolkit.getDefaultToolkit.getClass.getName

  def screens: ScreenInfo = AwtScreenInfo

  def open(
    name: String,
    factory: FrameSurfaceFactory,
    size: WindowPx,
    fonts: BenchmarkFonts
  ): Resource[IO, BenchmarkWindow] =
    Resource.make(IO.blocking(shown(name, factory, size, fonts)))(window => IO.blocking(window.close()))

  private def shown(
    name: String,
    factory: FrameSurfaceFactory,
    size: WindowPx,
    fonts: BenchmarkFonts
  ): SwingBenchmarkWindow =
    val window = new SwingWindow(
      new Dimension(size.width, size.height),
      fonts.codeMetrics,
      WindowChromeMode.Auto,
      fonts.codeMetrics,
      windowTitle = s"Serenity render benchmark: $name"
    )
    window.start()
    settle()
    SwingBenchmarkWindow(window, factory, fonts)

  private[terminal] def settle(): Unit =
    SwingUtilities.invokeAndWait(() => ())
    SwingUtilities.invokeAndWait(() => ())

  /** A frame is over once nothing has been presented for this long; one with no presentation by the cap is dropped. */
  private val QuietNanos     = 15_000_000L
  private val DropAfterNanos = 3_000_000_000L

  final private class SwingBenchmarkWindow(window: SwingWindow, factory: FrameSurfaceFactory, fonts: BenchmarkFonts)
      extends BenchmarkWindow:

    def viewportSize: ViewportSize = window.viewportSize

    def drawFull(state: AppState, damage: Damage, caches: RenderCaches): Unit =
      val _ = RendererCursorOverlay.renderWithCursorOverlay(
        state,
        window,
        fonts.code,
        fonts.text,
        fonts.ui,
        fonts.uiMetrics,
        BenchmarkWindow.CaretColor,
        damage,
        caches,
        factory
      )

    def drawCaret(state: AppState, visible: Boolean, caches: RenderCaches): Boolean =
      RendererCursorOverlay.renderCursorOnly(
        state,
        visible,
        window,
        fonts.code,
        fonts.text,
        fonts.ui,
        fonts.uiMetrics,
        BenchmarkWindow.CaretColor,
        caches
      )

    /** From the render call to the last time the canvas painted (raster) or the layer drew (layer) for it. */
    def timed(draw: => Unit): Option[FrameTimer.Sample] =
      val timer =
        new FrameTimer(() => System.nanoTime(), () => LockSupport.parkNanos(1_000_000L), QuietNanos, DropAfterNanos)
      window.setOnFramePresented(() => timer.presented(window.shownFrames))
      val start = System.nanoTime()
      draw
      timer.await(start, window.publishedFrames)

    def resize(size: WindowPx): Unit =
      window.resizeToPreferred(PreferredWindowSize(size.width, size.height), recentre = false)

    def currentSize: WindowPx =
      val size = window.currentPreferredWindowSize
      WindowPx(size.width, size.height)

    def canvasPixels: WindowPx =
      val (width, height) = window.canvasDevicePixels
      WindowPx(width, height)

    def deviceScale: Double = SwingCanvasGeometry.deviceScaleOf(window.canvas).x

    def facts: BenchmarkWindow.Facts =
      BenchmarkWindow.Facts(
        window.layerPresenter.map(_.renderApi),
        window.layerPresenter.map(_ => SkiaLayerHost.layersOn(window.canvas)),
        window.layerPresenter.map(_.drawStats)
      )

    def settle(): Unit = SwingBenchmarkWindows.settle()

    def close(): Unit =
      window.stop()
      settle()
