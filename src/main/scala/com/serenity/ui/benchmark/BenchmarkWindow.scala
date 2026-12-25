package com.serenity.ui.benchmark

import cats.effect.{IO, Resource}
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.display.ScreenInfo
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.{FontSpec, FrameSurfaceFactory}
import com.serenity.ui.terminal.LayerDrawStats

/** The fonts the benchmark's document is drawn with. */
final case class BenchmarkFonts(
    code: FontSpec,
    text: FontSpec,
    ui: FontSpec,
    codeMetrics: CellMetrics,
    uiMetrics: CellMetrics
)

/** A window the render benchmark draws its frames in, whichever window system it is (#2660). */
trait BenchmarkWindow:
  def viewportSize: ViewportSize
  def drawFull(state: AppState, damage: Damage, caches: RenderCaches): Unit

  /** Draws only the caret over the frame shown, or says there was no frame to draw it over. */
  def drawCaret(state: AppState, visible: Boolean, caches: RenderCaches): Boolean

  /** The time from calling `draw` to the presentation of what it drew, or `None` if nothing was presented. */
  def timed(draw: => Unit): Option[FrameTimer.Sample]

  /** Asks the window system for `size`; the caller waits for it on [[currentSize]]. */
  def resize(size: WindowPx): Unit
  def currentSize: WindowPx
  def canvasPixels: WindowPx
  def deviceScale: Double
  def facts: BenchmarkWindow.Facts

  /** Returns once the window system has handled what was asked of it so far. */
  def settle(): Unit

object BenchmarkWindow:

  /** What the window says of how it presents frames, for the report. */
  final case class Facts(renderApi: Option[String], layers: Option[Int], draws: Option[LayerDrawStats])

  val CaretColor: Option[RenderColor] = Some(RenderColor.fromRgba(255, 255, 255))

/** Opens the benchmark's windows in one window system. */
trait BenchmarkWindows:

  /** What the report names the window system by. */
  def windowSystem: String

  /** The screen this window system opens its windows on, asked of the window system itself. */
  def screens: ScreenInfo

  /** What the report calls the arm drawn with the window's GPU layer, saying what its frames are timed to. */
  def gpuArm: String = "Skia layer"

  /** Whether the window can also be drawn through the Skia CPU raster, the benchmark's second arm. */
  def rasterArm: Boolean = true

  /** A shown window of `size` for the arm `name`, drawing through `factory`, closed when released. */
  def open(
    name: String,
    factory: FrameSurfaceFactory,
    size: WindowPx,
    fonts: BenchmarkFonts
  ): Resource[IO, BenchmarkWindow]
