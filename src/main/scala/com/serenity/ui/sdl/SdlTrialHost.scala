package com.serenity.ui.sdl

import java.util.concurrent.atomic.AtomicBoolean

import scala.concurrent.duration.*

import cats.effect.IO
import com.serenity.app.PixelClock.{Region, Screen}
import com.serenity.app.RendererWorkload.Step
import com.serenity.app.{RendererTrialWindow, TrialHost, TrialWindowSize, WindowHostChoice}
import com.serenity.config.PreferredWindowSize

/** The SDL window for the renderer trial (#2660 J). A native Wayland window cannot learn where it is on the screen, nor
  * be read by `java.awt.Robot`, so there is no pixel clock: the trial times it by the app's own stamps, as it does the
  * Swing window when asked to compare the two.
  */
final class SdlTrialHost(window: SdlGlWindow, control: SdlWindowControl, host: SdlWindowHost) extends TrialHost:
  import SdlTrialHost.*

  private val grown = new AtomicBoolean(false)

  val driver: RendererTrialWindow.Driver = new RendererTrialWindow.Driver:
    def typeCharacter(char: Char): IO[Unit] = host.typeCharacter(char)
    def pressPageDown: IO[Unit]             = host.pressPageDown
    def toggleTheme: IO[Unit]               = host.toggleTheme
    def dismissNotices: IO[Unit]            = host.pressEscape

    def resize: IO[Unit] = IO {
      val size    = control.currentPreferredWindowSize
      val growing = !grown.get()
      control.resizeToPreferred(size.copy(width = size.width + (if growing then ResizeStep else -ResizeStep)))
      grown.set(growing)
    }

    override def caretLine: IO[Option[Int]] = IO(control.paintedCaretLine)

    /** The whole window: only a pixel clock reads a region, and this window has none. */
    def watchedFor(step: Step): IO[Region] = IO {
      val geometry = control.surface.geometry
      Region(0, 0, geometry.logicalWidthPx, geometry.logicalHeightPx)
    }

  def fitToScreen: IO[Unit] =
    window.onSdlThread(_.displaySize(window.handle)).flatMap {
      case Some((width, height)) =>
        val units  = control.windowUnits
        val wanted = TrialWindowSize.forScreen(units.toLogical(width), units.toLogical(height), ResizeStep)
        IO(control.resizeToPreferred(wanted)) *> laidOut(wanted)
      case None => IO.raiseError(new IllegalStateException("SDL reports no display to fit the trial window to"))
    }

  /** A tiling compositor keeps its own size, which the trial then measures at, so this waits only so long. */
  private def laidOut(wanted: PreferredWindowSize): IO[Unit] =
    def poll(left: Int): IO[Unit] =
      IO(control.currentPreferredWindowSize == wanted).flatMap(done =>
        if done || left == 0 then IO.unit else IO.sleep(LayoutPoll) *> poll(left - 1)
      )
    poll(LayoutPolls)

  def pixelScreen: Option[IO[Screen]] = None
  def scale: Double                   = control.surface.geometry.deviceScale.x

  def canvasPixels: IO[Long] = IO {
    val geometry = control.surface.geometry
    geometry.deviceWidthPx.toLong * geometry.deviceHeightPx
  }

  def renderApi: IO[Option[String]] = IO.pure(Some("OPENGL"))
  def device: IO[Option[String]]    = window.renderer.map(Some(_))
  def windowHost: WindowHostChoice  = WindowHostChoice.Sdl3

object SdlTrialHost:
  private val ResizeStep  = 80
  private val LayoutPoll  = 50.millis
  private val LayoutPolls = 40
