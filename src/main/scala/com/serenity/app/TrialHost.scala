package com.serenity.app

import cats.effect.IO
import com.serenity.app.PixelClock.Screen

/** What a window host gives the renderer trial (#2618), whichever window system it is (#2660): a driver for its window,
  * the facts the trial line reports, and the screen as the display shows it where the host can read it.
  */
trait TrialHost:
  def driver: RendererTrialWindow.Driver

  /** Sizes the window for the trial and waits until it is laid out at that size. */
  def fitToScreen: IO[Unit]

  /** The screen for the pixel clock, or `None` where it cannot be read from here (a native Wayland window cannot learn
    * where it is on the screen); the trial is then timed by the app's own stamps alone.
    */
  def pixelScreen: Option[IO[Screen]]

  /** Device pixels per logical one. */
  def scale: Double
  def canvasPixels: IO[Long]
  def renderApi: IO[Option[String]]
  def device: IO[Option[String]]

  /** The window system that draws the trial's frames, which the trial line names. */
  def windowHost: WindowHostChoice
