package com.serenity.ui.terminal

import cats.effect.IO
import com.serenity.app.PixelClock.Screen
import com.serenity.app.{RendererTrialWindow, TrialHost, WindowHostChoice}

/** The Swing window for the renderer trial: driven by [[SwingTrialDriver]], read by [[RobotScreen]]. */
final class SwingTrialHost(host: SwingWindowHost) extends TrialHost:
  private val trialDriver = SwingTrialDriver(host, AwtScreenInfo)
  private def canvas      = host.window.canvas

  def driver: RendererTrialWindow.Driver = trialDriver
  def fitToScreen: IO[Unit]              = trialDriver.fitToScreen
  def pixelScreen: Option[IO[Screen]]    = Some(RobotScreen())
  def scale: Double                      = SwingCanvasGeometry.deviceScaleOf(canvas).x

  def canvasPixels: IO[Long] = IO {
    val scale = SwingCanvasGeometry.deviceScaleOf(canvas)
    (canvas.getWidth * scale.x).round * (canvas.getHeight * scale.y).round
  }

  def renderApi: IO[Option[String]] = IO(host.window.layerPresenter.map(_.renderApi))
  def device: IO[Option[String]]    = IO(host.window.layerPresenter.flatMap(_.deviceName))
  def windowHost: WindowHostChoice  = WindowHostChoice.Swing
