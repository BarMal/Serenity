package com.serenity.ui.terminal

import java.awt.{GraphicsEnvironment, Toolkit}

import scala.util.Try

import cats.effect.IO
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.display.{RefreshRate, Screen, ScreenInfo}

/** AWT's default screen device: the only place that reads it. */
object AwtScreenInfo extends ScreenInfo:

  def defaultScreen: IO[Option[Screen]] =
    IO.blocking {
      if GraphicsEnvironment.isHeadless then None
      else
        Try {
          val device    = GraphicsEnvironment.getLocalGraphicsEnvironment.getDefaultScreenDevice
          val config    = device.getDefaultConfiguration
          val bounds    = config.getBounds
          val insets    = Toolkit.getDefaultToolkit.getScreenInsets(config)
          val transform = config.getDefaultTransform
          Screen(
            width = bounds.width,
            height = bounds.height,
            usableWidth = bounds.width - insets.left - insets.right,
            usableHeight = bounds.height - insets.top - insets.bottom,
            scale = DeviceScale(transform.getScaleX.max(1.0), transform.getScaleY.max(1.0)),
            refresh = RefreshRate.of(device.getDisplayMode.getRefreshRate)
          )
        }.toOption
    }
