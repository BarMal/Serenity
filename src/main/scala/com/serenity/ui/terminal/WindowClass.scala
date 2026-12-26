package com.serenity.ui.terminal

import java.awt.{GraphicsEnvironment, Toolkit}

import scala.util.Try

import cats.effect.IO

/** The name Linux docks, window switchers and desktop entries know Swing windows by (#3142). */
object WindowClass:

  /** Loads AWT's toolkit on the thread `named` makes, whose class becomes the name. It has to come before anything else
    * that loads the toolkit, and costs no more than the first window would have paid. A failure is left for that window
    * to meet, where it is reported.
    */
  def takeFrom(named: Runnable => Thread): IO[Unit] =
    IO.whenA(System.getProperty("os.name").toLowerCase.contains("linux"))(
      IO.blocking {
        if !GraphicsEnvironment.isHeadless then
          val loader = named(() => Try(Toolkit.getDefaultToolkit): Unit)
          loader.start()
          loader.join()
      }
    )
