package com.serenity.app

import cats.effect.IO
import com.serenity.diagnostics.Trace
import com.serenity.state.models.AppState
import com.serenity.ui.host.{WindowHost, WindowTitle}
import org.typelevel.log4cats.Logger

/** What a window is brought up to before each frame is drawn into it. */
object WindowFrameSync:

  def displayMetrics(host: WindowHost, displayState: RuntimeDisplayState)(using Logger[IO]): IO[Unit] =
    Trace.timed("render.syncDisplayMetrics") {
      IO {
        val display = displayState.snapshot
        if host.view.metrics != display.codeMetrics then
          host.control.updateMetrics(display.codeMetrics, display.uiMetrics)
      }
    }

  def chromeTheme(host: WindowHost, state: AppState)(using Logger[IO]): IO[Unit] =
    Trace.timed("render.syncChromeTheme") {
      IO(host.control.updateChromeTheme(state.persisted.theme)) >>
        IO(host.control.setTitle(WindowTitle.from(state)))
    }
