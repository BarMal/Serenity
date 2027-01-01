package com.serenity.app

import java.nio.file.Files

import com.serenity.ui.benchmark.BenchmarkWindows
import com.serenity.ui.sdl.{Sdl, SdlBenchmarkWindows}
import com.serenity.ui.terminal.SwingBenchmarkWindows

/** The windows `--render-benchmark` draws in, for the window system `--window-host` chose (#2660 J). */
object RenderBenchmarkWindows:

  def forHost(host: WindowHostChoice): Either[String, BenchmarkWindows] = host match
    case WindowHostChoice.Swing => Right(SwingBenchmarkWindows)
    case WindowHostChoice.Sdl3 =>
      val props = sys.props.toMap
      Sdl.load(props, Files.exists(_)).map(SdlBenchmarkWindows(_, SdlSwapInterval.of(props))).left.map(_.describe)
