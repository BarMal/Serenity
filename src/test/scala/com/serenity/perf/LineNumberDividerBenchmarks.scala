package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.SkiaFrames
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, LineNumberDivider}
import com.serenity.keystroke.events.ScrollDown
import com.serenity.rope.Balance
import com.serenity.state.models.AppState
import com.serenity.testkit.StateManagerOwner

/** Typing and scrolling beside line numbers with each divider, so what one costs over another is read from one run. */
private[perf] object LineNumberDividerBenchmarks:

  given Balance = Balance.default

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    LineNumberDivider.values.toList.flatMap(rows)

  private def rows(divider: LineNumberDivider)(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    lazy val (before, typed, scrolled) = states(divider)
    val prefix                         = s"laptop.render.line_number_divider_${divider.configKey}"
    List(
      LaptopFrameBenchmarks.typingFrameRow(
        s"$prefix.typing_frame_2x.skia_raster",
        LaptopFrameBenchmarks.AlternatingTransition(SkiaFrames, before, typed)
      ),
      LaptopFrameBenchmarks.scrollFrameRow(
        s"$prefix.scroll_frame_2x.skia_raster",
        LaptopFrameBenchmarks.AlternatingTransition(SkiaFrames, typed, scrolled)
      )
    )

  private def states(divider: LineNumberDivider)(using IORuntime, StateManagerOwner): (AppState, AppState, AppState) =
    val (stateManager, _) = LaptopFrameBenchmarks.proseStateManager(
      config = AppConfig.conventional.withLineNumbers(true).withLineNumberDivider(divider)
    )
    val (before, typed) = TypingTransition.of(stateManager)
    stateManager.applyEvent(ScrollDown(3)).unsafeRunSync()
    (before, typed, stateManager.getCurrentState.unsafeRunSync())
