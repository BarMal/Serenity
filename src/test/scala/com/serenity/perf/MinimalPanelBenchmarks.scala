package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.config.{AppConfig, DockedCornerStyle}
import com.serenity.keystroke.events.ScrollDown
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.updateState
import com.serenity.state.models.{AppState, SurfaceContent, SurfaceId}
import com.serenity.testkit.StateManagerOwner
import com.serenity.ui.layout.PanelPosition
import com.serenity.{DockedPanelFixtures, SkiaFrames}

/** Typing and scrolling in the minimal layout beside a docked outline, flush and floating, so what the margin round
  * floating chrome costs a frame is read from two rows of one run.
  */
private[perf] object MinimalPanelBenchmarks:

  given Balance = Balance.default

  private val outlineId = SurfaceId("outline")

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    List(DockedCornerStyle.Flush, DockedCornerStyle.Floating).flatMap(rows)

  private def rows(style: DockedCornerStyle)(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    lazy val (before, typed, scrolled) = states(style)
    val prefix                         = s"laptop.render.minimal_panel_${style.configKey}"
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

  private def states(style: DockedCornerStyle)(using IORuntime, StateManagerOwner): (AppState, AppState, AppState) =
    val (stateManager, _) =
      LaptopFrameBenchmarks.proseStateManager(config = AppConfig.default.withDockedCornerStyle(style))
    stateManager
      .updateState(DockedPanelFixtures.dock(_, outlineId, SurfaceContent.Outline(Nil), PanelPosition.Right, 40))
      .unsafeRunSync()
    val (before, typed) = TypingTransition.of(stateManager)
    stateManager.applyEvent(ScrollDown(3)).unsafeRunSync()
    (before, typed, stateManager.getCurrentState.unsafeRunSync())
