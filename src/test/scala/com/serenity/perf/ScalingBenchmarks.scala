package com.serenity.perf

import java.util.concurrent.atomic.AtomicInteger

import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.{PageDown, ScrollDown}
import com.serenity.rope.Balance
import com.serenity.state.manager.ScrollCountExecutor
import com.serenity.state.models.{AppState, BufferId}
import com.serenity.testkit.{StateManagerOwner, TestMeasure}

/** Rows for how performance scales with many open buffers and with split panes (#2478), each with a hypothesis it can
  * refute. They only record: the #2478 section of `scripts/perf-gate-excluded-rows.txt` keeps the gate off them until
  * the numbers have been read.
  *
  *   - `buffers.switch_cold_frame.open_N.<kind>`: the cold frame after a tab switch, with `N` buffers open and the same
  *     content on screen, so the difference between `open_1` and `open_20` is the cost of the buffers that are not
  *     shown.
  *   - `panes.split{1,2,4}.<frame>`: a typing, a one-line scroll and a page-down frame with a different buffer in each
  *     pane; `split1` is the control, built from the same code.
  *   - `scrollbar.four_panes.all_bars`: the first frame of four panes together, to the moment the last bar is counted.
  */
private[perf] object ScalingBenchmarks:

  given Balance = Balance.default

  import MultiBufferFixture.Kind

  // The laptop render rows' counts, which these rows' frames are drawn the same way as.
  private val Warmups    = 2
  private val Iterations = 12

  private lazy val image = LaptopFrameBenchmarks.frameImage()

  def benchmarks()(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    coldFrames ++ splitFrames ++ List(lateBars)

  private def coldFrames: List[BenchmarkRunner.Benchmark] =
    for
      open <- List(1, 20)
      kind <- Kind.values.toList
    yield switchColdFrame(kind, open)

  private def switchColdFrame(kind: Kind, open: Int): BenchmarkRunner.Benchmark =
    lazy val base = MultiBufferFixture.state(kind, open, MultiBufferFixture.LaptopSize)
    // Every buffer but the first, one after another; the single buffer when only one is open.
    lazy val shown =
      if open == 1 then Vector(base)
      else (2 to open).map(index => MultiBufferFixture.switchTo(base, BufferId(index))).toVector
    val next                       = new AtomicInteger(0)
    def coldFrame(state: AppState) = LaptopFrameBenchmarks.renderedFrame(state, TestMeasure.renderCaches(), image)
    BenchmarkRunner.Benchmark.building(shown)(
      BenchmarkRunner.Benchmark(
        s"buffers.switch_cold_frame.open_$open.${kind.label}.skia_raster",
        Warmups,
        Iterations,
        () =>
          assert(shown.forall(_.focusedBufferId.isDefined), "a switch left no buffer shown")
          assert(
            shown.map(_.focusedBufferId).distinct.size == shown.size,
            s"the switches did not each show a different buffer: ${shown.map(_.focusedBufferId)}"
          )
          assert(LaptopFrameBenchmarks.hasPixels(coldFrame(shown.head)), "the cold frame drew nothing")
        ,
        () => coldFrame(shown(next.getAndIncrement() % shown.size))
      )
    )

  private val frames: List[(String, MultiPaneSession => (AppState, AppState))] =
    List(
      "typing_frame"      -> (_.typing()),
      "scroll_line_frame" -> (_.transition(ScrollDown(1))),
      "page_down_frame"   -> (_.transition(PageDown))
    )

  private def splitFrames(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    for
      panes            <- List(1, 2, 4)
      (action, change) <- frames
    yield splitFrame(panes, action, change)

  private def splitFrame(
    panes: Int,
    action: String,
    change: MultiPaneSession => (AppState, AppState)
  )(using IORuntime, StateManagerOwner): BenchmarkRunner.Benchmark =
    val name = s"panes.split$panes.$action.skia_raster"

    lazy val session    = MultiPaneSession.open(panes, MultiBufferFixture.LaptopSize)
    lazy val changed    = change(session)
    lazy val transition = LaptopFrameBenchmarks.rasterTransition(changed._1, changed._2)
    BenchmarkRunner.Benchmark.building(transition)(
      BenchmarkRunner.Benchmark(
        name,
        Warmups,
        Iterations,
        () => verifySplitFrames(name, transition),
        () => transition.nextFrame()
      )
    )

  /** A damaged frame must match a cold one pixel for pixel, at an edge two panes share as everywhere else (#2481). */
  private def verifySplitFrames(
    name: String,
    transition: LaptopFrameBenchmarks.AlternatingTransition
  ): Unit =
    List.fill(2)(()).foreach { _ =>
      val (expected, drawn) = transition.drawNext()
      val differing = LaptopFrameBenchmarks.differingPixels(drawn, LaptopFrameBenchmarks.rasterColdFrame(expected))
      assert(
        differing.isEmpty,
        s"$name: the damaged frame differs from a full frame in ${differing.size} pixels: " +
          differing.take(8).mkString(" ")
      )
    }

  private def lateBars: BenchmarkRunner.Benchmark =
    lazy val state = ScrollbarTiming.withScrollbar(
      MultiBufferFixture.split(MultiBufferFixture.state(Kind.Prose, 4, MultiBufferFixture.LateCountSize), 4)
    )
    BenchmarkRunner.Benchmark.building(state)(
      BenchmarkRunner.Benchmark(
        "scrollbar.four_panes.all_bars",
        Warmups,
        Iterations,
        () =>
          val waits = ScrollbarTiming.waits(state, ScrollCountExecutor.shared)
          assert(waits.size == 4, s"only ${waits.size} of four bars were counted late")
        ,
        () => ScrollbarTiming.waits(state, ScrollCountExecutor.shared)
      )
    )
