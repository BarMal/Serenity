package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.manager.StateManagerTestFacade.updateState
import com.serenity.state.models.{AppState, Damage, SurfaceContent, SurfaceId}
import com.serenity.testkit.StateManagerOwner
import com.serenity.ui.layout.{Location, PanelPosition, Symbol, SymbolKind}
import com.serenity.{DockedPanelFixtures, FramePixels}

/** Frames with a docked outline over the laptop prose (#1869), as the panel is painted straight onto a persisting
  * frame.
  *
  * Three frames cover what keeping a panel's pixels changes: a typing frame, where the panel's pixels are kept; an idle
  * frame, where nothing repainted; and a frame whose damage is the panel itself, empty or full of headings.
  */
private[perf] object PinnedPanelBenchmarks:

  given Balance = Balance.default

  private val outlineId = SurfaceId("outline")

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    val prefix                 = "laptop.render.pinned_panel"
    lazy val (stateManager, _) = LaptopFrameBenchmarks.proseStateManager()
    lazy val docked =
      stateManager
        .updateState(DockedPanelFixtures.dock(_, outlineId, SurfaceContent.Outline(Nil), PanelPosition.Right, 40))
        .unsafeRunSync()
    lazy val (before, after) =
      val _ = docked
      TypingTransition.of(stateManager)
    lazy val forward  = DamageProducer.forTransition(before, after)
    lazy val backward = DamageProducer.forTransition(after, before)

    def benchmark(name: String, steps: => List[(AppState, Damage)]): BenchmarkRunner.Benchmark =
      lazy val frames = Alternating(steps)
      BenchmarkRunner.Benchmark.building(frames)(
        BenchmarkRunner.Benchmark(
          s"$prefix.$name.skia_raster",
          2,
          12,
          () => assert(LaptopFrameBenchmarks.hasPixels(frames.next()), s"$name drew nothing"),
          () => frames.next()
        )
      )

    lazy val listing = DockedPanelFixtures.dock(
      LaptopFrameBenchmarks.proseStateManager()._1.getCurrentState.unsafeRunSync(),
      outlineId,
      SurfaceContent.Outline(List.tabulate(60)(heading)),
      PanelPosition.Right,
      40
    )

    List(
      benchmark("typing_frame_2x", List(after -> forward, before -> backward)),
      benchmark("idle_frame_2x", List(after -> Damage.Nothing)),
      benchmark("panel_damaged_frame_2x", List(after -> Damage.Surface(outlineId))),
      benchmark("outline_damaged_frame_2x", List(listing -> Damage.Surface(outlineId)))
    )

  private def heading(index: Int): Symbol =
    Symbol(
      s"Chapter $index",
      SymbolKind.Heading,
      Location(index * 20, 0),
      level = Some(1),
      words = Some(900 + index * 37)
    )

  /** The first frame is drawn in full; after that each call draws the next step over the same persisting image. */
  final private class Alternating(steps: List[(AppState, Damage)]):
    private val frames    = LaptopFrameBenchmarks.PersistingFrames(presents = true)
    private val remaining = Iterator.continually(steps).flatten
    private val _         = steps.headOption.foreach((state, _) => frames.render(state, Damage.Everything))

    def next(): FramePixels =
      val (state, damage) = remaining.next()
      frames.render(state, damage)
