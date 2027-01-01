package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, FindResult, Modal}
import com.serenity.state.reducers.ModalStateReducer
import com.serenity.testkit.StateManagerOwner
import com.serenity.ui.widget.TextField

/** The frames Find is drawn in over the laptop prose: with nothing to draw, opening and closing, and a letter typed in
  * it and taken out. `laptop.render.editor_menu.closed_redraw_2x` is the page redrawn with no surface at all.
  */
private[perf] object FindFrameBenchmarks:

  given Balance = Balance.default

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    lazy val closed = LaptopFrameBenchmarks.proseStateManager()._1.getCurrentState.unsafeRunSync()

    def finding(query: String): AppState =
      val found = Vector.tabulate(3)(line => FindResult(line, 0))
      ModalStateReducer.show(Modal.Find(TextField.of(query), found, 0), closed).state

    def typedInto(state: AppState, query: String): AppState =
      state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.map { surface =>
        finding(query).runtime.uiSurfaces
          .find(_.content.getClass == surface.content.getClass)
          .fold(surface)(typed => surface.copy(content = typed.content))
      }))

    def drawing(name: String, steps: => List[AppState]): BenchmarkRunner.Benchmark =
      lazy val frames = SurfaceFrames(steps, SurfaceFrames.changed)
      BenchmarkRunner.Benchmark.building(frames)(
        BenchmarkRunner.Benchmark(
          s"laptop.render.find.$name.skia_raster",
          2,
          12,
          () => assert(LaptopFrameBenchmarks.hasPixels(frames.next()), s"$name drew nothing"),
          () => frames.next()
        )
      )

    lazy val open = finding("the")
    List(
      drawing("idle_frame_2x", List(open)),
      drawing("open_close_2x", List(closed, open)),
      drawing("typed_letter_2x", List(open, typedInto(open, "then")))
    )
