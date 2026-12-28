package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.config.DockedCornerStyle
import com.serenity.testkit.StateManagerOwner
import com.serenity.{ChromeOn, FrameBackend}

/** The typing frame in floating, rounded chrome, which has no flush base to compare with. */
private[perf] object FloatingTypingFrames:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  def benchmark(backend: FrameBackend)(using StateManagerOwner): BenchmarkRunner.Benchmark =
    lazy val typing =
      val (manager, _) = LaptopFrameBenchmarks.proseStateManager(
        config = ChromeOn.config.withDockedCornerStyle(DockedCornerStyle.Floating)
      )
      val (before, after) = TypingTransition.of(manager)
      LaptopFrameBenchmarks.AlternatingTransition(backend, before, after)
    BenchmarkRunner.Benchmark.building(typing)(
      BenchmarkRunner.Benchmark(
        "laptop.render.typing_frame_floating_2x.skia_raster",
        2,
        12,
        () => typing.verify("floating typing", LaptopFrameBenchmarks.MaxTypingRowsDrawn),
        () => typing.nextFrame()
      )
    )
