package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.FrameBackend
import com.serenity.keystroke.events.{InsertChar, LspEvent}
import com.serenity.state.models.CursorPosition
import com.serenity.testkit.StateManagerOwner

/** A completion list narrowing as the word is typed: the open list replaced by a shorter one at the same caret. */
private[perf] object CompletionUpdateFrames:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  private val Listed   = List("lorem", "loremipsum", "lore", "lord")
  private val Narrowed = List("lorem", "loremipsum")

  def benchmark(backend: FrameBackend)(using StateManagerOwner): BenchmarkRunner.Benchmark =
    lazy val update =
      val (manager, _) = LaptopFrameBenchmarks.proseStateManager()
      manager.applyEvent(InsertChar('x')).unsafeRunSync()
      val caret = manager.getCurrentState
        .unsafeRunSync()
        .activeBuffer
        .flatMap(_.editing.cursorPositions.headOption)
        .getOrElse(CursorPosition(0, 0))
      manager.applyEvent(LspEvent.LspCompletionReceived(Listed, caret)).unsafeRunSync()
      val before = manager.getCurrentState.unsafeRunSync()
      manager.applyEvent(LspEvent.LspCompletionReceived(Narrowed, caret)).unsafeRunSync()
      LaptopFrameBenchmarks.AlternatingTransition(backend, before, manager.getCurrentState.unsafeRunSync())
    BenchmarkRunner.Benchmark.building(update)(
      BenchmarkRunner.Benchmark(
        "laptop.render.completion_update_2x.skia_raster",
        2,
        12,
        () => update.verify("completion update", Long.MaxValue),
        () => update.nextFrame()
      )
    )
