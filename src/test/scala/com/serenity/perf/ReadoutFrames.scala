package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.ScrollDown
import com.serenity.perf.LaptopFrameBenchmarks.{MaxScrollRowsDrawn, MaxTypingRowsDrawn}
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.models.{AppState, CursorReadout, Damage, ReadoutItem}
import com.serenity.testkit.StateManagerOwner
import com.serenity.{ChromeOn, SkiaFrames}

/** The cursor readout's frames (#3225 R1b), each with the readout on and, under `readout_off.`, the same frame with it
  * off, so the two prefixes run as the two sides of an ABBA. Typing moves the caret off the place the readout was read
  * for, so a typing frame shows none; a wheel scroll leaves the caret, and its readout, where they were; the rest frame
  * paints the readout where typing stopped, and steps back to the next key's frame, which takes it away.
  */
private[perf] object ReadoutFrames:

  given Balance = Balance.default

  /** The rest frame repaints the caret's line, every row its paragraph wraps into, as a typing frame does. */
  val MaxRestRowsDrawn: Long = MaxTypingRowsDrawn

  /** `afterTyping` is where the caret rests before the readout is read there; `rested`, once it is. */
  final case class States(beforeTyping: AppState, afterTyping: AppState, rested: AppState, afterScroll: AppState)

  private val readoutItem = ReadoutItem.Enclosing("Chapter 1: Storm")

  /** The prose of [[LaptopFrameBenchmarks.proseStateManager]] with the readout `on` or off. Each state holds a readout
    * read where the caret last rested, as the app's do: the typing states one read before the keys, which no longer
    * shows, and `rested` and the scroll one read where typing stopped.
    */
  def states(on: Boolean)(using IORuntime, StateManagerOwner): States =
    statesOf(LaptopFrameBenchmarks.proseStateManager(config = ChromeOn.config.withReadoutEnabled(on))._1)

  /** With wrap off, the caret's line runs past the pane's edge, leaving no room after it, so the readout falls back to
    * the pane's bottom row, a short line with room after it.
    */
  def bottomRowStates(using IORuntime, StateManagerOwner): States =
    val runOn = (1 to 60).map(word => s"word$word").mkString(" ")
    val text  = ("short line\n" * FallbackCaretLine) + runOn + "\n" + ("short line\n" * 200)
    statesOf(
      LaptopFrameBenchmarks
        .stateManagerHolding(
          text,
          ChromeOn.config.withWordWrap(false).withReadoutEnabled(true),
          cursorLine = FallbackCaretLine,
          cursorColumn = 10
        )
        ._1
    )

  private val FallbackCaretLine = 30

  private def statesOf(stateManager: StateManager)(using IORuntime): States =
    val beforeKeys                  = stateManager.getCurrentState.unsafeRunSync()
    val (beforeTyping, afterTyping) = TypingTransition.of(stateManager)
    stateManager.applyEvent(ScrollDown(3)).unsafeRunSync()
    val afterScroll = stateManager.getCurrentState.unsafeRunSync()
    val readBefore  = readAt(beforeKeys)
    val readResting = readAt(afterTyping)
    States(
      holding(beforeTyping, readBefore),
      holding(afterTyping, readBefore),
      holding(afterTyping, readResting),
      holding(afterScroll, readResting)
    )

  private def readAt(state: AppState): Option[CursorReadout] =
    CursorReadout.anchorOf(state).map(CursorReadout(_, readoutItem, 1))

  private def holding(state: AppState, readout: Option[CursorReadout]): AppState =
    state.copy(runtime = state.runtime.copy(cursorReadout = readout))

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    rows("readout.", on = true) ++ rows("readout_off.", on = false)

  private def rows(prefix: String, on: Boolean)(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    lazy val built = states(on)
    List(
      row(
        s"${prefix}typing_frame_2x.skia_raster",
        "typing",
        MaxTypingRowsDrawn,
        AlternatingTransition(SkiaFrames, built.beforeTyping, built.afterTyping, presents = true)
      ),
      row(
        s"${prefix}scroll_frame_2x.skia_raster",
        "scroll",
        MaxScrollRowsDrawn,
        AlternatingTransition(SkiaFrames, built.rested, built.afterScroll, presents = true)
      ),
      row(
        s"${prefix}rest_frame.prose",
        "rest",
        MaxRestRowsDrawn,
        AlternatingTransition(SkiaFrames, built.afterTyping, built.rested, presents = true)
      )
    )

  private def row(
    name: String,
    step: String,
    maxRowsDrawn: Long,
    transition: => AlternatingTransition
  ): BenchmarkRunner.Benchmark =
    lazy val frames = transition
    BenchmarkRunner.Benchmark.building(frames)(
      BenchmarkRunner.Benchmark(
        name,
        2,
        12,
        () =>
          assert(frames.forwardDamage != Damage.Everything, s"the $step frame damaged the whole frame")
          frames.verify(step, maxRowsDrawn)
        ,
        () => frames.nextFrame()
      )
    )
