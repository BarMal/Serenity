package com.serenity.perf

import java.io.Writer

import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.{Event, InsertChar, PageDown, ScrollDown}
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.Damage
import com.serenity.testkit.StateManagerOwner
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.tui.{TuiBenchmarkSession, TuiFrameTransition, TuiPaintedTerminal}

/** What a frame of a real document costs in a 200x60 terminal, from the renderer's plan to the bytes flushed (#2575):
  * `tui.flush.*` times the terminal's own diff and flush alone. `tui.input.typing_keystroke` times a whole keystroke,
  * applying it included.
  */
private[perf] object TuiFrameBenchmarks:

  private given Balance = Balance.default

  private val Size            = ViewportSize(200, 60)
  private val Paragraphs      = 300
  private val PagesIn         = 3
  private val Warmups         = 3
  private val FrameIterations = 20
  private val LettersSeed     = 42L

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    List(
      frameRow("typing", InsertChar('x')),
      frameRow("scroll_3", ScrollDown(3)),
      frameRow("page_down", PageDown),
      typingKeystroke
    )

  /** A few pages into the prose and once edited, so a step changes neither the start of the document nor the dirty
    * marker, which would redraw the tab bar as well.
    */
  private def session(using IORuntime, StateManagerOwner): TuiBenchmarkSession =
    val opened = TuiBenchmarkSession.holding(BenchmarkFixtures.loremIpsumProse(Paragraphs), Size)
    List.fill(PagesIn)(PageDown).foreach(opened.press)
    opened.press(InsertChar('w'))
    opened

  private def frameRow(name: String, step: Event)(using IORuntime, StateManagerOwner): BenchmarkRunner.Benchmark =
    lazy val transition =
      val opened = session
      val before = opened.state
      opened.press(step)
      TuiFrameTransition(before, opened.state, Size, opened.caches)
    BenchmarkRunner.Benchmark.building(transition)(
      BenchmarkRunner.Benchmark(
        s"tui.frame.$name.200x60",
        Warmups,
        FrameIterations,
        () =>
          val problems = transition.problems
          assert(problems.isEmpty, s"tui.frame.$name: ${problems.take(8).mkString("; ")}")
        ,
        () => transition.nextFrame()
      )
    )

  private def typingKeystroke(using IORuntime, StateManagerOwner): BenchmarkRunner.Benchmark =
    lazy val opened = session
    lazy val terminal =
      val painted = TuiPaintedTerminal(Size, opened.caches, Writer.nullWriter())
      painted.paint(opened.state, Damage.Everything)
      painted
    val letters     = BenchmarkFixtures.randomLetters(LettersSeed)
    def length: Int = opened.state.persisted.buffers.values.map(_.document.content.weight).sum
    def keystroke(): Unit =
      val before = opened.state
      opened.press(InsertChar(letters.next()))
      val after = opened.state
      terminal.paint(after, DamageProducer.forTransition(before, after))
    BenchmarkRunner.Benchmark.building((opened, terminal))(
      BenchmarkRunner.Benchmark(
        "tui.input.typing_keystroke.200x60",
        Warmups,
        BenchmarkIterationCounts.RandomTyping,
        () =>
          val before = length
          keystroke()
          assert(length == before + 1, s"the keystroke did not grow the document: $before -> $length")
        ,
        () => keystroke(),
        growing = Some(BenchmarkRunner.Growing(warmups = 40))
      )
    )
