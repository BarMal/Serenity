package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.{DeleteBackward, InsertChar}
import com.serenity.lsp.config.LanguageId
import com.serenity.state.manager.StateManager
import com.serenity.state.models.BufferId
import com.serenity.testkit.StateManagerOwner

/** Typing where the wrap re-measures a row holding a curly quote, dash or ellipsis (#3397), beside the same paragraph
  * with ASCII in their place. The keys are fresh letters: typing and deleting one letter would find its rows memoised.
  * Each call types four and takes them back, so the paragraph is the same at every call.
  */
private[perf] object TypographicRowBenchmarks:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  /** Letters typed into the paragraph before timing: where #3397 found a key dearest with typographic punctuation. */
  private val TypedBefore = 520
  private val KeysPerCall = 4

  private def plain(text: String): String =
    text.map {
      case '’' | '‘' => '\''
      case '“' | '”' => '"'
      case '—' | '–' => '-'
      case '…'       => '.'
      case other     => other
    }

  final private class Typing(text: String)(using StateManagerOwner):

    private val session: (StateManager, BufferId) = LaptopFrameBenchmarks.stateManagerHolding(
      text,
      cursorLine = NovelManuscript.midChapterLine(15),
      cursorColumn = 40,
      language = Some(LanguageId.Markdown)
    )

    private val (manager, bufferId) = session

    private val fresh = scala.util.Random(7L)
    BenchmarkFixtures
      .randomLetters(seed = 42L)
      .take(TypedBefore)
      .foreach(c => manager.applyEvent(InsertChar(c)).unsafeRunSync())
    manager.runtimeLifecycle.awaitEffects.unsafeRunSync()

    def length: Option[Int] =
      manager.getCurrentState.unsafeRunSync().persisted.buffers.get(bufferId).map(_.document.content.weight)

    def call(): Unit =
      (1 to KeysPerCall).foreach(_ => manager.applyEvent(InsertChar(('a' + fresh.nextInt(26)).toChar)).unsafeRunSync())
      (1 to KeysPerCall).foreach(_ => manager.applyEvent(DeleteBackward).unsafeRunSync())

  private def row(name: String, text: => String)(using StateManagerOwner): BenchmarkRunner.Benchmark =
    lazy val typing = Typing(text)
    BenchmarkRunner.Benchmark.building(typing)(
      BenchmarkRunner.Benchmark(
        name,
        20,
        60,
        () =>
          val before = typing.length
          typing.call()
          assert(typing.length == before, s"$name: a call left the paragraph changed: $before to ${typing.length}")
        ,
        () => typing.call()
      )
    )

  def benchmarks(using StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    List(
      row("novel.typing.mid_chapter.typographic_row", NovelManuscript.markdown),
      row("novel.typing.mid_chapter.plain_row", plain(NovelManuscript.markdown))
    )
