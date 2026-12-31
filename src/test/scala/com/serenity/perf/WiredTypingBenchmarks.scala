package com.serenity.perf

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.{Event, InsertChar}
import com.serenity.rope.Balance
import com.serenity.state.manager.{ScenePrefetch, StateManager, WrapAhead}
import com.serenity.state.models.BufferId
import com.serenity.testkit.StateManagerOwner

/** Typing into English prose with the effect lanes wired as `AppRuntime` wires them: wrap-ahead and the scene prefetch
  * on, which the other `laptop.input.state_manager.*` rows leave off.
  *
  *   - `typing_burst`: keys back to back, so the lanes' quiet periods never pass and their work coalesces.
  *   - `typing_cadence`: a typist's gap before each timed key, 100 ms and 400 ms at a word's start, longer than the
  *     wrap-ahead's 50 ms quiet and the analysis' 150 ms debounce, so that work runs between keys as it does for a
  *     person. The gap is not timed; the key is, with whatever that work leaves it to contend with.
  *
  * Both time the keystroke's commit; the all-threads allocation column counts the lanes' share during it.
  */
private[perf] object WiredTypingBenchmarks:

  private val Warmups    = 3
  private val Iterations = 20

  private val WordLength = 6
  private val LetterGap  = 100.millis
  private val WordGap    = 400.millis

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    List(
      typing("laptop.input.state_manager.wired.typing_burst", paced = false),
      typing("laptop.input.state_manager.wired.typing_cadence", paced = true)
    )

  private def typing(name: String, paced: Boolean)(using IORuntime, StateManagerOwner): BenchmarkRunner.Benchmark =
    lazy val (stateManager, bufferId) = session()
    def length: Option[Int] =
      stateManager.getCurrentState.unsafeRunSync().persisted.buffers.get(bufferId).map(_.document.content.weight)
    val letters = BenchmarkFixtures.randomLetters(seed = 42L)
    // A space ends every word, so the gap before the next key is the longer one a typist leaves between words.
    val keys = Iterator
      .from(1)
      .map(index => index -> (if index % WordLength == 0 then InsertChar(' ') else InsertChar(letters.next())))
      .buffered
    def key(): Event =
      val (_, event) = keys.next()
      stateManager.applyEvent(event).unsafeRunSync()
      event
    def gap(): Unit =
      val wordStart = keys.head._1 % WordLength == 1
      IO.sleep(if wordStart then WordGap else LetterGap).unsafeRunSync()
    BenchmarkRunner.Benchmark.building((stateManager, bufferId))(
      BenchmarkRunner.Benchmark(
        name,
        Warmups,
        Iterations,
        () =>
          val before = length
          val _      = key()
          assert(length == before.map(_ + 1), s"a key did not grow the document by one: $before -> $length")
        ,
        () => key(),
        growing =
          Some(BenchmarkRunner.Growing(warmups = if paced then Warmups else 400, batch = if paced then 1 else 4)),
        freshFixture = Option.when(paced)(() => gap())
      )
    )

  private def session()(using IORuntime, StateManagerOwner): (StateManager, BufferId) =
    given Balance = Balance.default
    LaptopFrameBenchmarks.stateManagerHolding(
      EnglishProse.document(paragraphs = 300, misspellingEvery = 100).text,
      AppConfig.conventional,
      cursorLine = 150,
      cursorColumn = 40,
      wrapAhead = WrapAhead.into,
      scenePrefetch = caches => ScenePrefetch.into(caches.wrappedLines, caches.authoritativeScene)
    )
