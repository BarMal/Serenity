package com.serenity.perf

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref, Resource}
import com.serenity.keystroke.events.InsertChar
import com.serenity.setCursorPosition
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.{AppState, BufferId, PaneId}
import com.serenity.testkit.StateManagerOwner

/** Typing into a novel just opened, while its first spell check runs: what a writer meets at the start of every
  * session. Beside each row is the same typing once that check has finished, so the pair's difference is what the check
  * costs the keys.
  *
  * A key's commit schedules a fresh check, which cancels the running one, but a check's work cannot be interrupted once
  * begun and runs on. One key can therefore miss the cost, so the burst rows type on at a typing cadence and report the
  * worst key.
  */
private[perf] object FirstCheckTypingBenchmarks:

  /** The first narration paragraph, on the first screen. */
  private val CaretLine   = 4
  private val CaretColumn = 40
  private val BurstKeys   = 10
  private val Cadence     = 120.millis

  private val letters = BenchmarkFixtures.randomLetters(seed = 42L).filter(_ != ' ')

  final private class Typing(opening: NovelBenchmarks.Opening, id: BufferId):

    private def state: AppState = opening.stateManager.getCurrentState.unsafeRunSync()

    def length: Option[Int] = state.persisted.buffers.get(id).map(_.document.content.weight)

    /** Whether the first check has posted what it found for the whole manuscript. */
    def checked: Boolean =
      val now = state
      now.persisted.buffers
        .get(id)
        .map(SpellChecker.diagnosticsUri)
        .exists(now.runtime.languageService.diagnosticsState.spellCheckCache.contains)

    /** Types one letter, and gives how long the state manager took over it. */
    def key(): Double =
      val started = System.nanoTime()
      opening.stateManager.applyEvent(InsertChar(letters.next())).unsafeRunSync()
      (System.nanoTime() - started) / 1e6

    /** Types [[BurstKeys]] letters, one every [[Cadence]], and gives the slowest. */
    def burst(): Double =
      val start = System.nanoTime()
      (0 until BurstKeys).foldLeft(0.0) { (worst, index) =>
        val wait = start + Cadence.toNanos * index - System.nanoTime()
        if wait > 0 then IO.sleep(wait.nanos).unsafeRunSync()
        worst.max(key())
      }

  /** The manuscript opened into an empty session and its first frame presented, the caret in its first paragraph: with
    * `settled`, once the first check has finished; otherwise with the first check held at its start and let go as the
    * fixture is handed over, so the first key lands as it begins.
    *
    * The check begins as the first frame is presented and takes 50 to 120 ms, so a fixture that merely waited for it to
    * begin would hand over a check already ending, or already over on a cold first call.
    */
  private def opened(settled: Boolean)(using StateManagerOwner): Typing =
    val begun   = Deferred.unsafe[IO, Unit]
    val release = Deferred.unsafe[IO, Unit]
    val armed   = Ref.unsafe[IO, Boolean](false)
    val (stateManager, _) = LaptopFrameBenchmarks.stateManagerHolding(
      "",
      beforeDocumentAnalysisJob = armed.get.ifM(begun.complete(()) >> release.get, IO.unit)
    )
    if settled then release.complete(()).void.unsafeRunSync()
    armed.set(true).unsafeRunSync()
    val opening =
      NovelBenchmarks.Opening(stateManager, LaptopFrameBenchmarks.PersistingFrames(caches = stateManager.renderCaches))
    // Released before the state manager, so no later call shares the machine with this one's check.
    val _              = summon[StateManagerOwner].own(Resource.make(IO.unit)(_ => IO.blocking(opening.settle())))
    val (shown, id, _) = opening.firstFrame()
    stateManager
      .setCursorPosition(shown.persisted.layout.activeEditorPaneId.getOrElse(PaneId(0)), CaretLine, CaretColumn)
      .unsafeRunSync()
    if settled then opening.settle()
    else (begun.get.timeout(30.seconds) >> release.complete(())).void.unsafeRunSync()
    Typing(opening, id)

  private def verified(name: String, typing: Typing, settled: Boolean, keys: Int)(typeKeys: Typing => Any): Unit =
    val checkedBefore = typing.checked
    val before        = typing.length
    val _             = typeKeys(typing)
    assert(checkedBefore == settled, s"$name: the first check had ${if settled then "not finished" else "finished"}")
    assert(
      typing.length == before.map(_ + keys),
      s"$name: typing did not grow the manuscript: $before -> ${typing.length}"
    )

  private def oneKey(name: String, settled: Boolean): BenchmarkRunner.Benchmark =
    BenchmarkRunner.Benchmark.fresh(name, 2, 8)(opened(settled))(
      verify = verified(name, _, settled, 1)(_.key()),
      run = _.key()
    )

  private def burstOfKeys(name: String, settled: Boolean): BenchmarkRunner.Benchmark =
    BenchmarkRunner.Benchmark.freshReporting(name, 2, 8)(opened(settled))(
      verify = verified(name, _, settled, BurstKeys)(_.burst()),
      run = _.burst()
    )

  def benchmarks: List[BenchmarkRunner.Benchmark] =
    List(
      oneKey("novel.typing.during_first_check", settled = false),
      burstOfKeys("novel.typing.during_first_check.burst_worst", settled = false),
      oneKey("novel.typing.after_first_check", settled = true),
      burstOfKeys("novel.typing.after_first_check.burst_worst", settled = true)
    )
