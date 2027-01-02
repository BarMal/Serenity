package com.serenity.perf

import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref, Resource}
import com.serenity.keystroke.events.InsertChar
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.manager.{AnalysisHooks, DamageProducer}
import com.serenity.state.models.{AppState, BufferId, Damage, PaneId}
import com.serenity.testkit.StateManagerOwner
import com.serenity.{FramePixels, setCursorPosition}

/** Typing into a novel just opened, while its first spell check runs: what a writer meets at the start of every
  * session. Beside each row is the same typing once that check has finished, so the pair's difference is what the check
  * costs the keys.
  *
  * The burst rows type on at a typing cadence and report the worst key, so a cost that lands on a later key than the
  * first is not missed.
  */
private[perf] object FirstCheckTypingBenchmarks:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  /** The first narration paragraph, on the first screen. */
  private val CaretLine   = 4
  private val CaretColumn = 40
  private val BurstKeys   = 10
  private val Cadence     = 120.millis

  private val letters = BenchmarkFixtures.randomLetters(seed = 42L).filter(_ != ' ')

  /** How many slices of the first check's whole read run before the key in the row typed partway through it: a few, so
    * that even a fast machine has the rest of the manuscript still to read.
    */
  private val slicesBeforeKey = scala.util.Random(11L)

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

    /** Whether the first check, let run to the end, posts what it found. */
    def checkedOnceSettled: Boolean =
      opening.settle()
      checked

    /** Types one letter, and gives how long the state manager took over it. */
    def key(): Double =
      val started = System.nanoTime()
      opening.stateManager.applyEvent(InsertChar(letters.next())).unsafeRunSync()
      (System.nanoTime() - started) / 1e6

    /** Types one letter and draws the 2x frame of what it changed: the span from key to pixels. */
    def keyWithFrame(): (Damage, FramePixels) =
      val before = state
      val _      = key()
      val after  = state
      val damage = DamageProducer.forTransition(before, after)
      (damage, opening.frames.render(after, damage))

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
    *
    * With `slicesRead`, the check is held instead before the whole read's next slice once that many have run: the key
    * lands partway through the manuscript's read, the lines on screen already checked.
    */
  private def opened(settled: Boolean, drawn: Boolean = false, slicesRead: Option[Int] = None)(using
    StateManagerOwner
  ): Typing =
    val begun   = Deferred.unsafe[IO, Unit]
    val release = Deferred.unsafe[IO, Unit]
    val armed   = Ref.unsafe[IO, Boolean](false)
    val slices  = Ref.unsafe[IO, Int](0)
    val hold    = armed.get.ifM(begun.complete(()) >> release.get, IO.unit)
    // Only the manuscript's slices count: the empty session's own check can still be reading as the hooks are armed.
    val hooks = slicesRead.fold(AnalysisHooks(beforeJob = hold)) { read =>
      AnalysisHooks(beforeSlice =
        armed.get.ifM(slices.updateAndGet(_ + 1).flatMap(slice => IO.whenA(slice == read + 1)(hold)), IO.unit)
      )
    }
    val (stateManager, _) = LaptopFrameBenchmarks.stateManagerHolding("", analysisHooks = hooks)
    if settled then release.complete(()).void.unsafeRunSync()
    armed.set(true).unsafeRunSync()
    val opening =
      NovelBenchmarks.Opening(
        stateManager,
        LaptopFrameBenchmarks.PersistingFrames(caches = stateManager.renderCaches, presents = true)
      )
    // Released before the state manager, so no later call shares the machine with this one's check.
    val _              = summon[StateManagerOwner].own(Resource.make(IO.unit)(_ => IO.blocking(opening.settle())))
    val (shown, id, _) = opening.firstFrame()
    stateManager
      .setCursorPosition(shown.persisted.layout.activeEditorPaneId.getOrElse(PaneId(0)), CaretLine, CaretColumn)
      .unsafeRunSync()
    // A row that draws the key's frame starts from the caret drawn where the key lands.
    if drawn then
      val placed = stateManager.getCurrentState.unsafeRunSync()
      val _      = opening.frames.render(placed, DamageProducer.forTransition(shown, placed))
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
    BenchmarkRunner.Benchmark.fresh(name, FreshWarmups, 8)(opened(settled))(
      verify = verified(name, _, settled, 1)(_.key()),
      run = _.key()
    )

  private def burstOfKeys(name: String, settled: Boolean): BenchmarkRunner.Benchmark =
    BenchmarkRunner.Benchmark.freshReporting(name, FreshWarmups, 8)(opened(settled))(
      verify = verified(name, _, settled, BurstKeys)(_.burst()),
      run = _.burst()
    )

  private def keyAndFrame(name: String, settled: Boolean): BenchmarkRunner.Benchmark =
    BenchmarkRunner.Benchmark.fresh(name, FreshWarmups, 8)(opened(settled, drawn = true))(
      verify = verified(name, _, settled, 1) { typing =>
        val (damage, pixels) = typing.keyWithFrame()
        assert(damage != Damage.Everything, s"$name: the key damaged the whole frame")
        assert(LaptopFrameBenchmarks.hasPixels(pixels), s"$name: the key's frame drew nothing")
      },
      run = _.keyWithFrame()
    )

  /** The first key and its frame while the first check is partway through reading the manuscript, a few slices in. */
  private def keyAndFrameMidCheck(name: String): BenchmarkRunner.Benchmark =
    BenchmarkRunner.Benchmark.fresh(name, FreshWarmups, 8)(
      opened(settled = false, drawn = true, slicesRead = Some(1 + slicesBeforeKey.nextInt(6)))
    )(
      verify = typing =>
        verified(name, typing, settled = false, 1) { typing =>
          val (damage, pixels) = typing.keyWithFrame()
          assert(damage != Damage.Everything, s"$name: the key damaged the whole frame")
          assert(LaptopFrameBenchmarks.hasPixels(pixels), s"$name: the key's frame drew nothing")
        }
        assert(typing.checkedOnceSettled, s"$name: the first check, let go, did not finish")
      ,
      run = _.keyWithFrame()
    )

  /** Keys typed, each with its frame, into a settled opening that nothing times, once before the first of these rows in
    * a launch. The runner's warm-up builds a whole opening for every call, so on its own it warms the typing path a
    * couple of times: too few for the JIT, and each row then timed faster or slower by what the rows before it had
    * happened to warm.
    */
  private[perf] val WarmingKeys = 300

  /** The warm-up calls each row makes on fresh openings of its own, for the first key into a session just opened. */
  private[perf] val FreshWarmups = 10

  /** Types `keys` keys into an opening of its own the first time any row asks, then releases it. */
  final private[perf] class Warming(keys: Int = WarmingKeys):
    private val runs = AtomicInteger(0)

    /** How many times the warm-up has run. */
    def timesRun: Int = runs.get()

    lazy val keysTyped: Int =
      val _ = runs.incrementAndGet()
      StateManagerOwner.scoped {
        val typing = opened(settled = true, drawn = true)
        (0 until keys).foreach(_ => typing.keyWithFrame())
      }
      keys

  def benchmarks: List[BenchmarkRunner.Benchmark] = rows(Warming())

  private[perf] def rows(warming: Warming): List[BenchmarkRunner.Benchmark] =
    BenchmarkRunner.Benchmark.sharing(warming.keysTyped)(
      List(
        oneKey("novel.typing.during_first_check", settled = false),
        burstOfKeys("novel.typing.during_first_check.burst_worst", settled = false),
        oneKey("novel.typing.after_first_check", settled = true),
        burstOfKeys("novel.typing.after_first_check.burst_worst", settled = true),
        keyAndFrame("novel.typing.during_first_check.with_frame", settled = false),
        keyAndFrame("novel.typing.after_first_check.with_frame", settled = true),
        keyAndFrameMidCheck("novel.typing.mid_first_check.with_frame")
      )
    )
