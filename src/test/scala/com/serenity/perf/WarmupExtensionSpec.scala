package com.serenity.perf

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The warm-up extension keeps a benchmark running until the JIT has finished with it, within a budget: the policy is
  * pure, so these specs pass rounds in rather than running anything.
  */
class WarmupExtensionSpec extends AnyFlatSpec with Matchers:

  import WarmupExtension.*

  private val settings = Settings.default

  private def flat(rounds: Int, perCall: Double = 1.0): Vector[Double] = Vector.fill(rounds)(perCall)

  "The default settings" should "be the ones the study measured" in {
    settings shouldBe Settings(
      roundNanos = 100_000_000L,
      flatRounds = 5,
      flatTolerance = 1.10,
      minInvocations = 10_000,
      windowRounds = 40,
      windowTolerance = 1.20,
      rowCapNanos = 3_000_000_000L,
      runCapNanos = None
    )
  }

  they should "be overridable from system properties, one value at a time" in {
    val props   = Map("serenity.bench.warmup.rowCapSeconds" -> "1.5", "serenity.bench.warmup.runCapSeconds" -> "20")
    val changed = Settings.fromProperties(props.get)
    changed.rowCapNanos shouldBe 1_500_000_000L
    changed.runCapNanos shouldBe Some(20_000_000_000L)
    changed.copy(rowCapNanos = settings.rowCapNanos, runCapNanos = settings.runCapNanos) shouldBe settings
  }

  "decide" should "stop after five flat rounds once the row has done 10,000 invocations" in {
    decide(settings, flat(5), invocations = 10_000, rowSpentNanos = 0L, runSpentNanos = 0L) shouldBe Verdict.Stop
  }

  it should "go on after five flat rounds when the row has done fewer than 10,000 invocations" in {
    decide(settings, flat(5), invocations = 9_999, rowSpentNanos = 0L, runSpentNanos = 0L) shouldBe Verdict.Continue
  }

  it should "go on when the first five rounds are not flat, however many invocations" in {
    val ramping = Vector(2.0, 1.8, 1.5, 1.3, 1.2)
    decide(settings, ramping, invocations = 50_000, rowSpentNanos = 0L, runSpentNanos = 0L) shouldBe Verdict.Continue
  }

  it should "go on until 40 rounds have been seen" in {
    decide(settings, flat(39), invocations = 100, rowSpentNanos = 0L, runSpentNanos = 0L) shouldBe Verdict.Continue
  }

  it should "stop when the last 40 rounds agree within 20%" in {
    val settled = Vector.fill(10)(3.0) ++ flat(40).zipWithIndex.map((v, i) => v * (1.0 + (i % 3) * 0.02))
    decide(settings, settled, invocations = 100, rowSpentNanos = 0L, runSpentNanos = 0L) shouldBe Verdict.Stop
  }

  it should "go on while the two halves of the last 40 rounds differ by more than 20%" in {
    val stepping = Vector.fill(20)(1.5) ++ Vector.fill(20)(1.0)
    decide(settings, stepping, invocations = 100, rowSpentNanos = 0L, runSpentNanos = 0L) shouldBe Verdict.Continue
  }

  it should "stop at the row cap whatever the rounds say" in {
    val ramping = Vector.tabulate(40)(i => 5.0 - i * 0.1)
    decide(settings, ramping, 100, settings.rowCapNanos, 0L) shouldBe Verdict.Stop
    decide(settings, ramping, 100, settings.rowCapNanos - 1L, 0L) shouldBe Verdict.Continue
  }

  it should "stop once the run budget is spent" in {
    val ramping = Vector.tabulate(40)(i => 5.0 - i * 0.1)
    val capped  = settings.copy(runCapNanos = Some(90_000_000_000L))
    decide(capped, ramping, 100, 0L, 90_000_000_000L) shouldBe Verdict.Stop
  }

  "A budget" should "be spent across rows and report when nothing is left" in {
    val budget = Budget(90_000_000_000L)
    budget.spentNanos shouldBe 0L
    budget.charge(30_000_000_000L)
    budget.charge(60_000_000_000L)
    budget.spentNanos shouldBe 90_000_000_000L
    budget.exhausted shouldBe true
  }

  /** A clock that only moves when a call takes time, so the specs depend on no real timing. */
  final private class Timeline(cost: Int => Long):
    private val now       = new java.util.concurrent.atomic.AtomicLong(0L)
    private val calls     = new java.util.concurrent.atomic.AtomicInteger(0)
    def clock: () => Long = () => now.get()

    def run: () => Any = () =>
      val call = calls.incrementAndGet()
      now.addAndGet(cost(call))
      call

    def callCount: Int    = calls.get()
    def currentCost: Long = cost(calls.get() + 1)

  "extend" should "not run a row at all once the budget is spent" in {
    val budget = Budget(1_000L)
    budget.charge(1_000L)
    val timeline = Timeline(_ => PlateauNanos)
    val _        = extend(settings, budget, timeline.run, invocations = 0, timeline.clock)
    timeline.callCount shouldBe 0
  }

  it should "keep a ramping row running until its per-call cost has settled" in {
    val quick =
      settings.copy(roundNanos = 2_000_000L, runCapNanos = Some(10_000_000_000L), rowCapNanos = 5_000_000_000L)
    val timeline = Timeline(costNanos)
    val budget   = Budget(10_000_000_000L)
    val _        = extend(quick, budget, timeline.run, invocations = 0, timeline.clock)
    timeline.currentCost should be <= (PlateauNanos * 1.25).toLong
    budget.spentNanos should be >= 40 * quick.roundNanos
  }

  it should "stop a row that is already flat after five rounds, not forty" in {
    val quick    = settings.copy(roundNanos = 5_000_000L)
    val timeline = Timeline(_ => PlateauNanos)
    val budget   = Budget(90_000_000_000L)
    val _        = extend(quick, budget, timeline.run, invocations = 10_000, timeline.clock)
    budget.spentNanos shouldBe 5 * quick.roundNanos
  }

  it should "stop a row that never settles at the row cap" in {
    val quick    = settings.copy(roundNanos = 2_000_000L, rowCapNanos = 100_000_000L)
    val timeline = Timeline(call => PlateauNanos + call * 10L) // gets slower for ever
    val budget   = Budget(90_000_000_000L)
    val _        = extend(quick, budget, timeline.run, invocations = 0, timeline.clock)
    budget.spentNanos should (be >= quick.rowCapNanos and be < quick.rowCapNanos + 2 * quick.roundNanos)
  }

  private val PlateauNanos = 20_000L

  /** A call that starts ten times as slow as it ends and takes 400 calls to get there, like code the JIT has not got
    * to.
    */
  private def costNanos(call: Int): Long = PlateauNanos + math.max(0L, (9L * PlateauNanos) - call * 450L)

  // Under the 3-shard split a flat 90 s ran out before the last rows of shards 2 and 3, so where a row sat in its shard
  // decided whether it was timed warm: 2.5 ms against 3.8-5.0 ms for the same code (#2988).
  "A session" should "give a run a budget of one row cap and one round for every row it holds" in {
    Session.sized(settings, rows = 57).budget.capNanos shouldBe 57 * (settings.rowCapNanos + settings.roundNanos)
  }

  // A row stops at the end of the round that takes it past its cap, so it can overrun by part of a round; with only a
  // row cap per row, the last row of a run ran out of budget before its own cap (a confirmation run, CI 51393462893).
  it should "warm the last row of a run to its own cap when every row overruns it by part of a round" in {
    val quick   = settings.copy(roundNanos = 5_000_000L, rowCapNanos = 20_000_000L)
    val session = Session.sized(quick, rows = 2)
    List("a", "b").foreach { name =>
      val timeline = Timeline(_ => 1_200_000L)
      val _        = session.extend(name, timeline.run, invocations = 0, growsState = false, timeline.clock)
    }
    session.cutShort shouldBe Nil
  }

  it should "keep a run cap that was set on purpose, for a study" in {
    val study = settings.copy(runCapNanos = Some(20_000_000_000L))
    Session.sized(study, rows = 57).budget.capNanos shouldBe 20_000_000_000L
  }

  it should "warm every row of a run to its own cap when every row needs all of it" in {
    val quick   = settings.copy(roundNanos = 2_000_000L, rowCapNanos = 20_000_000L)
    val session = Session.sized(quick, rows = 3)
    List("a", "b", "c").foreach { name =>
      val timeline = Timeline(call => PlateauNanos + call * 10L)
      val _        = session.extend(name, timeline.run, invocations = 0, growsState = false, timeline.clock)
    }
    session.cutShort shouldBe Nil
  }

  it should "name the rows whose warm-up the run budget cut short, in the order it happened" in {
    val quick   = settings.copy(roundNanos = 2_000_000L, rowCapNanos = 20_000_000L, runCapNanos = Some(30_000_000L))
    val session = Session.sized(quick, rows = 3)
    List("a", "b", "c").foreach { name =>
      val timeline = Timeline(call => PlateauNanos + call * 10L)
      val _        = session.extend(name, timeline.run, invocations = 0, growsState = false, timeline.clock)
    }
    session.cutShort shouldBe List("b", "c")
  }

  it should "report its budget, what it spent and the rows it cut short as result context" in {
    val quick   = settings.copy(roundNanos = 2_000_000L, rowCapNanos = 20_000_000L, runCapNanos = Some(30_000_000L))
    val session = Session.sized(quick, rows = 3)
    List("a", "b", "c").foreach { name =>
      val timeline = Timeline(call => PlateauNanos + call * 10L)
      val _        = session.extend(name, timeline.run, invocations = 0, growsState = false, timeline.clock)
    }
    val context = session.context.toMap
    context("warmup_budget_s") shouldBe "0.0"
    context("warmup_cut_short") shouldBe "2 (first: b)"
    context.keySet shouldBe Set("warmup_budget_s", "warmup_spent_s", "warmup_cut_short")
  }
