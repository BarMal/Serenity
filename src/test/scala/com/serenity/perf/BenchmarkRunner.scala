package com.serenity.perf

import java.lang.management.ManagementFactory
import java.util.concurrent.atomic.AtomicReference

import com.serenity.testkit.StateManagerOwner

/** Measurement machinery, separated from the benchmark definitions so that how a number is produced can be reviewed
  * apart from what is being measured.
  */
object BenchmarkRunner:

  /** Every frame benchmark is tracked by prefix, so a new `laptop.*`, `render.*`, `command_runner.*`, `skia.*` or
    * `novel.*` benchmark is covered without being listed. The set below adds the individually chosen ones from other
    * families.
    */
  private val AllocationTrackedPrefixes =
    List(
      "laptop.",
      "render.",
      "command_runner.",
      "layout.anchor_wrap.",
      "layout.cold_font.",
      "text.boundary.",
      "text.counts.",
      "index.walk.",
      "tui.frame.",
      "tui.input.",
      "skia.",
      "skia_gl.",
      "novel.",
      "readout.",
      "readout_off."
    )

  private[perf] def tracksAllocation(name: String): Boolean =
    AllocationTracked.contains(name) || AllocationTrackedPrefixes.exists(name.startsWith)

  private val AllocationTracked =
    Set(
      "reducer.normal_editing",
      "reducer.backspace",
      "reducer.delete_word_backward",
      "reducer.arrow_navigation",
      "reducer.extend_selection",
      "reducer.multi_cursor_insert",
      "reducer.multi_cursor_move",
      "reducer.multi_cursor_move_down",
      "reducer.deep_scroll.plain",
      "reducer.deep_scroll.rich_text",
      "prose.rich_text_typing",
      "prose.markdown_typing.chapter_ghosts",
      "prose.markdown_enter.renumber",
      "render.long_measured_line.skia_raster",
      "layout.aligned_prose.cached_snapshot",
      "layout.aligned_prose.moved_lines",
      "layout.heading_prose.uncached_snapshot",
      "damage.single_char_long_line.rows",
      "damage.single_char_long_line.cells",
      "damage.single_char_short_line.rows",
      "damage.single_char_short_line.cells",
      "damage.multi_cursor.rows",
      "damage.multi_cursor.cells",
      "damage.markdown.rows",
      "damage.markdown.cells",
      "damage.scroll.rows",
      "damage.scroll.cells",
      "damage.caret_move_100k_lines.rows",
      "damage.caret_move_100k_lines.cells",
      "equals.appstate.same_reference",
      "equals.appstate.shared_fields_different_instance",
      "equals.appstate.independent_equal_content",
      "equals.buffer.same_reference",
      "equals.buffer.shared_fields_different_instance",
      "equals.buffer.independent_equal_content",
      "equals.appstate.multi_buffer_session.same_reference",
      "equals.appstate.multi_buffer_session.one_buffer_edited",
      "equals.appstate.multi_buffer_session.independent_equal_content",
      "tui.flush.typing_frame.200x60",
      "tui.flush.idle.200x60",
      "tui.clear.preserved_rows.200x60"
    )

  /** What a benchmark verifies and times. */
  final private[perf] case class Body(verify: () => Unit, run: () => Any)

  /** How a benchmark is run when its every call changes what the next one measures, as typing without deleting does.
    * Which calls are timed must not depend on how fast they are, or a faster build times a longer document: so their
    * number is fixed, `warmups` before the first sample and `batch` in each.
    */
  final private[perf] case class Growing(warmups: Int, batch: Int = 1)

  /** `prepare` builds whatever `verify` and `run` measure; see [[Benchmark.sharing]]. A benchmark made without one is
    * built where it is declared. `strict`, when there is one, is the body the runner times instead of `verify` and
    * `run`, which then only stand in for it; see [[Benchmark.lazily]].
    */
  final private[perf] case class Benchmark(
      name: String,
      warmups: Int,
      iterations: Int,
      verify: () => Unit,
      run: () => Any,
      minBatch: Int = 1,
      settleJit: Boolean = false,
      fixedSampleCount: Boolean = false,
      prepare: () => Unit = () => (),
      strict: Option[() => Body] = None,
      allThreads: Boolean = false,
      freshFixture: Option[() => Unit] = None,
      releaseFixture: Option[() => Unit] = None,
      growing: Option[Growing] = None,
      reported: Option[() => Double] = None
  ):

    /** Whether more samples than `iterations` would change what the median measures. */
    def hasFixedSamples: Boolean = fixedSampleCount || growing.isDefined

    /** Builds the next call's own fixture, for a benchmark made by [[Benchmark.fresh]]; nothing for any other. */
    def prepareCall(): Unit = freshFixture.foreach(_())

    /** Releases what the last call's fixture acquired, once nothing measures that call any more. */
    def finishCall(): Unit = releaseFixture.foreach(_())

    /** Also reports what every thread allocated while the benchmark ran, for one whose work runs off the benchmark's
      * own thread, where `allocation_p50_bytes` sees only the caller.
      */
    def measuringAllThreads: Benchmark = copy(allThreads = true)

  private[perf] object Benchmark:

    /** Declares `members` without building their fixtures. `fixtures` is evaluated once, by whichever member the runner
      * reaches first and before that member is verified, warmed up or timed; a member the runner never reaches builds
      * nothing. It has to name every fixture the members' `verify` and `run` use: one it leaves out is built by the
      * first call that needs it, inside the warm-up.
      */
    def sharing(fixtures: => Any)(members: List[Benchmark]): List[Benchmark] =
      lazy val built = fixtures
      members.map(member =>
        member.copy(prepare = () =>
          member.prepare()
          val _ = built)
      )

    /** [[sharing]] for a benchmark whose fixtures are its own. */
    def building(fixtures: => Any)(member: Benchmark): Benchmark =
      lazy val built = fixtures
      member.copy(prepare = () =>
        member.prepare()
        val _ = built)

    /** A benchmark whose `body` is built when the runner reaches it, before it is verified, warmed up or timed. The
      * body's closures capture what it built directly, so a call that costs nanoseconds does not also pay to find its
      * fixture; use this for such a benchmark, and [[sharing]] where a call costs microseconds or more.
      */
    def lazily(
      name: String,
      warmups: Int,
      iterations: Int,
      minBatch: Int = 1,
      settleJit: Boolean = false,
      fixedSampleCount: Boolean = false
    )(body: => Body): Benchmark =
      lazy val built = body
      Benchmark(
        name,
        warmups,
        iterations,
        () => built.verify(),
        () => built.run(),
        minBatch,
        settleJit,
        fixedSampleCount,
        prepare = () =>
          val _ = built
        ,
        strict = Some(() => built)
      )

    /** A benchmark of what happens once per fixture: every call, `verify`'s included, gets one that no call has used.
      * Building it is neither timed nor counted as allocation. A sample is one call, and there are exactly `iterations`
      * of them, as each costs a whole fixture.
      */
    def fresh[A](name: String, warmups: Int, iterations: Int)(
      fixture: StateManagerOwner ?=> A
    )(verify: A => Unit, run: A => Any): Benchmark =
      val next  = new AtomicReference[Option[A]](None)
      val owner = new AtomicReference[Option[StateManagerOwner.Opened]](None)
      def take(): A =
        next.getAndSet(None).getOrElse(sys.error(s"$name was called without a fixture of its own"))
      def release(): Unit = owner.getAndSet(None).foreach(_.release())
      Benchmark(
        name,
        warmups,
        iterations,
        () => verify(take()),
        () => run(take()),
        fixedSampleCount = true,
        freshFixture = Some { () =>
          release()
          val opened = StateManagerOwner.opened()
          owner.set(Some(opened))
          next.set(Some(fixture(using opened)))
        },
        releaseFixture = Some(() => release())
      )

    /** As [[fresh]], but a sample is the milliseconds `run` reports, not how long the call took: for a call that paces
      * itself, such as keys typed at a typing cadence, and times only part of what it does. Allocation is still the
      * whole call's.
      */
    def freshReporting[A](name: String, warmups: Int, iterations: Int)(
      fixture: StateManagerOwner ?=> A
    )(verify: A => Unit, run: A => Double): Benchmark =
      val last = new AtomicReference[Double](0.0)
      val timed = fresh(name, warmups, iterations)(fixture)(
        verify,
        built =>
          val ms = run(built)
          last.set(ms)
          ms
      )
      timed.copy(reported = Some { () =>
        val _ = timed.run()
        last.get
      })

  final private[perf] case class BenchmarkResult(
      name: String,
      iterations: Int,
      warmupInvocations: Int,
      batch: Int,
      minMs: Double,
      p50Ms: Double,
      p95Ms: Double,
      maxMs: Double,
      allocationP50Bytes: Option[Long],
      allocationP95Bytes: Option[Long],
      retainedBytes: Option[Long] = None,
      allocationAllThreadsP50Bytes: Option[Long] = None,
      allocationAllThreadsP95Bytes: Option[Long] = None
  )

  /** Warm up until the JIT has had a fair chance rather than a fixed handful of invocations: HotSpot needs roughly 200
    * invocations for C1 and 10,000 for C2, and measuring below that reports interpreted performance. That matters most
    * for the comparison this harness exists to make -- indirection and short-lived allocation are penalised heavily in
    * the interpreter and largely optimised away by C2, so an under-warmed benchmark systematically favours whichever
    * version allocates less.
    *
    * The budget is a wall-clock ceiling so slow benchmarks stay bounded while microsecond ones get tens of thousands of
    * invocations.
    */
  private val WarmupBudgetNanos    = 500_000_000L
  private val MaxWarmupInvocations = 200_000

  /** Batch invocations until a timed sample is far enough above `System.nanoTime` resolution and its call overhead. */
  private val TargetSampleNanos = 2_000_000L
  private val MaxBatch          = 100_000

  /** C2 compiles on its own thread, so the swap from profiled to optimised code can land seconds after the invocation
    * counters trip, and a fixed count leaves the timed samples straddling it. Past the warmup floor, a benchmark that
    * opts in keeps running until the median per-call time of the older and newer halves of a two-second window agree.
    */
  private val SettleRoundNanos   = 100_000_000L
  private val SettleWindowRounds = 20
  private val SettleTolerance    = 1.05
  private val MaxSettleNanos     = 30_000_000_000L

  /** A benchmark of a few milliseconds per sample finishes its 8 to 60 samples inside 20 to 200 ms, so one stall that
    * long -- a GC pause, a noisy neighbour on a shared runner -- moves every sample and with them the median. Sampling
    * on past the configured count until the samples span this window lets the median ride out a stall shorter than half
    * of it. A benchmark whose calls change what later ones measure opts out ([[Growing]], or `fixedSampleCount`).
    */
  private[perf] val MinSamplingWindowNanos = 400_000_000L
  private[perf] val MaxSamples             = 1_000

  private val sink = new java.util.concurrent.atomic.AtomicLong(0L)

  /** `-Dserenity.bench.slowdown=2` makes every timed call take that many times as long, by spinning for the extra time
    * after it. It stands in for a real regression when the CI gate itself is being checked: a gate that cannot see an
    * injected 2x slowdown cannot see a real one. Unset or at most 1, the benchmark runs untouched.
    */
  private[perf] def slowdownFactor(property: Option[String]): Option[Double] =
    property.flatMap(_.toDoubleOption).filter(_ > 1.0)

  private val Slowdown = slowdownFactor(sys.props.get("serenity.bench.slowdown"))

  @annotation.tailrec
  private def spinUntil(deadline: Long): Unit =
    if System.nanoTime() < deadline then
      Thread.onSpinWait()
      spinUntil(deadline)

  private def slowed(run: () => Any): () => Any =
    Slowdown.fold(run) { factor => () =>
      val started = System.nanoTime()
      val result  = run()
      val taken   = System.nanoTime() - started
      spinUntil(System.nanoTime() + ((factor - 1.0) * taken).toLong)
      result
    }

  /** `identityHashCode` rather than `hashCode`: it reads the object header instead of traversing the value, so it does
    * not add the cost of hashing an `AppState` to every measured invocation. It pins the returned result, which escapes
    * in production too, while leaving a benchmark's internal short-lived allocations free to be scalar-replaced.
    */
  private def repeat(times: Int, run: () => Any): Long =
    (0 until times).foldLeft(0L)((acc, _) => acc + System.identityHashCode(run()))

  /** Warms `benchmark` up for as long as its code takes to settle, and finds a batch long enough to time. */
  private def warmedByTime(benchmark: Benchmark, warmup: WarmupExtension.Session): (Int, Int) =
    val (invocations, observed) = warmUp(benchmark, System.nanoTime() + WarmupBudgetNanos, 0, 0L)
    sink.addAndGet(observed)
    sink.addAndGet(warmup.extend(benchmark.name, benchmark.run, invocations, benchmark.fixedSampleCount))
    if benchmark.settleJit || BenchmarkIterationCounts.JitSettled.contains(benchmark.name) then
      sink.addAndGet(settle(benchmark.run, System.nanoTime() + MaxSettleNanos, Vector.empty, 0L))
    val batch = if benchmark.freshFixture.isDefined then 1 else calibrate(benchmark.run, 1).max(benchmark.minBatch)
    (invocations, batch)

  @annotation.tailrec
  private def warmUp(benchmark: Benchmark, deadline: Long, done: Int, acc: Long): (Int, Long) =
    if done >= MaxWarmupInvocations || (done >= benchmark.warmups && System.nanoTime() >= deadline) then (done, acc)
    else
      benchmark.prepareCall()
      val observed = System.identityHashCode(benchmark.run())
      benchmark.finishCall()
      warmUp(benchmark, deadline, done + 1, acc + observed)

  @annotation.tailrec
  private def settle(run: () => Any, deadline: Long, recent: Vector[Double], acc: Long): Long =
    val (nanosPerCall, observed) = timedRound(run)
    val window                   = (recent :+ nanosPerCall).takeRight(SettleWindowRounds)
    if isSteady(window) || System.nanoTime() >= deadline then acc + observed
    else settle(run, deadline, window, acc + observed)

  private def timedRound(run: () => Any): (Double, Long) =
    val started = System.nanoTime()

    @annotation.tailrec
    def loop(calls: Int, acc: Long): (Int, Long) =
      val observed = acc + System.identityHashCode(run())
      if System.nanoTime() - started >= SettleRoundNanos then (calls + 1, observed) else loop(calls + 1, observed)

    val (calls, observed) = loop(0, 0L)
    ((System.nanoTime() - started).toDouble / calls, observed)

  private[perf] def isSteady(window: Vector[Double]): Boolean =
    window.length >= SettleWindowRounds && {
      val (earlier, later) = window.splitAt(window.length / 2)
      val (before, after)  = (median(earlier), median(later))
      before.max(after) <= before.min(after) * SettleTolerance
    }

  private def median(values: Vector[Double]): Double = values.sorted.apply(values.length / 2)

  private[perf] def enoughSamples(
    collected: Int,
    minimum: Int,
    elapsedNanos: Long,
    extendToWindow: Boolean = true
  ): Boolean =
    collected >= MaxSamples || (collected >= minimum && (!extendToWindow || elapsedNanos >= MinSamplingWindowNanos))

  private def sample(benchmark: Benchmark, batch: Int): Vector[Double] =
    @annotation.tailrec
    def loop(collected: Vector[Double], elapsedNanos: Long, observed: Long): (Vector[Double], Long) =
      if enoughSamples(collected.length, benchmark.iterations, elapsedNanos, !benchmark.hasFixedSamples) then
        (collected, observed)
      else
        benchmark.prepareCall()
        val started = System.nanoTime()
        // An injected slowdown scales what a call reports, as it would have stretched the span the call timed.
        val reported = benchmark.reported.map(report => report() * Slowdown.getOrElse(1.0))
        val seen     = if reported.isDefined then 0L else repeat(batch, benchmark.run)
        val elapsed  = System.nanoTime() - started
        benchmark.finishCall()
        val ms = reported.getOrElse(elapsed.toDouble / 1_000_000.0 / batch)
        loop(collected :+ ms, elapsedNanos + elapsed, observed + seen)

    val (samples, observed) = loop(Vector.empty, 0L, 0L)
    sink.addAndGet(observed)
    samples.sorted

  @annotation.tailrec
  private def calibrate(run: () => Any, batch: Int): Int =
    if batch >= MaxBatch then batch
    else
      val started  = System.nanoTime()
      val observed = repeat(batch, run)
      sink.addAndGet(observed)
      if System.nanoTime() - started >= TargetSampleNanos then batch else calibrate(run, batch * 2)

  private val allocationBean = ManagementFactory.getThreadMXBean match
    case bean: com.sun.management.ThreadMXBean if bean.isThreadAllocatedMemorySupported =>
      if !bean.isThreadAllocatedMemoryEnabled then bean.setThreadAllocatedMemoryEnabled(true)
      Some(bean)
    case _ => None

  /** Bytes allocated between two readings of every live thread's counter. A thread started in between counts whole; one
    * that ended in between is lost, as its final count is no longer readable.
    */
  private[perf] def allocatedAcrossThreads(before: Map[Long, Long], after: Map[Long, Long]): Long =
    after.map((threadId, allocated) => (allocated - before.getOrElse(threadId, 0L)).max(0L)).sum

  private def allThreadsAllocation(bean: com.sun.management.ThreadMXBean): Map[Long, Long] =
    val ids = bean.getAllThreadIds
    ids.zip(bean.getThreadAllocatedBytes(ids)).filter(_._2 >= 0L).toMap

  /** Runs the benchmarks whose names start with any of `prefixes`, or all of them when there are none. */
  /** As [[runMatching]], with the warm-up session `sessionFor` makes for the number of rows `prefixes` select, which it
    * returns for its budget's report.
    */
  private[perf] def runSized(
    prefixes: List[String],
    benchmarks: List[Benchmark],
    sessionFor: Int => WarmupExtension.Session
  ): (List[BenchmarkResult], WarmupExtension.Session) =
    val selected = benchmarks.filter(b => prefixes.isEmpty || prefixes.exists(b.name.startsWith))
    val session  = sessionFor(selected.size)
    (runMatching(Nil, selected, session), session)

  private[perf] def runMatching(
    prefixes: List[String],
    benchmarks: List[Benchmark],
    warmup: WarmupExtension.Session = WarmupExtension.Session.off
  ): List[BenchmarkResult] =
    benchmarks.filter(b => prefixes.isEmpty || prefixes.exists(b.name.startsWith)).map(runBenchmark(_, warmup))

  private[perf] def runBenchmark(
    declared: Benchmark,
    warmup: WarmupExtension.Session = WarmupExtension.Session.off
  ): BenchmarkResult =
    declared.prepare()
    val built = declared.strict.fold(declared)(strict => declared.copy(verify = strict().verify, run = strict().run))
    val benchmark = built.copy(run = slowed(built.run))
    benchmark.prepareCall()
    benchmark.verify()
    benchmark.finishCall()
    val (warmupInvocations, batch) =
      benchmark.growing.fold(warmedByTime(benchmark, warmup)) { growing =>
        sink.addAndGet(repeat(growing.warmups, benchmark.run))
        (growing.warmups, growing.batch)
      }
    val samples = sample(benchmark, batch)
    val tracked = tracksAllocation(benchmark.name)
    val allocationPasses =
      if tracked then
        allocationBean
          .map { bean =>
            val threadId = Thread.currentThread().threadId()
            (0 until benchmark.iterations).map { _ =>
              benchmark.prepareCall()
              val allBefore = if benchmark.allThreads then allThreadsAllocation(bean) else Map.empty[Long, Long]
              val started   = bean.getThreadAllocatedBytes(threadId)
              val observed  = repeat(batch, benchmark.run)
              val allocated = bean.getThreadAllocatedBytes(threadId) - started
              val acrossAll =
                if benchmark.allThreads then Some(allocatedAcrossThreads(allBefore, allThreadsAllocation(bean)))
                else None
              benchmark.finishCall()
              sink.addAndGet(observed)
              ((allocated / batch).max(0L), acrossAll.map(_ / batch))
            }
          }
          .getOrElse(Vector.empty)
      else Vector.empty
    val allocationSamples = allocationPasses.map(_._1).sorted
    val allThreadsSamples = allocationPasses.flatMap(_._2).sorted
    BenchmarkResult(
      name = benchmark.name,
      iterations = samples.length,
      warmupInvocations = warmupInvocations,
      batch = batch,
      minMs = samples.headOption.getOrElse(0.0),
      p50Ms = percentile(samples, 0.50),
      p95Ms = percentile(samples, 0.95),
      maxMs = samples.lastOption.getOrElse(0.0),
      allocationP50Bytes = allocationSamples.headOption.map(_ => percentileLong(allocationSamples, 0.50)),
      allocationP95Bytes = allocationSamples.headOption.map(_ => percentileLong(allocationSamples, 0.95)),
      allocationAllThreadsP50Bytes = allThreadsSamples.headOption.map(_ => percentileLong(allThreadsSamples, 0.50)),
      allocationAllThreadsP95Bytes = allThreadsSamples.headOption.map(_ => percentileLong(allThreadsSamples, 0.95))
    )

  private def percentile(samples: IndexedSeq[Double], percentile: Double): Double =
    if samples.isEmpty then 0.0
    else
      val index = math.ceil(percentile.max(0.0).min(1.0) * samples.length).toInt - 1
      samples(index.max(0).min(samples.length - 1))

  private def percentileLong(samples: IndexedSeq[Long], percentile: Double): Long =
    if samples.isEmpty then 0L
    else
      val index = math.ceil(percentile.max(0.0).min(1.0) * samples.length).toInt - 1
      samples(index.max(0).min(samples.length - 1))

  /** `retained_bytes` is filled only by the `footprint.*` rows, whose timing columns are zero; timed rows leave it
    * empty. The all-threads allocation columns follow it, filled only by rows that ask for them; each column joined
    * after the older layout, so a reader of that layout still parses every row.
    */
  private[perf] val csvHeader =
    "name,iterations,warmup_invocations,batch,min_ms,p50_ms,p95_ms,max_ms," +
      "allocation_p50_bytes,allocation_p95_bytes,retained_bytes," +
      "allocation_all_threads_p50_bytes,allocation_all_threads_p95_bytes"

  /** What the machine is, and then what a run adds about itself, such as the GL it drew with. */
  private[perf] def contextLines(added: List[(String, String)]): List[String] =
    val machine = List(
      "java_runtime" -> System.getProperty("java.runtime.version", "unknown"),
      "java_vendor"  -> System.getProperty("java.vendor", "unknown"),
      "os"           -> s"${System.getProperty("os.name", "unknown")} ${System.getProperty("os.version", "unknown")}",
      "available_processors" -> Runtime.getRuntime.availableProcessors().toString
    )
    (machine ++ added).map((key, value) => s"context,$key,$value")

  private[perf] def printContext(added: List[(String, String)] = Nil): Unit =
    println("Serenity performance benchmarks")
    contextLines(added).foreach(println)

  private[perf] def printResults(results: List[BenchmarkResult], context: List[(String, String)] = Nil): Unit =
    printContext(context)
    println(csvHeader)
    results.foreach(result => println(csvRow(result)))

  private[perf] def csvRow(result: BenchmarkResult): String =
    val allocationP50 = result.allocationP50Bytes.fold("")(_.toString)
    val allocationP95 = result.allocationP95Bytes.fold("")(_.toString)
    val retained      = result.retainedBytes.fold("")(_.toString)
    val allThreads50  = result.allocationAllThreadsP50Bytes.fold("")(_.toString)
    val allThreads95  = result.allocationAllThreadsP95Bytes.fold("")(_.toString)
    f"${result.name},${result.iterations},${result.warmupInvocations},${result.batch}," +
      f"${result.minMs}%.7f,${result.p50Ms}%.7f,${result.p95Ms}%.7f,${result.maxMs}%.7f,$allocationP50,$allocationP95,$retained," +
      s"$allThreads50,$allThreads95"
