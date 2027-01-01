package com.serenity.testkit

import java.lang.management.ManagementFactory
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.StandardOpenOption.{APPEND, CREATE}
import java.nio.file.{Files, Path, Paths}
import java.time.Instant
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong}

import scala.annotation.tailrec
import scala.concurrent.duration.{Duration, DurationInt, DurationLong, FiniteDuration}
import scala.util.Try

/** Records when the whole test JVM stops running for a while, so a test that overshot its budget can be matched to a
  * stall rather than blamed on its own work.
  *
  * A daemon thread sleeps [[Interval]] and measures how long the sleep really took. A GC pause, a safepoint, CPU
  * starvation or a slow disk all delay it together with every test thread; a lateness above [[Threshold]] is appended
  * to the file named by the [[PathProperty]] system property, stamped with the wall-clock time the thread woke, which
  * is the same clock a JUnit report's `timestamp` and the `-Xlog` decorations use. The property is unset locally, so
  * nothing is written there.
  *
  * The lateness above [[Floor]] also adds up to [[stalledMillis]]: the time the whole JVM was not running, whatever
  * stopped it. A collector's own count misses a stall where one thread kept a safepoint waiting (#3378), so this runs
  * in every test JVM and is what `HangBound` takes away from a test's running time.
  */
object StallSampler:

  val PathProperty = "serenity.test.stallLog"

  val Interval: FiniteDuration  = 100.millis
  val Threshold: FiniteDuration = 250.millis

  /** Lateness under this is the scheduler's jitter, not a stall, and left out of [[stalledMillis]]. */
  val Floor: FiniteDuration = 20.millis

  final case class Stall(woke: Instant, jvmUptime: FiniteDuration, lateness: FiniteDuration)

  trait Sampler:
    def stop(): Unit

    /** The lateness above the floor, added up since the sampler started. */
    def stalledMillis(): Long

  /** How far past `interval` a sleep that began at `before` and ended at `after` (monotonic nanoseconds) ran. */
  def lateness(interval: FiniteDuration, before: Long, after: Long): FiniteDuration =
    ((after - before).nanos - interval).max(Duration.Zero)

  def render(stall: Stall): String =
    s"${stall.woke} uptime=${stall.jvmUptime.toMillis}ms late=${stall.lateness.toMillis}ms"

  def header(path: Path, started: Instant): String =
    s"# stall sampler started $started; each line is a wake more than ${Threshold.toMillis} ms late " +
      s"(interval ${Interval.toMillis} ms), stamped with the wake time -> $path"

  def pathFrom(property: Option[String]): Option[Path] =
    property.map(_.trim).filter(_.nonEmpty).map(Paths.get(_))

  /** Starts the sampler once per test JVM, writing its stalls to the file [[PathProperty]] names when it is set. */
  def startFromProperties(): Unit =
    val _ = jvmSampler

  /** Milliseconds the test JVM has stalled since its sampler started; starts the sampler on first use. */
  def stalledMillis(): Long = jvmSampler.stalledMillis()

  def isRunning: Boolean = started.get

  private val started = AtomicBoolean(false)

  private lazy val jvmSampler: Sampler =
    val log = pathFrom(Option(System.getProperty(PathProperty)))
    log.foreach(path => appendLines(path, List(header(path, Instant.now))))
    started.set(true)
    start(
      Interval,
      Threshold,
      () => System.nanoTime,
      millis => Thread.sleep(millis),
      stall => log.foreach(path => appendLines(path, List(render(stall))))
    )

  def start(
    interval: FiniteDuration,
    threshold: FiniteDuration,
    nanoTime: () => Long,
    sleep: Long => Unit,
    record: Stall => Unit,
    floor: FiniteDuration = Floor
  ): Sampler =
    val stopped = AtomicBoolean(false)
    val stalled = AtomicLong(0L)
    val onLate: FiniteDuration => Unit = late =>
      if late > floor then
        val _ = stalled.addAndGet(late.toMillis)
    val thread =
      Thread(() => watch(stopped, interval, threshold, nanoTime, sleep, record, onLate), "stall-sampler")
    thread.setDaemon(true)
    thread.start()
    new Sampler:
      def stop(): Unit          = stopped.set(true)
      def stalledMillis(): Long = stalled.get

  @tailrec
  private def watch(
    stopped: AtomicBoolean,
    interval: FiniteDuration,
    threshold: FiniteDuration,
    nanoTime: () => Long,
    sleep: Long => Unit,
    record: Stall => Unit,
    onLate: FiniteDuration => Unit
  ): Unit =
    if !stopped.get then
      val before = nanoTime()
      sleep(interval.toMillis)
      val late = lateness(interval, before, nanoTime())
      if !stopped.get then onLate(late)
      if late > threshold && !stopped.get then
        record(Stall(Instant.now, ManagementFactory.getRuntimeMXBean.getUptime.millis, late))
      watch(stopped, interval, threshold, nanoTime, sleep, record, onLate)

  /** A diagnostic must never fail a test run, so an unwritable file only loses the line. */
  private def appendLines(path: Path, lines: List[String]): Unit =
    val _ = Try {
      Option(path.toAbsolutePath.getParent).foreach(Files.createDirectories(_))
      Files.write(path, lines.map(_ + System.lineSeparator).mkString.getBytes(UTF_8), CREATE, APPEND)
    }

end StallSampler
