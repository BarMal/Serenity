package com.serenity.app

import java.io.PrintStream
import java.nio.file.{Files, Path}

import scala.concurrent.duration.{DurationInt, FiniteDuration}

import cats.effect.{Deferred, IO}
import cats.syntax.all.*

/** What `--startup-probe` reports (#2420): the editor is interactive once a keystroke typed after the first frame has
  * been applied and painted. The harness times the marker line from process start, as it times [[SmokeTest.readyLine]].
  * Every outcome releases `quit`, so a probe that cannot finish cannot hang the launch.
  */
object StartupProbe:

  val interactiveLine: String = "SERENITY_PROBE_INTERACTIVE"
  val timedOutLine: String    = "SERENITY_PROBE_TIMED_OUT"
  val failedLine: String      = "SERENITY_PROBE_FAILED"
  val practisedLine: String   = "SERENITY_PROBE_PRACTISED"

  /** `-Dserenity.probe.practice=<keys>` has the probe go on typing after its first key, so that the start-up cache
    * trained from the launch holds the JVM's profiles of typing (scripts/train-aot-cache.sh).
    */
  val PracticeProperty: String = "serenity.probe.practice"

  /** A little over a frame at 60 a second, so most keys get a frame of their own. */
  val PracticePace: FiniteDuration = 20.millis

  /** Long enough for [[StartupWarmUp]], which the first key ends: about five seconds on four cores. */
  val WarmUpAllowance: FiniteDuration = 10.seconds

  private val PracticeText = "The harbour was quiet at dusk; val boats = moored.map(_.name).sorted // twelve of them. "

  val TypedChar: Char = 'a'

  def userHome: Path = Path.of(System.getProperty("user.home"))

  /** A guard against a hang, not a target. First frame measured 1.5 to 3 s on CI runners (#2420) and about 9 s by hand
    * on the laptop (#1812, as cited there), so 30 s is a ceiling above the slowest of those; it makes no performance
    * claim.
    */
  val Timeout: FiniteDuration = 30.seconds

  /** A file the harness creates in the home it hands the app (`-Duser.home`), to say that home is its own. */
  val IsolatedHomeMarker: String = ".serenity-startup-probe-home"

  /** The probe types a character, so it must never run against someone's real files or session: only in safe mode,
    * which keeps its session in a scratch folder and changes nothing on disk, or in a home that carries the marker.
    */
  def refusal(options: LaunchOptions, userHome: Path): Option[String] =
    val marked = Files.isRegularFile(userHome.resolve(IsolatedHomeMarker))
    Option.when(options.startupProbe && !options.safeMode && !marked)(
      "--startup-probe types a character into the editor, so it needs --safe-mode or a home the harness has marked " +
        s"as its own (a file named $IsolatedHomeMarker in user.home). Not starting."
    )

  def run(
    inject: IO[Unit],
    keyPainted: IO[Unit],
    quit: Deferred[IO, Unit],
    timeout: FiniteDuration,
    out: PrintStream = System.out,
    practice: IO[Unit] = IO.unit
  ): IO[Unit] =
    def report(line: String): IO[Unit] = IO { out.println(line); out.flush() }
    val painted: IO[String]            = keyPainted.as(interactiveLine).timeoutTo(timeout, IO.pure(timedOutLine))
    val outcome: IO[String]            = (inject >> painted).handleError(_ => failedLine)
    outcome.flatMap(line =>
      report(line) >> IO.whenA(line == interactiveLine)(practice.handleErrorWith(_ => report(failedLine)))
    ) >> quit.complete(()).void

  /** A launch that practises typing is recorded for the start-up cache, which should know the warm-up too: a warm-up
    * missing from it loads its classes one by one while the first frame is drawn.
    */
  def beforeFirstKey(properties: Map[String, String], warmUp: FiniteDuration = WarmUpAllowance): IO[Unit] =
    IO.whenA(properties.contains(PracticeProperty))(IO.sleep(warmUp))

  /** A launch recorded for the start-up cache draws the start page, as every launch without a file does, before its
    * document opens. One that opened the document at once left the start page out of the cache, and drawing it took
    * about 50 ms longer (#2422).
    */
  def startsOnStartPage(options: LaunchOptions, properties: Map[String, String]): Boolean =
    options.startupProbe && properties.contains(PracticeProperty)

  /** Types the keys [[PracticeProperty]] asks for, then says how many; a launch without it types none. */
  def practice(
    typeCharacter: Char => IO[Unit],
    properties: Map[String, String],
    out: PrintStream = System.out,
    pace: FiniteDuration = PracticePace
  ): IO[Unit] =
    properties.get(PracticeProperty).traverse_ { value =>
      for
        keys <- IO.fromOption(value.trim.toIntOption.filter(_ > 0))(
          new IllegalArgumentException(s"-D$PracticeProperty=$value: give the keys to type, a whole number above zero")
        )
        _ <- List
          .tabulate(keys)(index => PracticeText(index % PracticeText.length))
          .traverse_(char => typeCharacter(char) >> IO.sleep(pace))
        _ <- IO { out.println(s"$practisedLine $keys"); out.flush() }
      yield ()
    }

  /** What the first painted frame does: a smoke test prints the ready line and quits, a probe prints it and starts
    * `probe` in the background, and any other launch does nothing.
    */
  def firstFrame(
    options: LaunchOptions,
    quit: Deferred[IO, Unit],
    probe: IO[Unit],
    out: PrintStream = System.out
  ): IO[Unit] =
    if options.startupProbe then SmokeTest.printReady(out) >> probe.start.void
    else IO.whenA(options.smokeTest)(SmokeTest.announceReady(quit, out))
