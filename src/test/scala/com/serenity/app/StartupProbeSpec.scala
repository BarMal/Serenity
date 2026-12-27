package com.serenity.app

import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref}
import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class StartupProbeSpec extends AnyFlatSpec with Matchers:

  final private class Console:
    private val buffer = new ByteArrayOutputStream()
    val out            = new PrintStream(buffer, true, StandardCharsets.UTF_8)
    def text: String   = buffer.toString(StandardCharsets.UTF_8)

  "StartupProbe.run" should "inject once, wait for the paint, then print the marker and release quit" in {
    val console = Console()

    val (injections, quitReleased, printedBeforePaint) = (for
      quit     <- Deferred[IO, Unit]
      painted  <- Deferred[IO, Unit]
      injected <- Ref.of[IO, Int](0)
      probe <- StartupProbe
        .run(injected.update(_ + 1), painted.get, quit, 5.seconds, console.out)
        .start
      _      <- IO.sleep(100.millis)
      before <- IO(console.text)
      _      <- painted.complete(())
      _      <- probe.joinWithNever
      count  <- injected.get
      freed  <- quit.tryGet
    yield (count, freed.isDefined, before)).unsafeRunSync()

    injections shouldBe 1
    printedBeforePaint shouldBe empty
    quitReleased shouldBe true
    console.text.trim shouldBe StartupProbe.interactiveLine
  }

  it should "print the marker before the quit signal can be observed" in {
    val console = Console()

    val printedWhenQuitSeen = (for
      quit <- Deferred[IO, Unit]
      seen <- quit.get.map(_ => console.text).start
      _    <- StartupProbe.run(IO.unit, IO.unit, quit, 5.seconds, console.out)
      text <- seen.joinWithNever
    yield text).unsafeRunSync()

    printedWhenQuitSeen.trim shouldBe StartupProbe.interactiveLine
  }

  it should "report a timeout, and still release quit, when the key is never painted" in {
    val console = Console()

    val released = (for
      quit  <- Deferred[IO, Unit]
      _     <- StartupProbe.run(IO.unit, IO.never, quit, 200.millis, console.out)
      freed <- quit.tryGet
    yield freed.isDefined).unsafeRunSync()

    released shouldBe true
    console.text.trim shouldBe StartupProbe.timedOutLine
  }

  it should "report a failed injection as a timeout line and still release quit" in {
    val console = Console()

    val broken = IO.raiseError[Unit](new RuntimeException("no window"))

    val released = (for
      quit  <- Deferred[IO, Unit]
      _     <- StartupProbe.run(broken, IO.never, quit, 5.seconds, console.out)
      freed <- quit.tryGet
    yield freed.isDefined).unsafeRunSync()

    released shouldBe true
    console.text.trim shouldBe StartupProbe.failedLine
  }

  it should "practise typing after the key is reported, and release quit only when that is done" in {
    val console = Console()

    val (reportedFirst, quitDuring, quitAfter) = (for
      quit     <- Deferred[IO, Unit]
      reported <- Ref.of[IO, Boolean](false)
      during   <- Ref.of[IO, Boolean](true)
      practice = IO(console.text.contains(StartupProbe.interactiveLine)).flatMap(reported.set) >>
        quit.tryGet.flatMap(freed => during.set(freed.isDefined))
      _     <- StartupProbe.run(IO.unit, IO.unit, quit, 5.seconds, console.out, practice)
      first <- reported.get
      early <- during.get
      freed <- quit.tryGet
    yield (first, early, freed.isDefined)).unsafeRunSync()

    reportedFirst shouldBe true
    quitDuring shouldBe false
    quitAfter shouldBe true
  }

  it should "not practise when the first key was never painted" in {
    val console = Console()

    val practised = (for
      quit      <- Deferred[IO, Unit]
      practised <- Ref.of[IO, Boolean](false)
      _         <- StartupProbe.run(IO.unit, IO.never, quit, 200.millis, console.out, practised.set(true))
      result    <- practised.get
    yield result).unsafeRunSync()

    practised shouldBe false
  }

  it should "report a failed practice and still release quit" in {
    val console = Console()

    val released = (for
      quit <- Deferred[IO, Unit]
      _ <- StartupProbe
        .run(IO.unit, IO.unit, quit, 5.seconds, console.out, IO.raiseError(new RuntimeException("no window")))
      freed <- quit.tryGet
    yield freed.isDefined).unsafeRunSync()

    released shouldBe true
    console.text.linesIterator.toList shouldBe List(StartupProbe.interactiveLine, StartupProbe.failedLine)
  }

  private def typedInPractice(properties: Map[String, String]): (String, String) =
    val console = Console()
    val typed = (for
      typed  <- Ref.of[IO, String]("")
      _      <- StartupProbe.practice(char => typed.update(_ + char), properties, console.out, pace = 0.millis)
      result <- typed.get
    yield result).unsafeRunSync()
    (typed, console.text.trim)

  "StartupProbe.practice" should "type as many keys as the property asks for, then say how many" in {
    val (typed, printed) = typedInPractice(Map(StartupProbe.PracticeProperty -> "500"))

    typed.length shouldBe 500
    typed should include(" ")
    printed shouldBe s"${StartupProbe.practisedLine} 500"
  }

  it should "type and say nothing for a probe that asks for none" in {
    typedInPractice(Map.empty) shouldBe ("", "")
  }

  it should "fail for a number of keys it cannot read, typing nothing" in
    List("many", "0", "-3").foreach { value =>
      val typed = Ref.unsafe[IO, String]("")
      val result = StartupProbe
        .practice(char => typed.update(_ + char), Map(StartupProbe.PracticeProperty -> value), pace = 0.millis)
        .attempt
        .unsafeRunSync()

      result.left.map(_.getMessage).left.getOrElse("") should include(value)
      typed.get.unsafeRunSync() shouldBe ""
    }

  private def waitedBeforeTyping(properties: Map[String, String]): FiniteDuration =
    StartupProbe.beforeFirstKey(properties, warmUp = 300.millis).timed.map(_._1).unsafeRunSync()

  "StartupProbe.beforeFirstKey" should "give the start-up warm-up its time when typing is to be practised" in {
    waitedBeforeTyping(Map(StartupProbe.PracticeProperty -> "500")) should be >= 300.millis
  }

  it should "not hold up the key of a probe that measures start-up" in {
    waitedBeforeTyping(Map.empty) should be < 300.millis
  }

  "StartupProbe.startsOnStartPage" should "draw the start page before the document of a launch that practises typing" in {
    val practising = Map(StartupProbe.PracticeProperty -> "500")

    StartupProbe.startsOnStartPage(LaunchOptions(startupProbe = true), practising) shouldBe true
    StartupProbe.startsOnStartPage(LaunchOptions(startupProbe = true), Map.empty) shouldBe false
    StartupProbe.startsOnStartPage(LaunchOptions(), practising) shouldBe false
  }

  "StartupProbe" should "use marker lines that differ from the smoke test's, so each is found on its own" in {
    val lines =
      Set(StartupProbe.interactiveLine, StartupProbe.timedOutLine, StartupProbe.failedLine, SmokeTest.readyLine)
    lines.size shouldBe 4
  }

  "StartupProbe.refusal" should "let the probe run in safe mode, whatever the home is" in {
    val options = LaunchOptions(startupProbe = true, safeMode = true)

    StartupProbe.refusal(options, TestTemp.directory("probe-real-home")) shouldBe None
  }

  it should "refuse the probe outside safe mode when the home carries no marker, as a real home does not" in {
    val options = LaunchOptions(startupProbe = true)

    val refusal = StartupProbe.refusal(options, TestTemp.directory("probe-real-home"))

    refusal.exists(_.contains("--safe-mode")) shouldBe true
    refusal.exists(_.contains(StartupProbe.IsolatedHomeMarker)) shouldBe true
  }

  it should "let the probe run outside safe mode in a home the harness marked as its own" in {
    val home = TestTemp.directory("probe-marked-home")
    Files.writeString(home.resolve(StartupProbe.IsolatedHomeMarker), "")

    StartupProbe.refusal(LaunchOptions(startupProbe = true), home) shouldBe None
  }

  it should "not accept a directory in place of the marker file" in {
    val home = TestTemp.directory("probe-marker-dir")
    Files.createDirectory(home.resolve(StartupProbe.IsolatedHomeMarker))

    StartupProbe.refusal(LaunchOptions(startupProbe = true), home).isDefined shouldBe true
  }

  it should "say nothing when the probe is not asked for" in {
    StartupProbe.refusal(LaunchOptions(), Path.of("/nonexistent/home")) shouldBe None
  }

  "StartupProbe.firstFrame" should "do nothing at the first frame of an ordinary launch" in {
    val console = Console()

    val (started, released) = (for
      quit    <- Deferred[IO, Unit]
      started <- Ref.of[IO, Int](0)
      _       <- StartupProbe.firstFrame(LaunchOptions(), quit, started.update(_ + 1), console.out)
      count   <- started.get
      freed   <- quit.tryGet
    yield (count, freed.isDefined)).unsafeRunSync()

    console.text shouldBe ""
    started shouldBe 0
    released shouldBe false
  }

  it should "print the ready line and release quit for a smoke test, without starting the probe" in {
    val console = Console()

    val (started, released) = (for
      quit    <- Deferred[IO, Unit]
      started <- Ref.of[IO, Int](0)
      _       <- StartupProbe.firstFrame(LaunchOptions(smokeTest = true), quit, started.update(_ + 1), console.out)
      count   <- started.get
      freed   <- quit.tryGet
    yield (count, freed.isDefined)).unsafeRunSync()

    console.text.trim shouldBe SmokeTest.readyLine
    started shouldBe 0
    released shouldBe true
  }

  it should "print the ready line and start the probe once, leaving quit to the probe" in {
    val console = Console()

    val (started, released) = (for
      quit    <- Deferred[IO, Unit]
      started <- Ref.of[IO, Int](0)
      _       <- StartupProbe.firstFrame(LaunchOptions(startupProbe = true), quit, started.update(_ + 1), console.out)
      _       <- IO.sleep(100.millis)
      count   <- started.get
      freed   <- quit.tryGet
    yield (count, freed.isDefined)).unsafeRunSync()

    console.text.trim shouldBe SmokeTest.readyLine
    started shouldBe 1
    released shouldBe false
  }
