package com.serenity.app

import java.io.{ByteArrayOutputStream, PrintStream}
import java.util.concurrent.atomic.AtomicLong

import scala.concurrent.duration.*

import cats.effect.{Deferred, IO}
import com.serenity.app.RendererChoice.{Candidate, Outcome, Workload}
import com.serenity.app.RendererTrialChild.Setup
import com.serenity.app.RendererWorkload.{BurstAnswer, BurstPlan, BurstWindow, Plan, Step, Window}
import com.serenity.testkit.HangBound
import com.serenity.testkit.VirtualTime.runVirtual
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RendererTrialChildSpec extends AnyFlatSpec with Matchers:

  private val plan = Plan(typedChars = 4, pageDowns = 2, fullRedraws = 2, typingPace = 10.millis, settle = 10.millis)

  private def options(args: String*): LaunchOptions =
    LaunchOptions.parse(args.toList).fold(help => fail(help.toString), identity)

  "RendererTrialChild.refusal" should "refuse a trial outside safe mode, because it types into the window" in {
    RendererTrialChild.refusal(options("--renderer-trial=layer+image")) match
      case Some(text) => text should (include("--renderer-trial") and include("--safe-mode"))
      case None       => fail("a trial outside safe mode must be refused")
  }

  it should "allow a trial in safe mode, and any launch that is not a trial" in {
    RendererTrialChild.refusal(options("--renderer-trial=skia-raster", "--safe-mode")) shouldBe None
    RendererTrialChild.refusal(options("notes.md")) shouldBe None
  }

  private def output(run: PrintStream => IO[Unit]): String =
    val bytes = new ByteArrayOutputStream()
    val out   = new PrintStream(bytes, true, "UTF-8")
    runVirtual(run(out))
    bytes.toString("UTF-8")

  private def setup(
    window: Window,
    resolution: IO[Double] = IO.pure(1.5),
    backend: String = "skia",
    prepare: IO[Unit] = IO.unit,
    inApp: Option[Window] = None,
    workload: Plan = plan,
    device: Option[String] = None,
    canvasPixels: Long = 0L
  ): Setup =
    Setup(
      candidate = Candidate.LayerImage,
      plan = workload,
      window = Some(window),
      clockResolutionMs = resolution,
      scale = 2.0,
      backendKey = backend,
      renderApi = IO.pure(Some("OPENGL")),
      timeout = 5.minutes,
      prepare = prepare,
      prepareTimeout = 3.seconds,
      inApp = inApp.map(IO.pure),
      device = IO.pure(device),
      canvasPixels = IO.pure(canvasPixels)
    )

  private def lineOf(text: String): RendererTrial.Report =
    text.linesIterator.toList.filter(_.startsWith(RendererTrial.Marker)) match
      case line :: Nil => RendererTrial.read(line).getOrElse(fail(s"unreadable: $line"))
      case other       => fail(s"expected exactly one trial line, got $other")

  "RendererTrialChild.run" should "run the workload, print one trial line with what it measured, and quit" in {
    val printed = runVirtual {
      for
        quit <- Deferred[IO, Unit]
        text <- IO {
          val bytes = new ByteArrayOutputStream()
          bytes -> new PrintStream(bytes, true, "UTF-8")
        }
        _    <- RendererTrialChild.run(setup(_ => IO.pure(Some(12.0))), quit, text._2)
        done <- quit.tryGet
      yield (text._1.toString("UTF-8"), done)
    }
    val report = lineOf(printed._1)
    report.requested shouldBe Candidate.LayerImage
    report.drawnBy shouldBe RendererTrial.DrawnBy.Swing(RenderBackend.Skia)
    report.renderApi shouldBe Some("OPENGL")
    report.outcome shouldBe Outcome.Measured(
      Workload(
        typingP50Ms = 12.0,
        typingP95Ms = 12.0,
        scale = 2.0,
        clockResolutionMs = 1.5,
        fullWindowMs = Map("page-down" -> 12.0, "full-redraw" -> 12.0)
      )
    )
    printed._2 shouldBe Some(())
  }

  it should "send the bursts the plan asks for after the workload, by the app's own stamps, and report their figures" in {
    val bursts = BurstPlan(count = 3)
    val sent   = new java.util.concurrent.atomic.AtomicInteger(0)
    val window: BurstWindow = (keys, spacing) =>
      IO {
        val _ = sent.incrementAndGet()
        Some(BurstAnswer(lastKeyMs = 30.0, worstKeyMs = 45.0, drainMs = 200.0))
      }
    val ready = setup(_ => IO.pure(Some(12.0)), workload = plan.copy(bursts = Some(bursts)))
      .copy(inAppBursts = Some(IO.pure(window)))
    val report = lineOf(output(out => Deferred[IO, Unit].flatMap(RendererTrialChild.run(ready, _, out))))
    sent.get shouldBe 3
    report.outcome match
      case Outcome.Measured(workload) =>
        workload.burst.map(stat =>
          (stat.bursts, stat.keys, stat.lastKeyP50Ms, stat.worstKeyP50Ms, stat.drainP50Ms)
        ) shouldBe
          Some((3, 30, 30.0, 45.0, 200.0))
      case failed => fail(s"expected a measured run, got $failed")
  }

  it should "send no burst when the plan asks for none" in {
    val sent                = new java.util.concurrent.atomic.AtomicInteger(0)
    val window: BurstWindow = (_, _) => IO(sent.incrementAndGet()).as(None)
    val ready               = setup(_ => IO.pure(Some(12.0))).copy(inAppBursts = Some(IO.pure(window)))
    val report              = lineOf(output(out => Deferred[IO, Unit].flatMap(RendererTrialChild.run(ready, _, out))))
    sent.get shouldBe 0
    report.outcome match
      case Outcome.Measured(workload) => workload.burst shouldBe None
      case failed                     => fail(s"expected a measured run, got $failed")
  }

  it should "prepare the window before it runs the workload" in {
    val order = runVirtual {
      for
        seen <- cats.effect.Ref.of[IO, List[String]](Nil)
        quit <- Deferred[IO, Unit]
        ready = setup(_ => seen.update("step" :: _) *> IO.pure(Some(1.0))).copy(prepare = seen.update("prepare" :: _))
        _   <- RendererTrialChild.run(ready, quit, new PrintStream(new ByteArrayOutputStream()))
        log <- seen.get
      yield log.reverse
    }
    order.head shouldBe "prepare"
    order.count(_ == "prepare") shouldBe 1
  }

  it should "print a failed trial when the preparation fails, without running the workload" in {
    val text = output { out =>
      Deferred[IO, Unit].flatMap { quit =>
        val failing = setup(_ => IO.pure(Some(1.0)))
          .copy(prepare = IO.raiseError(new IllegalStateException("no notice to dismiss")))
        RendererTrialChild.run(failing, quit, out)
      }
    }
    lineOf(text).outcome should matchPattern {
      case Outcome.Failed(reason) if reason.contains("no notice to dismiss") =>
    }
  }

  // The start-up budget, kept in time the JVM was running: a stall on a loaded runner (3.7 s of time-to-safepoint,
  // #3378) must not fail a start-up that was within it, and a start-up that is really slow must still fail.
  private def preparedIn(startUp: FiniteDuration, stalled: Long): Outcome =
    val stalls = AtomicLong(0L)
    val text = output { out =>
      Deferred[IO, Unit].flatMap { quit =>
        val slow = setup(_ => IO.pure(Some(1.0))).copy(
          prepare = IO(stalls.set(stalled)) >> IO.sleep(startUp),
          prepareWithin = HangBound.policy(HangBound.PausedTime.larger(() => 0L, () => stalls.get), announce = _ => ())
        )
        RendererTrialChild.run(slow, quit, out)
      }
    }
    lineOf(text).outcome

  it should "take a stall during start-up off the start-up budget, not fail the trial for it" in {
    preparedIn(startUp = 4.seconds, stalled = 2000L) should matchPattern { case Outcome.Measured(_) => }
  }

  it should "still fail a start-up slower than its budget when nothing stalled" in {
    preparedIn(startUp = 4.seconds, stalled = 0L) should matchPattern {
      case Outcome.Failed(reason) if reason.contains("took no start-up input within 3 s") =>
    }
  }

  it should "print a failed trial with its reason when every sample of a kind timed out" in {
    val text =
      output(out => Deferred[IO, Unit].flatMap(quit => RendererTrialChild.run(setup(_ => IO.pure(None)), quit, out)))
    lineOf(text).outcome should matchPattern { case Outcome.Failed(reason) if reason.contains("typing") => }
  }

  it should "print a failed trial, not nothing, when the window or the clock throws, and still quit" in {
    val broken: Window = (_: Step) => IO.raiseError(new IllegalStateException("no display"))
    val result = runVirtual {
      for
        quit <- Deferred[IO, Unit]
        bytes = new ByteArrayOutputStream()
        out   = new PrintStream(bytes, true, "UTF-8")
        _    <- RendererTrialChild.run(setup(broken), quit, out)
        done <- quit.tryGet
      yield (bytes.toString("UTF-8"), done)
    }
    lineOf(result._1).outcome should matchPattern { case Outcome.Failed(reason) if reason.contains("no display") => }
    result._2 shouldBe Some(())
  }

  it should "fail the trial when it runs past its timeout, so a hung window cannot hang the coordinator" in {
    val hung: Window = (_: Step) => IO.never
    val result = runVirtual {
      for
        quit <- Deferred[IO, Unit]
        bytes = new ByteArrayOutputStream()
        out   = new PrintStream(bytes, true, "UTF-8")
        _    <- RendererTrialChild.run(setup(hung).copy(timeout = 1.minute), quit, out)
        done <- quit.tryGet
      yield (bytes.toString("UTF-8"), done)
    }
    lineOf(result._1).outcome should matchPattern { case Outcome.Failed(reason) if reason.contains("timed out") => }
    result._2 shouldBe Some(())
  }

  it should "say a trial in the SDL window was drawn there, whatever Swing renderer the launch chose" in {
    val sdl = setup(_ => IO.pure(Some(12.0)), backend = "skia-raster").copy(windowHost = WindowHostChoice.Sdl3)
    lineOf(printed(sdl)).drawnBy shouldBe RendererTrial.DrawnBy.Sdl3
  }

  it should "report a backend it does not know as a failed trial rather than guess" in {
    val text = output { out =>
      Deferred[IO, Unit].flatMap(quit =>
        RendererTrialChild.run(setup(_ => IO.pure(Some(1.0)), backend = "java2d"), quit, out)
      )
    }
    lineOf(text).outcome should matchPattern { case Outcome.Failed(reason) if reason.contains("java2d") => }
  }

  it should "fail the trial, saying so, when the start-up step never finishes, instead of waiting for the ceiling" in {
    val printed = runVirtual {
      for
        quit <- Deferred[IO, Unit]
        text <- IO {
          val bytes = new ByteArrayOutputStream()
          bytes -> new PrintStream(bytes, true, "UTF-8")
        }
        started <- IO.monotonic
        _       <- RendererTrialChild.run(setup(_ => IO.pure(Some(12.0)), prepare = IO.never), quit, text._2)
        ended   <- IO.monotonic
      yield (text._1.toString("UTF-8"), ended - started)
    }
    lineOf(printed._1).outcome should matchPattern {
      case Outcome.Failed(reason) if reason.contains("start-up") && reason.contains("3 s") =>
    }
    printed._2 shouldBe 3.seconds
  }

  private def printed(setup: Setup): String =
    runVirtual {
      for
        quit <- Deferred[IO, Unit]
        text <- IO {
          val bytes = new ByteArrayOutputStream()
          bytes -> new PrintStream(bytes, true, "UTF-8")
        }
        _ <- RendererTrialChild.run(setup, quit, text._2)
      yield text._1.toString("UTF-8")
    }

  it should "measure again by the in-app clock, without the resize, when the screen cannot be read, and say so" in {
    val steps         = new java.util.concurrent.ConcurrentLinkedQueue[Step]()
    val inApp: Window = step => IO(steps.add(step)).as(Some(9.0))
    val report = lineOf(printed(setup(_ => IO.pure(None), inApp = Some(inApp), workload = plan.copy(typedChars = 6))))
    report.outcome match
      case Outcome.Measured(workload) =>
        workload.clock shouldBe RendererChoice.Clock.InApp
        workload.typingP50Ms shouldBe 9.0
        workload.clockResolutionMs shouldBe 0.0
      case other => fail(s"expected an in-app measurement, got $other")
    steps.toArray.toList.collect { case Step.FullRedraw(how) => how } should
      contain only RendererWorkload.Redraw.ThemeToggle
  }

  it should "not use the in-app clock when the screen was read" in {
    val inApp: Window = _ => IO.raiseError(new IllegalStateException("the in-app clock must not run"))
    lineOf(
      printed(setup(_ => IO.pure(Some(12.0)), inApp = Some(inApp), workload = plan.copy(typedChars = 6)))
    ).outcome match
      case Outcome.Measured(workload) => workload.clock shouldBe RendererChoice.Clock.Pixel
      case other                      => fail(s"expected a pixel measurement, got $other")
  }

  it should "fail, saying neither clock saw a keystroke, when the in-app clock cannot see one either" in {
    lineOf(
      printed(setup(_ => IO.pure(None), inApp = Some(_ => IO.pure(None)), workload = plan.copy(typedChars = 6)))
    ).outcome match
      case Outcome.Failed(reason) => reason should (include("screen") and include("in-app"))
      case other                  => fail(s"expected a failure, got $other")
  }

  it should "time a window with no screen clock by the in-app clock alone, without the resize or the pixel clock" in {
    val steps         = new java.util.concurrent.ConcurrentLinkedQueue[Step]()
    val inApp: Window = step => IO(steps.add(step)).as(Some(7.0))
    val screenless = setup(
      _ => IO.raiseError(new IllegalStateException("there is no screen to read")),
      resolution = IO.raiseError(new IllegalStateException("there is no pixel clock to resolve")),
      inApp = Some(inApp),
      workload = plan.copy(typedChars = 6)
    ).copy(window = None)
    lineOf(printed(screenless)).outcome match
      case Outcome.Measured(workload) =>
        workload.clock shouldBe RendererChoice.Clock.InApp
        workload.typingP50Ms shouldBe 7.0
        workload.clockResolutionMs shouldBe 0.0
      case other => fail(s"expected an in-app measurement, got $other")
    steps.toArray.toList.collect { case Step.FullRedraw(how) => how } should
      contain only RendererWorkload.Redraw.ThemeToggle
  }

  it should "fail, saying so, when the window has neither a screen clock nor an in-app clock" in {
    lineOf(printed(setup(_ => IO.pure(Some(1.0))).copy(window = None))).outcome should matchPattern {
      case Outcome.Failed(reason) if reason.contains("neither") =>
    }
  }

  it should "keep the screen's failure when there is no in-app clock to fall back to" in {
    lineOf(printed(setup(_ => IO.pure(None), workload = plan.copy(typedChars = 6)))).outcome should matchPattern {
      case Outcome.Failed(reason) if reason.contains("cannot be read from here") =>
    }
  }

  it should "print the adapter the window ran on" in {
    lineOf(printed(setup(_ => IO.pure(Some(12.0)), device = Some("llvmpipe")))).device shouldBe Some("llvmpipe")
    lineOf(printed(setup(_ => IO.pure(Some(12.0))))).device shouldBe None
  }

  it should "report the pixels of the canvas it measured on, by either clock" in {
    def pixels(text: String): Long = lineOf(text).outcome match
      case Outcome.Measured(workload) => workload.canvasPixels
      case other                      => fail(s"expected a measurement, got $other")
    pixels(printed(setup(_ => IO.pure(Some(12.0)), canvasPixels = 2_722_440L))) shouldBe 2_722_440L
    pixels(
      printed(
        setup(
          _ => IO.pure(None),
          inApp = Some(_ => IO.pure(Some(9.0))),
          workload = plan.copy(typedChars = 6),
          canvasPixels = 6_000_000L
        )
      )
    ) shouldBe 6_000_000L
  }

  it should "fail a document page-down cannot move, by the pixel clock or the in-app one, without timing out (#3044)" in {
    val stuck = setup(_ => IO.pure(Some(4.0)), workload = plan.copy(typedChars = 6)).copy(caretLine = IO.pure(Some(9)))
    List(stuck, stuck.copy(window = None, inApp = Some(IO.pure(_ => IO.pure(Some(4.0)))))).foreach { trial =>
      lineOf(printed(trial)).outcome should matchPattern {
        case Outcome.Failed(reason) if reason.contains("too short") =>
      }
    }
  }
