package com.serenity.app

import java.io.{ByteArrayOutputStream, PrintStream}

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref}
import com.serenity.app.PixelClock.{Region, Screen}
import com.serenity.app.RendererChoice.{Candidate, Outcome}
import com.serenity.app.RendererWorkload.{Plan, Step}
import com.serenity.diagnostics.FrameTimings
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How a trial is set up from what the window host offers, whichever window system it is (#2660). */
class RendererTrialSetupSpec extends AnyFlatSpec with Matchers:

  private val plan = Plan(typedChars = 2, pageDowns = 1, fullRedraws = 1, typingPace = 10.millis, settle = 10.millis)

  final private class FakeHost(screen: Option[Screen], log: Ref[IO, List[String]]) extends TrialHost:

    val driver: RendererTrialWindow.Driver = new RendererTrialWindow.Driver:
      def typeCharacter(char: Char): IO[Unit] = IO.unit
      def pressPageDown: IO[Unit]             = IO.unit
      def toggleTheme: IO[Unit]               = IO.unit
      def dismissNotices: IO[Unit]            = log.update("dismiss" :: _)
      def resize: IO[Unit]                    = IO.unit
      def watchedFor(step: Step): IO[Region]  = IO.pure(Region(0, 0, 1, 1))

    def fitToScreen: IO[Unit]           = log.update("fit" :: _)
    def pixelScreen: Option[IO[Screen]] = screen.map(IO.pure)
    def scale: Double                   = 1.5
    def canvasPixels: IO[Long]          = IO.pure(2_000_000L)
    def renderApi: IO[Option[String]]   = IO.pure(Some("OPENGL"))
    def device: IO[Option[String]]      = IO.pure(Some("llvmpipe"))
    def windowHost: WindowHostChoice    = WindowHostChoice.Sdl3

  private val still: Screen = _ => IO.pure(Vector(0))

  private def setUp(
    trial: Option[TrialHost],
    clock: RendererTrialLaunch.ClockChoice = RendererTrialLaunch.ClockChoice.Best
  ): RendererTrialChild.Setup =
    RendererTrialLaunch
      .setup(Candidate.SkiaRaster, trial, "skia-raster", plan, 50.millis, FrameTimings(), clock)
      .unsafeRunSync()

  private def log: Ref[IO, List[String]] = Ref.unsafe(Nil)

  "A trial on a host that can read its screen" should "time by the pixel clock, with the host's facts" in {
    val ready = setUp(Some(FakeHost(Some(still), log)))
    ready.window shouldBe defined
    ready.inApp shouldBe defined
    ready.scale shouldBe 1.5
    ready.canvasPixels.unsafeRunSync() shouldBe 2_000_000L
    ready.renderApi.unsafeRunSync() shouldBe Some("OPENGL")
    ready.device.unsafeRunSync() shouldBe Some("llvmpipe")
  }

  it should "time by the in-app clock alone when asked to, so two window systems are timed alike" in {
    val ready = setUp(Some(FakeHost(Some(still), log)), RendererTrialLaunch.ClockChoice.InApp)
    ready.window shouldBe None
    ready.inApp shouldBe defined
  }

  "The clock a trial is asked for" should "be read from serenity.trial.clock, the best one by default" in {
    RendererTrialLaunch.ClockChoice.from(Map("serenity.trial.clock" -> "in-app")) shouldBe
      Right(RendererTrialLaunch.ClockChoice.InApp)
    RendererTrialLaunch.ClockChoice.from(Map.empty) shouldBe Right(RendererTrialLaunch.ClockChoice.Best)
    RendererTrialLaunch.ClockChoice.from(Map("serenity.trial.clock" -> "sundial")).isLeft shouldBe true
  }

  "A trial on a host that cannot read its screen" should "time by the in-app clock alone" in {
    val ready = setUp(Some(FakeHost(None, log)))
    ready.window shouldBe None
    ready.inApp shouldBe defined
    ready.windowHost shouldBe WindowHostChoice.Sdl3
  }

  it should "still clear the start-up notice and fit the window to the screen first" in {
    val seen  = log
    val ready = setUp(Some(FakeHost(None, seen)))
    ready.prepare.unsafeRunSync()
    seen.get.unsafeRunSync().reverse shouldBe List("dismiss", "fit")
  }

  "A trial on a host that offers none" should "be a failed trial that says so" in {
    val text = Deferred[IO, Unit]
      .flatMap { quit =>
        val bytes = new ByteArrayOutputStream()
        RendererTrialChild
          .run(setUp(None), quit, new PrintStream(bytes, true, "UTF-8"))
          .map(_ => bytes.toString("UTF-8"))
      }
      .unsafeRunSync()
    val line = text.linesIterator.find(_.startsWith(RendererTrial.Marker)).getOrElse(fail("no trial line"))
    RendererTrial.read(line).map(_.outcome) should matchPattern {
      case Some(Outcome.Failed(reason)) if reason.contains("cannot run a trial") =>
    }
  }
