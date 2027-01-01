package com.serenity.app

import java.io.PrintStream

import scala.concurrent.duration.*

import cats.effect.{Deferred, IO}
import com.serenity.app.RendererChoice.{Candidate, Clock, Outcome}
import com.serenity.app.RendererWorkload.{BurstWindow, Plan, Result, Window}

/** What a `--renderer-trial=<mode>` child does (#2618): run the workload in its window, print one `RENDERER_TRIAL` line
  * with what it measured, and quit. Whatever goes wrong, it prints a line saying so: a child that printed nothing would
  * give the coordinator a failure with no reason.
  */
object RendererTrialChild:

  /** What the child needs, apart from the window it already has: how to time a step, and the facts the line reports. */
  final case class Setup(
      candidate: Candidate,
      plan: Plan,
      window: Option[Window],
      clockResolutionMs: IO[Double],
      scale: Double,
      backendKey: String,
      renderApi: IO[Option[String]],
      timeout: FiniteDuration,
      prepare: IO[Unit] = IO.unit,
      prepareTimeout: FiniteDuration = 10.seconds,
      prepareWithin: TimeoutPolicy = TimeoutPolicy.wallClock,
      progress: String => IO[Unit] = _ => IO.unit,
      inApp: Option[IO[Window]] = None,
      inAppBursts: Option[IO[BurstWindow]] = None,
      device: IO[Option[String]] = IO.pure(None),
      windowHost: WindowHostChoice = WindowHostChoice.Swing,
      canvasPixels: IO[Long] = IO.pure(0L),
      caretLine: IO[Option[Int]] = IO.pure(None)
  )

  /** A ceiling above the workload's two minutes or so, so a hung window cannot hang the coordinator. */
  val Timeout: FiniteDuration = 5.minutes

  /** The trial types into the window, so it must never run against someone's real session: only in safe mode, which
    * keeps its session in a scratch folder and changes nothing on disk.
    */
  def refusal(options: LaunchOptions): Option[String] =
    Option.when(options.rendererTrial.isDefined && !options.safeMode)(
      "--renderer-trial types into the editor, so it needs --safe-mode. Not starting."
    )

  private def backendFor(candidate: Candidate): RenderBackend = candidate match
    case Candidate.LayerImage | Candidate.LayerPicture => RenderBackend.Skia
    case Candidate.SkiaRaster                          => RenderBackend.SkiaRaster

  private def pixelOutcome(setup: Setup, result: Result, resolution: Double, pixels: Long): Outcome =
    RendererWorkload.outcome(result, setup.scale, resolution, canvasPixels = pixels)

  /** When the screen cannot be read, measures again by the app's own stamps if the window can, leaving the resize out.
    */
  private def inApp(setup: Setup, unread: Result, pixels: Long): IO[Outcome] =
    setup.inApp.fold(IO.pure(RendererWorkload.outcome(unread, setup.scale, 0.0, canvasPixels = pixels)))(
      byStamps(setup, _, pixels)
    )

  private def byStamps(setup: Setup, start: IO[Window], pixels: Long): IO[Outcome] =
    for
      window <- start
      result <- RendererWorkload.run(setup.plan.copy(resize = false), window, setup.progress, setup.caretLine)
    yield
      if result.unreadableScreen then
        Outcome.Failed("the screen cannot be read from here, and the in-app clock saw no keystroke painted either")
      else RendererWorkload.outcome(result, setup.scale, 0.0, Clock.InApp, pixels)

  private def prepared(setup: Setup): IO[Unit] =
    setup.prepareWithin.within(
      setup.prepare,
      setup.prepareTimeout,
      IO.raiseError(
        new IllegalStateException(s"the window took no start-up input within ${setup.prepareTimeout.toSeconds} s")
      )
    )

  /** Times the workload by the pixel clock, and again by the in-app clock if the screen turns out to be unreadable. */
  private def onScreen(setup: Setup, window: Window, pixels: Long): IO[Outcome] =
    for
      resolution <- setup.clockResolutionMs
      result     <- RendererWorkload.run(setup.plan, window, setup.progress, setup.caretLine)
      outcome <-
        if result.unreadableScreen then inApp(setup, result, pixels)
        else IO.pure(pixelOutcome(setup, result, resolution, pixels))
    yield outcome

  private def withoutScreen(setup: Setup, pixels: Long): IO[Outcome] =
    setup.inApp.fold(
      IO.pure(Outcome.Failed("this window can be timed by neither the screen nor the app's own stamps"))
    )(byStamps(setup, _, pixels))

  /** Sends the bursts the plan asks for once the workload has measured, timed by the app's own stamps whichever clock
    * timed the workload: the screen cannot say which of thirty keys a change belongs to.
    */
  private def withBursts(setup: Setup, timed: Outcome): IO[Outcome] =
    (timed, setup.plan.bursts) match
      case (Outcome.Measured(workload), Some(bursts)) =>
        setup.inAppBursts.fold(
          IO.pure(Outcome.Failed("bursts were asked for, but this window cannot time them by its own stamps"))
        )(start =>
          for
            window  <- start
            answers <- RendererWorkload.runBursts(bursts, window, setup.plan.settle)
          yield RendererWorkload
            .burstStats(bursts, answers)
            .fold(Outcome.Failed(s"every burst timed out (${answers.size})"))(stats =>
              Outcome.Measured(workload.copy(burst = Some(stats)))
            )
        )
      case _ => IO.pure(timed)

  def run(setup: Setup, quit: Deferred[IO, Unit], out: PrintStream): IO[Unit] =
    val measured: IO[Outcome] =
      for
        _       <- prepared(setup)
        pixels  <- setup.canvasPixels.handleError(_ => 0L)
        timed   <- setup.window.fold(withoutScreen(setup, pixels))(onScreen(setup, _, pixels))
        outcome <- withBursts(setup, timed)
      yield outcome
    val guarded: IO[Outcome] =
      measured
        .timeoutTo(setup.timeout, IO.pure(Outcome.Failed(s"the trial timed out after ${setup.timeout.toSeconds} s")))
        .handleError(error => Outcome.Failed(s"the trial failed: ${error.getMessage}"))
    for
      outcome <- guarded
      api     <- setup.renderApi.handleError(_ => None)
      device  <- setup.device.handleError(_ => None)
      report = RenderBackend.values.find(_.configKey == setup.backendKey) match
        case _ if setup.windowHost == WindowHostChoice.Sdl3 =>
          RendererTrial.Report(setup.candidate, RendererTrial.DrawnBy.Sdl3, api, outcome, device)
        case Some(backend) =>
          RendererTrial.Report(setup.candidate, RendererTrial.DrawnBy.Swing(backend), api, outcome, device)
        case None =>
          RendererTrial.Report(
            setup.candidate,
            RendererTrial.DrawnBy.Swing(backendFor(setup.candidate)),
            api,
            Outcome.Failed(s"the window reported a backend this build does not know: ${setup.backendKey}"),
            device
          )
      _ <- IO { out.println(RendererTrial.line(report)); out.flush() }
      _ <- quit.complete(()).void
    yield ()
