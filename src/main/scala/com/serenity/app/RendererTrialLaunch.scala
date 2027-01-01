package com.serenity.app

import java.io.PrintStream

import scala.concurrent.duration.*

import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import com.serenity.app.RendererChoice.Candidate
import com.serenity.app.RendererTrialChild.Setup
import com.serenity.app.RendererWorkload.{Plan, Step, Window}
import com.serenity.diagnostics.FrameTimings
import com.serenity.ui.host.WindowHost
import org.typelevel.log4cats.slf4j.Slf4jLogger

/** What `--renderer-trial=<mode>` does at the first painted frame (#2618): after a short warm-up it runs the trial in
  * the background, as `--startup-probe` runs its probe, and `quit` is released when it has printed its line.
  */
object RendererTrialLaunch:

  /** A step that has not shown by now never will: long enough for a slow frame, short enough for a run of them. */
  val StepTimeout: FiniteDuration = 2.seconds

  val WarmUp: FiniteDuration = 2.seconds

  /** Sixty bursts give a 95th percentile of three samples, in about forty seconds after the workload. */
  val StandardBursts: Int = 60

  private val BurstProperty = "serenity.trial.burst"

  /** The bursts `-Dserenity.trial.burst=<keys>` asks for: none without it, [[StandardBursts]] bursts of that many keys
    * with it, and a reason for a value that is not a whole number of at least two.
    */
  def burstsFrom(properties: Map[String, String]): Either[String, Option[RendererWorkload.BurstPlan]] =
    properties.get(BurstProperty).traverse { value =>
      value.trim.toIntOption
        .filter(_ >= 2)
        .map(keys => RendererWorkload.BurstPlan(count = StandardBursts, keys = keys))
        .toRight(s"-D$BurstProperty=$value: give the keys in a burst, a whole number of at least two")
    }

  private val ResolutionSamples = 50

  /** The start-up's safe-mode notice closes with a short animation, and a window sized up is laid out again: the trial
    * waits until what it will watch has stayed the same for this long, looking at it this often, for at most the cap.
    */
  private val QuietFor  = 300.millis
  private val QuietPoll = 50.millis
  private val QuietCap  = 5.seconds

  /** What sizing a window up to the screen may take, beyond the step timeout, before the trial gives up on it. */
  private val FitAllowance = 5.seconds

  /** Waits for the regions the workload watches first to stop changing, so nothing but the trial's own steps does it.
    */
  private def quietScreen(driver: RendererTrialWindow.Driver, screen: IO[PixelClock.Screen]): IO[Unit] =
    for
      grabbing <- screen
      regions  <- List(Step.Type('a'), Step.PageDown).traverse(driver.watchedFor)
      _        <- PixelClock.quiet(grabbing, regions, QuietFor, QuietPoll, QuietCap)
    yield ()

  def firstFrame(
    options: LaunchOptions,
    host: WindowHost,
    backendKey: String,
    quit: Deferred[IO, Unit],
    out: PrintStream = System.out,
    plan: Plan = Plan.standard,
    properties: Map[String, String] = sys.props.toMap,
    stepTimeout: FiniteDuration = StepTimeout,
    warmUp: FiniteDuration = WarmUp,
    frameTimings: FrameTimings = FrameTimings(),
    prepareWithin: TimeoutPolicy = TimeoutPolicy.wallClock
  ): IO[Unit] =
    options.rendererTrial.fold(IO.unit)(candidate =>
      (IO.sleep(warmUp) *> burstsFrom(properties)
        .fold(
          refused(candidate, backendKey, plan, _),
          bursts =>
            setup(
              candidate,
              host.trial,
              backendKey,
              plan.copy(bursts = bursts),
              stepTimeout,
              frameTimings,
              prepareWithin
            )
        )
        .flatMap(
          RendererTrialChild.run(_, quit, out)
        )).start.void
    )

  /** The trial for what `trial` offers: timed on the screen where the host can read it, else by the app's own stamps; a
    * host that offers no trial gets a failed one that says so.
    */
  private[app] def setup(
    candidate: Candidate,
    trial: Option[TrialHost],
    backendKey: String,
    plan: Plan,
    stepTimeout: FiniteDuration,
    frameTimings: FrameTimings,
    prepareWithin: TimeoutPolicy = TimeoutPolicy.wallClock
  ): IO[Setup] =
    trial match
      case Some(host) =>
        (Slf4jLogger.create[IO], host.pixelScreen.traverse(_.memoize)).tupled.map { (logger, screen) =>
          val driver = host.driver
          val window = screen.map { grabbing =>
            val timed: Window =
              step => grabbing.flatMap(grabbed => RendererTrialWindow(driver, grabbed, stepTimeout).perform(step))
            timed
          }
          Setup(
            candidate = candidate,
            plan = plan,
            window = window,
            clockResolutionMs = screen.fold(IO.pure(0.0)) { grabbing =>
              for
                grabbed  <- grabbing
                region   <- driver.watchedFor(Step.Type('a'))
                quickest <- PixelClock.resolution(grabbed, region, ResolutionSamples)
              yield quickest
            },
            scale = host.scale,
            canvasPixels = host.canvasPixels,
            caretLine = driver.caretLine,
            backendKey = backendKey,
            renderApi = host.renderApi,
            device = host.device,
            timeout = RendererTrialChild.Timeout,
            prepare = driver.dismissNotices *> host.fitToScreen *> screen.traverse_(quietScreen(driver, _)),
            prepareTimeout = stepTimeout + QuietCap + FitAllowance,
            prepareWithin = prepareWithin,
            progress = line => logger.info(line),
            inApp = Some(
              IO { frameTimings.keyLatency.setEnabled(true); frameTimings.setEnabled(true) }
                .as(InAppTrialWindow(driver, frameTimings, stepTimeout))
            ),
            inAppBursts = plan.bursts.map(bursts =>
              IO { frameTimings.keyLatency.setEnabled(true); frameTimings.setEnabled(true) }
                .as(InAppTrialWindow.bursts(driver, frameTimings, stepTimeout + bursts.spacing * bursts.keys.toLong))
            )
          )
        }
      case None => refused(candidate, backendKey, plan, "this window host cannot run a trial")

  /** A trial that fails at once with `reason`, which its line then reports. */
  private def refused(candidate: Candidate, backendKey: String, plan: Plan, reason: String): IO[Setup] =
    val refusal = new UnsupportedOperationException(reason)
    IO.pure(
      Setup(
        candidate,
        plan,
        Some(_ => IO.raiseError(refusal)),
        IO.raiseError(refusal),
        1.0,
        backendKey,
        IO.pure(None),
        RendererTrialChild.Timeout
      )
    )
