package com.serenity.app

import scala.concurrent.duration.*

import cats.Monad
import cats.effect.IO
import cats.syntax.all.*
import com.serenity.app.RendererChoice.{BurstStats, Outcome, Workload}

/** What one renderer trial does to the window, and what it keeps from it (#2618).
  *
  * The script is pure data. The window that performs a step, and the clock that times it, sit behind [[Window]]: the
  * runner only paces the steps and sorts the answers by kind. A step the window could not time before its deadline
  * answers `None`; it is counted and left out of every median.
  */
object RendererWorkload:

  enum Redraw:
    case Resize
    case ThemeToggle

  enum Step:
    case Type(char: Char)
    case PageDown
    case FullRedraw(how: Redraw)

    def kind: Kind = this match
      case _: Type       => Kind.Typing
      case PageDown      => Kind.PageDown
      case _: FullRedraw => Kind.FullRedraw

  enum Kind:
    case Typing
    case PageDown
    case FullRedraw

  /** `typingPace` separates keystrokes; `settle` is the wait after every other step, so a page or a redraw is never
    * still painting when the next one starts. When none of the first `unreadableAfter` keystrokes shows, the screen is
    * taken to be unreadable and the run stops there: every later step would wait out its own timeout for nothing.
    */
  final case class Plan(
      typedChars: Int,
      pageDowns: Int,
      fullRedraws: Int,
      typingPace: FiniteDuration,
      settle: FiniteDuration,
      unreadableAfter: Int = 5,
      resize: Boolean = true,
      bursts: Option[BurstPlan] = None
  )

  /** `count` bursts of `keys` keystrokes, `spacing` apart, each sent without waiting for any of them to paint: what a
    * burst of typing does to the queue between a key's arrival and its frame.
    */
  final case class BurstPlan(count: Int, keys: Int = 30, spacing: FiniteDuration = 5.millis)

  /** One burst: its last key's key-to-screen time, its slowest key's, and the time from sending the first key to the
    * last key's paint.
    */
  final case class BurstAnswer(lastKeyMs: Double, worstKeyMs: Double, drainMs: Double)

  /** Sends a burst and answers it, or `None` if not every key had painted by its deadline. */
  trait BurstWindow:
    def burst(keys: String, spacing: FiniteDuration): IO[Option[BurstAnswer]]

  object Plan:
    /** 150 characters give a typing p95 of more than three samples; 20 pages and 10 redraws are enough for a median. */
    val standard: Plan = Plan(150, 20, 10, typingPace = 90.millis, settle = 400.millis)

  /** Performs one step and answers how long the screen took to show it, in milliseconds, or `None` on a timeout. */
  trait Window:
    def perform(step: Step): IO[Option[Double]]

  final case class Samples(latenciesMs: Vector[Double], timedOut: Int)

  final case class Result(
      typing: Samples,
      pageDown: Samples,
      fullRedraw: Samples,
      unreadableScreen: Boolean = false,
      documentStoppedAfter: Option[Int] = None
  )

  private val prose = "thequickbrownfoxjumpsoverthelazydog"

  def script(plan: Plan): Vector[Step] =
    Vector.tabulate(plan.typedChars)(index => Step.Type(prose(index % prose.length))) ++
      Vector.fill(plan.pageDowns)(Step.PageDown) ++
      Vector.tabulate(plan.fullRedraws)(index =>
        Step.FullRedraw(if plan.resize && index % 2 == 0 then Redraw.Resize else Redraw.ThemeToggle)
      )

  private val ProgressEvery = 30

  /** Runs the script, saying through `progress` how far it has got every [[ProgressEvery]] steps.
    *
    * `caretLine` is where the window last painted the caret, or `None` where it cannot say. A page-down that leaves it
    * where it was has reached the end of the document, and every later one would time out for the same reason, so the
    * run stops there (#3044).
    */
  def run(
    plan: Plan,
    window: Window,
    progress: String => IO[Unit] = _ => IO.unit,
    caretLine: IO[Option[Int]] = IO.pure(None)
  ): IO[Result] =
    val steps = script(plan)
    Monad[IO].tailRecM(Vector.empty[(Step, Option[Double])]) { answers =>
      steps.lift(answers.size) match
        case None => IO.pure(Right(result(answers, unreadable = false)))
        case Some(step) =>
          performed(step, window, caretLine).flatMap { (answer, moved) =>
            val done = answers :+ (step -> answer)
            if noKeystrokeShowed(plan, done) then IO.pure(Right(result(done, unreadable = true)))
            else if !moved then
              IO.pure(Right(result(done, unreadable = false).copy(documentStoppedAfter = Some(pagesDown(done) - 1))))
            else reportProgress(done, steps.size, progress) *> IO.sleep(wait(plan, step)).as(Left(done))
          }
    }

  /** The step's answer, and whether it moved the document: only a page-down can fail to, and only where the caret can
    * be read.
    */
  private def performed(step: Step, window: Window, caretLine: IO[Option[Int]]): IO[(Option[Double], Boolean)] =
    step match
      case Step.PageDown =>
        for
          before <- caretLine
          answer <- window.perform(step)
          after  <- caretLine
        yield (answer, before.isEmpty || before != after)
      case _ => window.perform(step).map(_ -> true)

  private def pagesDown(answers: Vector[(Step, Option[Double])]): Int = answers.count(_._1 == Step.PageDown)

  private def noKeystrokeShowed(plan: Plan, answers: Vector[(Step, Option[Double])]): Boolean =
    plan.unreadableAfter > 0 && answers.size == plan.unreadableAfter &&
      answers.forall((step, answer) => step.kind == Kind.Typing && answer.isEmpty)

  private def reportProgress(
    answers: Vector[(Step, Option[Double])],
    total: Int,
    progress: String => IO[Unit]
  ): IO[Unit] =
    IO.whenA(answers.size % ProgressEvery == 0)(
      progress(s"[TRIAL] step ${answers.size} of $total, ${answers.count(_._2.isEmpty)} timed out")
    )

  private def result(answers: Vector[(Step, Option[Double])], unreadable: Boolean): Result =
    def samples(kind: Kind): Samples =
      val ofKind = answers.filter((step, _) => step.kind == kind).map(_._2)
      Samples(ofKind.flatten, ofKind.count(_.isEmpty))
    Result(
      typing = samples(Kind.Typing),
      pageDown = samples(Kind.PageDown),
      fullRedraw = samples(Kind.FullRedraw),
      unreadableScreen = unreadable
    )

  /** Sends the bursts one after another, `pause` apart, so one has drained before the next begins. */
  def runBursts(plan: BurstPlan, window: BurstWindow, pause: FiniteDuration): IO[Vector[Option[BurstAnswer]]] =
    Vector
      .tabulate(plan.count)(index => Vector.tabulate(plan.keys)(key => prose((index + key) % prose.length)).mkString)
      .traverse(keys => window.burst(keys, plan.spacing) <* IO.sleep(pause))

  /** The bursts' figures, or `None` when every one of them timed out. */
  def burstStats(plan: BurstPlan, answers: Vector[Option[BurstAnswer]]): Option[BurstStats] =
    val answered = answers.flatten.toList
    Option.when(answered.nonEmpty)(
      BurstStats(
        bursts = answers.size,
        keys = plan.keys,
        spacingMs = plan.spacing.toNanos / 1_000_000.0,
        lastKeyP50Ms = RendererChoice.median(answered.map(_.lastKeyMs)),
        lastKeyP95Ms = RendererChoice.percentile(answered.map(_.lastKeyMs), 95),
        worstKeyP50Ms = RendererChoice.median(answered.map(_.worstKeyMs)),
        drainP50Ms = RendererChoice.median(answered.map(_.drainMs)),
        drainP95Ms = RendererChoice.percentile(answered.map(_.drainMs), 95),
        timedOut = answers.count(_.isEmpty)
      )
    )

  private def wait(plan: Plan, step: Step): FiniteDuration = step match
    case _: Step.Type => plan.typingPace
    case _            => plan.settle

  def outcome(
    result: Result,
    scale: Double,
    clockResolutionMs: Double,
    clock: RendererChoice.Clock = RendererChoice.Clock.Pixel,
    canvasPixels: Long = 0L
  ): Outcome =
    if result.unreadableScreen then
      Outcome.Failed(
        s"the screen showed no change after ${result.typing.timedOut} typed characters: it cannot be read from here"
      )
    else
      result.documentStoppedAfter.fold(measured(result, scale, clockResolutionMs, clock, canvasPixels))(pages =>
        Outcome.Failed(
          s"page-down stopped moving the caret after $pages ${if pages == 1 then "page" else "pages"}: the document is too short to measure scrolling. " +
            "Open a longer one, or leave out --open to scroll a generated one"
        )
      )

  private def measured(
    result: Result,
    scale: Double,
    clockResolutionMs: Double,
    clock: RendererChoice.Clock,
    canvasPixels: Long
  ): Outcome =
    val unanswered = List("typing" -> result.typing, "page-down" -> result.pageDown, "full-redraw" -> result.fullRedraw)
      .filter((_, samples) => samples.latenciesMs.isEmpty)
    if unanswered.nonEmpty then
      Outcome.Failed(
        unanswered
          .map((name, samples) => s"every $name sample timed out (${samples.timedOut})")
          .mkString("; ")
      )
    else
      Outcome.Measured(
        Workload(
          typingP50Ms = RendererChoice.median(result.typing.latenciesMs.toList),
          typingP95Ms = RendererChoice.percentile(result.typing.latenciesMs.toList, 95),
          scale = scale,
          clockResolutionMs = clockResolutionMs,
          clock = clock,
          canvasPixels = canvasPixels,
          fullWindowMs = Map(
            "page-down"   -> RendererChoice.median(result.pageDown.latenciesMs.toList),
            "full-redraw" -> RendererChoice.median(result.fullRedraw.latenciesMs.toList)
          )
        )
      )
