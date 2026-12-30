package com.serenity.app

import scala.concurrent.duration.*

import cats.effect.*
import cats.syntax.apply.*
import cats.syntax.foldable.*
import cats.syntax.semigroup.*
import com.serenity.config.AppConfig
import com.serenity.diagnostics.{FramePhase, FramePhaseClock, FrameTimings, KeyLatencyTrace, LatencySplit, Trace}
import com.serenity.input.*
import com.serenity.keystroke.events.Event
import com.serenity.state.manager.*
import com.serenity.state.models.{AppState, Damage, MenuBarState}
import com.serenity.ui.color.RenderColor
import fs2.concurrent.SignallingRef
import fs2.{Chunk, Stream}
import org.typelevel.log4cats.Logger

/** The render loop internals `AppRuntime.run` drives: the idle phase (cursor-only ticks while nothing changed), the
  * fast phase (one full-content frame per burst of damage), and the diagnostics/supervision wrappers both share. Split
  * out of `AppRuntime.scala` (which stayed the orchestration entry point, buffer-load/quit wiring, and the background
  * loops) purely to keep both files under this repo's architecture-ratchet file-length limit -- no behavior changed by
  * this split.
  */
private[serenity] object AppRuntimeRenderLoops:

  /** Holds the caret solid until input has paused for `Frontend.BlinkPauseDelay`, blinks it at a constant rhythm until
    * the cursor blink timeout passes, then holds it solid and parks on `fastModeSignal` with no timer left to wake it
    * (#1883). The schedule hangs off `lastInput`, not off this phase's start, so damage that isn't input and restarts
    * the phase resumes the blink where it was. Without a recorded input the pause starts with the phase.
    */
  private[serenity] def idleRenderPhase(
    loadModel: IO[Model],
    fastModeSignal: SignallingRef[IO, Boolean],
    windowFocused: SignallingRef[IO, Boolean],
    pendingPaintDamage: Ref[IO, Damage],
    currentStateForDiagnostics: IO[Option[AppState]],
    checkResizeAndHandle: IO[Unit],
    cursorVisible: Ref[IO, Boolean],
    renderCursorOnly: AppRuntime.RenderFn,
    requestFastRender: IO[Unit],
    cursorIdleInterval: AppConfig => Option[FiniteDuration],
    renderCaches: com.serenity.state.manager.RenderCaches,
    lastInput: Ref[IO, Option[FiniteDuration]] = Ref.unsafe[IO, Option[FiniteDuration]](None)
  )(using Logger[IO]): Stream[IO, Unit] =
    def paint(tick: IdleTick): IO[Unit] = tick match
      case IdleTick.Blink(visible) =>
        runIdleRenderStep(
          currentStateForDiagnostics,
          loadModel,
          pendingPaintDamage,
          checkResizeAndHandle,
          cursorVisible,
          renderCursorOnly,
          requestFastRender,
          cursorIdleInterval,
          renderCaches,
          Some(visible)
        )
      case IdleTick.HoldSolid =>
        holdCaretSolid(
          currentStateForDiagnostics,
          loadModel,
          pendingPaintDamage,
          cursorVisible,
          renderCursorOnly,
          requestFastRender,
          renderCaches
        )

    def idle(ticks: BlinkTicks): IO[Unit] =
      ticks.next.flatMap {
        case Some((tick, later)) => paint(tick) >> idle(later)
        case None                => paint(IdleTick.HoldSolid) >> IO.never
      }

    // Every keystroke ends this phase, so the whole of it is raced against the signal once: interrupting a stream took
    // longer to wake the render loop.
    Stream.exec(
      fastModeSignal.get.ifM(
        IO.unit,
        IO.race(
          fastModeSignal.waitUntil(identity),
          blinkTicks(loadModel, windowFocused, cursorIdleInterval, lastInput).flatMap(idle)
        ).void
      )
    )

  private enum IdleTick:
    case Blink(visible: Boolean)
    case HoldSolid

  /** Waits for the next blink and gives it with those after it, or nothing once the caret has blinked its time. */
  final private case class BlinkTicks(next: IO[Option[(IdleTick, BlinkTicks)]])

  /** The blink ticks still to come, each carrying the visibility the schedule gives it. A tick that fell inside a fast
    * frame is emitted as soon as the phase resumes, and a new input or focus gain restarts the count.
    */
  private def blinkTicks(
    loadModel: IO[Model],
    windowFocused: SignallingRef[IO, Boolean],
    cursorIdleInterval: AppConfig => Option[FiniteDuration],
    lastInput: Ref[IO, Option[FiniteDuration]]
  ): IO[BlinkTicks] =
    IO.monotonic.map { phaseStart =>
      val inputAt = lastInput.get.map(_.getOrElse(phaseStart))

      def lastTickOf(seen: Option[(FiniteDuration, Long)], at: FiniteDuration): Long =
        seen.collect { case (seenAt, tick) if seenAt == at => tick }.getOrElse(0L)

      def nextBlink(seen: Option[(FiniteDuration, Long)]): IO[Option[(IdleTick, Option[(FiniteDuration, Long)])]] =
        for
          _ <- AppRuntime.awaitFocusedIdleTick(
            loadModel.map(_.app),
            windowFocused,
            cursorIdleInterval,
            interval =>
              (inputAt, IO.monotonic)
                .mapN((at, now) => CaretBlinkSchedule.waitUntilNextTick(at, now, interval, lastTickOf(seen, at)))
          )
          at     <- inputAt
          now    <- IO.monotonic
          config <- loadModel.map(_.app.persisted.config)
          next <- cursorIdleInterval(config) match
            case None => IO.pure(None)
            case Some(interval) =>
              val tick = CaretBlinkSchedule.ticksElapsed(at, now, interval)
              if tick <= lastTickOf(seen, at) then nextBlink(seen)
              else if AppRuntime.keepsBlinking(config, interval, tick) then
                IO.pure(Some(IdleTick.Blink(CaretBlinkSchedule.visibleAt(tick)) -> Some(at -> tick)))
              else IO.pure(None)
        yield next

      def from(seen: Option[(FiniteDuration, Long)]): BlinkTicks =
        BlinkTicks(nextBlink(seen).map(_.map((tick, now) => tick -> from(now))))
      from(None)
    }

  /** Paints the caret visible if the last blink left it hidden, so it stays solid while the phase waits. Like a blink
    * frame, it reads content damage without draining it.
    */
  private def holdCaretSolid(
    currentStateForDiagnostics: IO[Option[AppState]],
    loadModel: IO[Model],
    pendingPaintDamage: Ref[IO, Damage],
    cursorVisible: Ref[IO, Boolean],
    renderCursorOnly: AppRuntime.RenderFn,
    requestFastRender: IO[Unit],
    renderCaches: com.serenity.state.manager.RenderCaches
  )(using Logger[IO]): IO[Unit] =
    val paintVisibleCaret =
      for
        model       <- withRuntimeDiagnostics("render loop", "idle.state", currentStateForDiagnostics)(loadModel)
        paintDamage <- pendingPaintDamage.get
        _ <- withRuntimeDiagnostics("render loop", "idle.cursor-render", IO.pure(Some(model.app)))(
          renderCursorOnly(model.app, true, None, paintDamage, renderCaches)
        )
      yield ()
    cursorVisible.getAndSet(true).flatMap { wasVisible =>
      IO.unlessA(wasVisible)(paintVisibleCaret.handleErrorWith(recoverIdleCursorRenderFailure(_, requestFastRender)))
    }

  /** One event per batch, for callers holding events that are already translated. */
  private[serenity] def inputEventPhase(
    stateManager: StateEngine,
    inputRouter: InputRouter[IO, Event],
    systemClipboard: SystemClipboard[IO],
    checkResizeAndHandle: IO[Unit],
    cursorVisible: Ref[IO, Boolean],
    emitDamage: Damage => IO[Unit],
    translatorCache: Ref[IO, Option[FocusedTranslatorCacheEntry]] = Ref.unsafe[IO, Option[FocusedTranslatorCacheEntry]](
      None
    ),
    frameTimings: FrameTimings = FrameTimings()
  )(using balance: com.serenity.rope.Balance): Stream[IO, Event] => Stream[IO, Unit] =
    _.map(event => Chunk.singleton(PendingInput.Ready(event))).through(
      inputBatchPhase(
        InputBatchContext(
          stateManager,
          inputRouter,
          systemClipboard,
          checkResizeAndHandle,
          cursorVisible,
          emitDamage,
          translatorCache,
          frameTimings
        )
      )
    )

  /** What the input loop needs to apply a batch. `onUserInput` runs as a batch containing real input starts;
    * `markUserInput` restarts the caret's pause for every batch; `observeBatch` is told each dispatch's states either
    * side, since the commit observer never sees the commits inside a batch; `logEvent` sees every applied event with
    * the focus its dispatch left.
    */
  final private[serenity] case class InputBatchContext(
      stateManager: StateEngine,
      inputRouter: InputRouter[IO, Event],
      systemClipboard: SystemClipboard[IO],
      checkResizeAndHandle: IO[Unit],
      cursorVisible: Ref[IO, Boolean],
      emitDamage: Damage => IO[Unit],
      translatorCache: Ref[IO, Option[FocusedTranslatorCacheEntry]],
      frameTimings: FrameTimings,
      onUserInput: IO[Unit] = IO.unit,
      markUserInput: IO[Unit] = IO.unit,
      damagePublishedFor: AppState => IO[Unit] = _ => IO.unit,
      observeBatch: (AppState, AppState) => IO[Unit] = (_, _) => IO.unit,
      logEvent: (Event, com.serenity.state.models.Focus) => IO[Unit] = (_, _) => IO.unit,
      primarySelection: PrimarySelectionLink = PrimarySelectionLink.none
  )

  /** Applies each batch in as few dispatches as its clipboard events allow, and reports its damage once. */
  private[serenity] def inputBatchPhase(
    context: InputBatchContext
  )(using balance: com.serenity.rope.Balance): Stream[IO, Chunk[PendingInput]] => Stream[IO, Unit] =
    _.evalMap(batch => applyInputBatch(context, batch.toList)).drain

  private def applyInputBatch(context: InputBatchContext, inputs: List[PendingInput])(using
    com.serenity.rope.Balance
  ): IO[Unit] =
    for
      _           <- IO.whenA(inputs.exists(StartupWarmUp.pendingInputInterruptsWarmUp))(context.onUserInput)
      _           <- IO.whenA(inputs.exists(isPointerInput))(context.checkResizeAndHandle)
      _           <- context.markUserInput >> AppRuntime.resetCursorActivity(context.cursorVisible)
      config      <- context.stateManager.getCurrentState.map(_.persisted.config)
      translators <- cachedTranslators(config, context.translatorCache)
      steps = EventBatchSteps[PendingInput](
        decode = decodeInput(config, translators),
        isolate = ClipboardEventSync.touchesSystemClipboard,
        slice = AppRuntime.fastFrameInterval(config.surfaceConfig.renderFpsTarget) / 2,
        stages = applyStages(context.frameTimings)
      )
      _ <- dispatchInputs(context, steps, inputs)
      _ <- refreshFocusedInputTranslator(context.stateManager, context.inputRouter, context.translatorCache)
    yield ()

  /** The stages of applying a batch, timed into the frame timings: one sample per input or event. */
  private def applyStages(timings: FrameTimings): ApplyStages =
    def phase(stage: ApplyStage): FramePhase = stage match
      case ApplyStage.Decode      => FramePhase.ApplyDecode
      case ApplyStage.TypedStep   => FramePhase.ApplyTypedStep
      case ApplyStage.Event       => FramePhase.ApplyEvent
      case ApplyStage.Placement   => FramePhase.ApplyPlacement
      case ApplyStage.TypedCommit => FramePhase.ApplyTypedCommit
    new ApplyStages:
      def sync[A](stage: ApplyStage)(work: => A): A    = timings.timed(phase(stage))(work)
      def io[A](stage: ApplyStage)(work: IO[A]): IO[A] = timings.timedIO(phase(stage))(work)

  /** Each dispatch's damage is published as soon as it lands, so the oldest input of a long batch shows in the next
    * frame instead of waiting for the inputs queued behind it -- or for the follow-up work of the typed run that ends
    * the batch, which runs once the damage is out.
    */
  private def dispatchInputs(
    context: InputBatchContext,
    steps: EventBatchSteps[PendingInput],
    inputs: List[PendingInput]
  )(using com.serenity.rope.Balance): IO[Unit] =
    for
      _     <- IO(context.frameTimings.inputApplyStarted())
      batch <- context.stateManager.applyEventBatch(inputs, steps, published(context, inputs))
      _     <- batch.applied.traverse_(context.logEvent(_, batch.after.app.persisted.focus))
      _     <- context.observeBatch(batch.before.app, batch.after.app)
      _ <- ClipboardEventSync.exportIfCopied(
        batch.before.app,
        batch.after.app,
        context.systemClipboard,
        context.stateManager
      )
      _ <- context.primarySelection.offerChanged(batch.before.app, batch.after.app)
      _ <- batch.isolated.fold(IO.unit)(applyIsolated(context, steps, _))
      _ <- IO.whenA(batch.remaining.nonEmpty)(dispatchInputs(context, steps, batch.remaining))
    yield ()

  /** What a batch hands the frame as soon as it is applied, ahead of the follow-up work of its last typed run. */
  private def published(context: InputBatchContext, inputs: List[PendingInput])(
    batch: EventBatch[PendingInput]
  )(using com.serenity.rope.Balance): IO[Unit] =
    IO(context.frameTimings.inputApplyFinished()) >>
      IO(traceAppliedKeys(context.frameTimings.keyLatency, inputs, batch.remaining, batch.after.commits)) >>
      IO.whenA(batch.applied.nonEmpty)(
        context.frameTimings.timedIO(FramePhase.ApplyDamage)(
          context.emitDamage(DamageProducer.forTransition(batch.before.app, batch.after.app)) >>
            context.damagePublishedFor(batch.after.app)
        ) >> IO(context.frameTimings.keyLatency.damageEmitted())
      )

  /** Counts the isolated input as applied with its slice, as it leaves `remaining` there, so later keystrokes keep
    * their place in arrival order.
    */
  private def traceAppliedKeys(
    trace: KeyLatencyTrace,
    inputs: List[PendingInput],
    remaining: List[PendingInput],
    commit: Long
  ): Unit =
    if trace.isEnabled then
      trace.keysApplied(
        inputs.take(inputs.size - remaining.size).count {
          case PendingInput.Keystroke(_) => true
          case PendingInput.Ready(_)     => false
        },
        Some(commit)
      )

  private def applyIsolated(context: InputBatchContext, steps: EventBatchSteps[PendingInput], isolated: Event)(using
    com.serenity.rope.Balance
  ): IO[Unit] =
    ClipboardEventSync.withPrimarySelection(isolated, context.stateManager, context.primarySelection).flatMap { event =>
      ClipboardEventSync.beforeEvent(event, context.stateManager, context.systemClipboard) >>
        dispatchInputs(context, steps.copy(isolate = _ => false), List(PendingInput.Ready(event))) >>
        ClipboardEventSync.afterEvent(event, context.stateManager, context.systemClipboard)
    }

  private def isPointerInput(input: PendingInput): Boolean =
    input match
      case PendingInput.Ready(_: com.serenity.keystroke.events.MouseInputEvent) => true
      case _                                                                    => false

  /** A keystroke is translated against the state the events ahead of it in the batch left, exactly as the focused
    * translator would have been refreshed between them. Only a batch that changes the config itself pays for a fresh
    * translator set.
    */
  private def decodeInput(config: AppConfig, translators: FocusedInputTranslator.TranslatorSet)(
    state: AppState,
    input: PendingInput
  ): Event =
    input match
      case PendingInput.Ready(event) => event
      case PendingInput.Keystroke(info) =>
        val current =
          if state.persisted.config == config then translators
          else FocusedInputTranslator.TranslatorSet.forConfig(state.persisted.config)
        FocusedInputTranslator.forState(state, current).translate(info)

  /** Keyed on `AppConfig` identity (structural equality): the focused-translator set changes only when the config does,
    * far less often than every keystroke/mouse-move that flows through `refreshFocusedInputTranslator` (issue #1409).
    */
  private[serenity] type FocusedTranslatorCacheEntry = (AppConfig, FocusedInputTranslator.TranslatorSet)

  private def refreshFocusedInputTranslator(
    stateManager: StateReader,
    inputRouter: InputRouter[IO, Event],
    translatorCache: Ref[IO, Option[FocusedTranslatorCacheEntry]]
  ): IO[Unit] =
    stateManager.getCurrentState.flatMap { state =>
      cachedTranslators(state.persisted.config, translatorCache).flatMap(translators =>
        inputRouter.setActiveTranslator(FocusedInputTranslator.forState(state, translators)) >>
          inputRouter.setCursorPeekEnabled(state.persisted.config.surfaceConfig.commandRunnerCursorPeekEnabled) >>
          inputRouter.setSummonConfig(state.persisted.config.summon) >>
          inputRouter.setMenuBarKeysEnabled(
            state.runtime.menuBar.presence != MenuBarState.Presence.Absent
          )
      )
    }

  private def cachedTranslators(
    config: AppConfig,
    translatorCache: Ref[IO, Option[FocusedTranslatorCacheEntry]]
  ): IO[FocusedInputTranslator.TranslatorSet] =
    translatorCache.get.flatMap {
      case Some((cachedConfig, cachedTranslators)) if cachedConfig == config =>
        IO.pure(cachedTranslators)
      case _ =>
        val translators = FocusedInputTranslator.TranslatorSet.forConfig(config)
        translatorCache.set(Some(config -> translators)).as(translators)
    }

  /** One fast frame: waits out the frame deadline, paints the damage accumulated so far, and ends. It paints the caret
    * as `cursorVisible` has it: input sets it solid, and damage that isn't input leaves a blinking caret as it was. The
    * loop returns to idle afterwards unless more damage arrived while the frame was being painted, in which case fast
    * mode stays set and the next frame follows (one frame interval after this one started).
    */
  private[serenity] def fastRenderPhase(
    stateManager: StateReader,
    fastModeSignal: SignallingRef[IO, Boolean],
    pendingDamage: Ref[IO, Damage],
    pendingPaintDamage: Ref[IO, Damage],
    currentStateForDiagnostics: IO[Option[AppState]],
    checkResizeAndHandle: IO[Unit],
    renderFull: AppRuntime.RenderFn,
    renderCaches: com.serenity.state.manager.RenderCaches,
    sleep: FiniteDuration => IO[Unit] = IO.sleep,
    frameClock: IO[FiniteDuration] = IO.monotonic,
    lastFrameStart: Ref[IO, Option[FiniteDuration]] = Ref.unsafe[IO, Option[FiniteDuration]](None),
    frameTimings: FrameTimings = FrameTimings(),
    lastDrawnState: Ref[IO, Option[AppState]] = Ref.unsafe[IO, Option[AppState]](None),
    damagePublishedFor: Ref[IO, Option[AppState]] = Ref.unsafe[IO, Option[AppState]](None),
    transitionDamage: Option[(AppState, AppState) => Damage] = None,
    cursorVisible: IO[Boolean] = IO.pure(true)
  )(using logger: Logger[IO], balance: com.serenity.rope.Balance): Stream[IO, Unit] =
    val keyLatency = frameTimings.keyLatency
    Stream
      .eval(
        for
          _            <- IO(keyLatency.frameWoke())
          _            <- pendingDamage.set(Damage.Nothing)
          stateAtStart <- stateManager.getCurrentState
          interval = AppRuntime.fastFrameInterval(stateAtStart.persisted.config.surfaceConfig.renderFpsTarget)
          _ <- awaitFrameDeadline(interval, lastFrameStart, frameClock, sleep)
          _ <- IO(keyLatency.frameDeadlineReached())
          _ <- withRuntimeDiagnostics("render loop", "fast.resize", currentStateForDiagnostics)(checkResizeAndHandle)
          // Cleared before the read, never after: a key is applied and then its damage emitted, so damage emitted
          // before this clear is in the model read next, and damage emitted after it stays set and owes another frame.
          _ <- pendingDamage.set(Damage.Nothing)
          model <- withRuntimeDiagnostics("render loop", "fast.state", currentStateForDiagnostics)(
            stateManager.getModel
          )
          // The commit it read decides which keystrokes this frame shows, whenever they were stamped (#3039).
          _         <- IO(keyLatency.frameModelRead(Some(model.commits)))
          covered   <- damagePublishedFor.get
          published <- pendingPaintDamage.getAndSet(Damage.Nothing)
          previous  <- lastDrawnState.getAndSet(Some(model.app))
          paintDamage = damageToModel(
            previous,
            covered,
            model.app,
            published,
            transitionDamage.getOrElse((before, after) => DamageProducer.forTransition(before, after))
          )
          caretVisible <- cursorVisible
          phasesBefore <- IO(renderCaches.framePhases.snapshot)
          _ <- withRuntimeDiagnostics("render loop", "fast.full-render", IO.pure(Some(model.app)))(
            renderFull(model.app, caretVisible, None, paintDamage, renderCaches)
          )
          _ <- IO.whenA(frameTimings.isEnabled || keyLatency.isEnabled)(
            IO(FramePhaseClock.split(phasesBefore, renderCaches.framePhases.snapshot)).flatMap(split =>
              IO {
                split.foreach((phase, nanos) => frameTimings.recordPhase(phase, nanos))
                keyLatency.frameStaged(split.flatMap((phase, nanos) => LatencySplit.ofPhase(phase).map(_ -> nanos)))
              }
            )
          )
          _ <- IO(keyLatency.frameEnded())
        yield ()
      )
      .onFinalize(settleFastMode(fastModeSignal, pendingDamage))

  /** A batch commits each event to the model as it is applied but publishes damage once per slice, so the model a frame
    * reads can be newer than the damage it drains. When the damage published so far was computed up to exactly this
    * model (the common case) nothing more is diffed; otherwise diffing against what the last frame drew covers the gap
    * exactly (#1906), and published damage still carries what no state diff can express.
    */
  private def damageToModel(
    previouslyDrawn: Option[AppState],
    publishedFor: Option[AppState],
    model: AppState,
    published: Damage,
    transitionDamage: (AppState, AppState) => Damage
  ): Damage =
    previouslyDrawn match
      case Some(previous) if !(previous eq model) && !publishedFor.exists(_ eq model) =>
        published |+| transitionDamage(previous, model)
      case _ => published

  /** Clears fast mode unless damage arrived since the phase drained it -- and re-raises it if damage lands between that
    * check and the clear, so no wake-up is lost.
    */
  private def settleFastMode(fastModeSignal: SignallingRef[IO, Boolean], pendingDamage: Ref[IO, Damage]): IO[Unit] =
    pendingDamage.get.flatMap { damage =>
      IO.whenA(AppRuntime.shouldClearFastMode(damage))(
        fastModeSignal.set(false) >>
          pendingDamage.get.flatMap(late => IO.whenA(late != Damage.Nothing)(fastModeSignal.set(true)))
      )
    }

  /** Idle, then one fast frame, forever: the idle phase ends when damage raises fast mode, the fast phase paints it. */
  private[serenity] def renderLoop(idlePhase: Stream[IO, Unit], fastPhase: Stream[IO, Unit]): Stream[IO, Unit] =
    Stream.repeatEval(IO.unit).flatMap(_ => idlePhase ++ fastPhase)

  /** Waits out the rest of the frame interval measured from the previous fast frame's start (shared across fast phases,
    * so input landing just after a frame still waits for the next deadline), records this frame's start, and returns
    * the time since the previous one. The recorded start is the deadline itself whenever a wait happened, so sleep
    * overshoot doesn't accumulate into a slower cadence.
    */
  private def awaitFrameDeadline(
    interval: FiniteDuration,
    lastFrameStart: Ref[IO, Option[FiniteDuration]],
    frameClock: IO[FiniteDuration],
    sleep: FiniteDuration => IO[Unit]
  ): IO[FiniteDuration] =
    for
      previous <- lastFrameStart.get
      now      <- frameClock
      delay = AppRuntime.fastFrameDelay(interval, previous, now)
      _ <- sleep(delay)
      start = now + delay
      _ <- lastFrameStart.set(Some(start))
    yield previous.fold(interval)(start - _)

  private[serenity] def withRuntimeDiagnostics[A](
    loopName: String,
    phase: String,
    stateForDiagnostics: IO[Option[AppState]]
  )(effect: IO[A])(using logger: Logger[IO]): IO[A] =
    Trace.timed(s"$loopName.$phase") {
      effect.handleErrorWith {
        case failure: AppRuntime.RuntimeFailure =>
          IO.raiseError(failure)
        case error =>
          stateForDiagnostics.attempt.flatMap {
            case Right(Some(state)) =>
              IO.raiseError(
                AppRuntime.RuntimeFailure(loopName, phase, AppRuntime.describeStateForDiagnostics(state), error)
              )
            case Right(None) =>
              IO.raiseError(AppRuntime.RuntimeFailure(loopName, phase, "state=unavailable", error))
            case Left(stateError) =>
              val reason = Option(stateError.getMessage).getOrElse(stateError.getClass.getSimpleName)
              IO.raiseError(AppRuntime.RuntimeFailure(loopName, phase, s"state=unavailable reason=$reason", error))
          }
      }
    }

  private[serenity] def superviseLoop(
    name: String,
    forceQuit: IO[Unit],
    recordCrash: (String, Throwable) => IO[Unit] = (_, _) => IO.unit
  )(effect: IO[Unit])(using logger: Logger[IO]): IO[Unit] =
    effect.handleErrorWith { error =>
      val (phase, diagnostics, loggedError) = error match
        case AppRuntime.RuntimeFailure(_, failedPhase, failureDiagnostics, cause) =>
          (s" phase=$failedPhase", s"; $failureDiagnostics", cause)
        case other =>
          ("", "", other)
      val summary = s"[RUNTIME] $name failed$phase$diagnostics"
      logger.error(loggedError)(s"$summary; forcing safe shutdown") >>
        recordCrash(summary, loggedError).attempt >> forceQuit.attempt.void
    }

  private[serenity] def computeIdleCursorFrame(cursorVisible: Ref[IO, Boolean]): IO[(Boolean, Option[RenderColor])] =
    cursorVisible.updateAndGet(!_).map(visible => (visible, None))

  /** A frame for a tick the schedule has decided, or none when the caret already shows that. */
  private def scheduledCursorFrame(
    cursorVisible: Ref[IO, Boolean],
    visible: Boolean
  ): IO[Option[(Boolean, Option[RenderColor])]] =
    cursorVisible.getAndSet(visible).map(was => Option.when(was != visible)((visible, None)))

  private[serenity] def recoverIdleCursorRenderFailure(
    error: Throwable,
    requestFastRender: IO[Unit]
  )(using logger: Logger[IO]): IO[Unit] =
    val (phase, diagnostics, cause) = error match
      case AppRuntime.RuntimeFailure(_, failedPhase, failureDiagnostics, failureCause) =>
        (failedPhase, failureDiagnostics, failureCause)
      case other =>
        ("idle.cursor-render", "state=unavailable", other)
    logger.warn(cause)(
      s"[RUNTIME] idle cursor render failed phase=$phase; $diagnostics; requesting full render"
    ) >> requestFastRender

  private[serenity] def runIdleRenderStep(
    currentStateForDiagnostics: IO[Option[AppState]],
    loadModel: IO[Model],
    pendingPaintDamage: Ref[IO, Damage],
    checkResizeAndHandle: IO[Unit],
    cursorVisible: Ref[IO, Boolean],
    renderCursorOnly: AppRuntime.RenderFn,
    requestFastRender: IO[Unit],
    cursorIdleInterval: AppConfig => Option[FiniteDuration],
    renderCaches: com.serenity.state.manager.RenderCaches,
    scheduledVisibility: Option[Boolean] = None
  )(using logger: Logger[IO]): IO[Unit] =
    for
      _ <- withRuntimeDiagnostics("render loop", "idle.resize", currentStateForDiagnostics)(
        checkResizeAndHandle
      )
      model <- withRuntimeDiagnostics("render loop", "idle.state", currentStateForDiagnostics)(
        loadModel
      )
      state = model.app
      _ <- cursorIdleInterval(state.persisted.config) match
        case Some(_) =>
          for
            frame <- withRuntimeDiagnostics(
              "render loop",
              "idle.cursor",
              IO.pure(Some(state))
            )(
              scheduledVisibility.fold(computeIdleCursorFrame(cursorVisible).map(Some(_)))(
                scheduledCursorFrame(cursorVisible, _)
              )
            )
            // Read without draining: this frame paints the cursor overlay, never content, so consuming content
            // damage here would lose it -- an input event that lands just as an idle tick fires would have its
            // glyphs dropped until something else damaged the same rows. The fast phase that same event wakes
            // drains it instead.
            paintDamage <- pendingPaintDamage.get
            _ <- frame.traverse_ { (visible, cursor) =>
              withRuntimeDiagnostics(
                "render loop",
                "idle.cursor-render",
                IO.pure(Some(state))
              )(renderCursorOnly(state, visible, cursor, paintDamage, renderCaches))
                .handleErrorWith(recoverIdleCursorRenderFailure(_, requestFastRender))
            }
          yield ()
        case None =>
          IO.unit
    yield ()
