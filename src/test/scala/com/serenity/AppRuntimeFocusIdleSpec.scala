package com.serenity

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref, Resource}
import com.serenity.app.{AppRuntime, AppRuntimeRenderLoops}
import com.serenity.config.*
import com.serenity.frontend.{FrontendCapabilities, FrontendRuntime, GuiFrontend, TuiFrontend}
import com.serenity.input.{InputHandler, SystemClipboard}
import com.serenity.keystroke.KeyStrokeInfo
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.session.SessionManager
import com.serenity.state.manager.StateManager
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.ViewportSize
import fs2.Stream
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{Logger, LoggerFactory, LoggerName}

class AppRuntimeFocusIdleSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private class SilentInputHandler extends InputHandler[IO]:
    override def keyStrokeInfoStream: Stream[IO, KeyStrokeInfo] = Stream.never
    override def eventStream: Stream[IO, Event]                 = Stream.never
    override def shutdown: IO[Unit]                             = IO.unit

  final private case class LogEntry(level: String, message: String, error: Option[Throwable])

  private class RecordingLogger(ref: Ref[IO, Vector[LogEntry]]) extends Logger[IO]:
    private def record(level: String, message: String, error: Option[Throwable]): IO[Unit] =
      ref.update(_ :+ LogEntry(level, message, error))

    override def error(t: Throwable)(message: => String): IO[Unit] = record("error", message, Some(t))
    override def warn(t: Throwable)(message: => String): IO[Unit]  = record("warn", message, Some(t))
    override def info(t: Throwable)(message: => String): IO[Unit]  = record("info", message, Some(t))
    override def debug(t: Throwable)(message: => String): IO[Unit] = record("debug", message, Some(t))
    override def trace(t: Throwable)(message: => String): IO[Unit] = record("trace", message, Some(t))
    override def error(message: => String): IO[Unit]               = record("error", message, None)
    override def warn(message: => String): IO[Unit]                = record("warn", message, None)
    override def info(message: => String): IO[Unit]                = record("info", message, None)
    override def debug(message: => String): IO[Unit]               = record("debug", message, None)
    override def trace(message: => String): IO[Unit]               = record("trace", message, None)

  "AppRuntime" should "park the cursor steady and request a fast render when focus is lost" in {
    val program = for
      windowFocused       <- fs2.concurrent.SignallingRef.of[IO, Boolean](true)
      cursorVisible       <- Ref.of[IO, Boolean](false)
      fastRenderRequested <- Ref.of[IO, Boolean](false)
      _ <- AppRuntime.onWindowFocusChanged(
        focused = false,
        windowFocused = windowFocused,
        cursorVisible = cursorVisible,
        requestFastRender = fastRenderRequested.set(true)
      )
      focusedAfter <- windowFocused.get
      visible      <- cursorVisible.get
      requested    <- fastRenderRequested.get
    yield
      focusedAfter shouldBe false
      visible shouldBe true
      requested shouldBe true

    program.unsafeRunTimed(10.seconds) shouldBe defined
  }

  it should "mark the window focused again without forcing a fast render when focus is regained" in {
    val program = for
      windowFocused       <- fs2.concurrent.SignallingRef.of[IO, Boolean](false)
      cursorVisible       <- Ref.of[IO, Boolean](true)
      fastRenderRequested <- Ref.of[IO, Boolean](false)
      _ <- AppRuntime.onWindowFocusChanged(
        focused = true,
        windowFocused = windowFocused,
        cursorVisible = cursorVisible,
        requestFastRender = fastRenderRequested.set(true)
      )
      focusedAfter <- windowFocused.get
      requested    <- fastRenderRequested.get
    yield
      focusedAfter shouldBe true
      requested shouldBe false

    program.unsafeRunTimed(10.seconds) shouldBe defined
  }

  it should "run onFocusGained when focus is regained, but not when focus is lost (#1623)" in {
    val program = for
      windowFocused <- fs2.concurrent.SignallingRef.of[IO, Boolean](false)
      cursorVisible <- Ref.of[IO, Boolean](true)
      gainedCount   <- Ref.of[IO, Int](0)
      _ <- AppRuntime.onWindowFocusChanged(
        focused = true,
        windowFocused = windowFocused,
        cursorVisible = cursorVisible,
        requestFastRender = IO.unit,
        onFocusGained = gainedCount.update(_ + 1)
      )
      _ <- AppRuntime.onWindowFocusChanged(
        focused = false,
        windowFocused = windowFocused,
        cursorVisible = cursorVisible,
        requestFastRender = IO.unit,
        onFocusGained = gainedCount.update(_ + 1)
      )
      count <- gainedCount.get
    yield count shouldBe 1

    program.unsafeRunTimed(10.seconds) shouldBe defined
  }

  it should "run onFocusLost when focus is lost, but not when focus is regained (#1992)" in {
    val program = for
      windowFocused <- fs2.concurrent.SignallingRef.of[IO, Boolean](true)
      cursorVisible <- Ref.of[IO, Boolean](true)
      lostCount     <- Ref.of[IO, Int](0)
      _ <- AppRuntime.onWindowFocusChanged(
        focused = false,
        windowFocused = windowFocused,
        cursorVisible = cursorVisible,
        requestFastRender = IO.unit,
        onFocusLost = lostCount.update(_ + 1)
      )
      _ <- AppRuntime.onWindowFocusChanged(
        focused = true,
        windowFocused = windowFocused,
        cursorVisible = cursorVisible,
        requestFastRender = IO.unit,
        onFocusLost = lostCount.update(_ + 1)
      )
      count <- lostCount.get
    yield count shouldBe 1

    program.unsafeRunTimed(10.seconds) shouldBe defined
  }

  it should "default onFocusGained to a no-op for callers that don't supply one" in {
    val program = for
      windowFocused <- fs2.concurrent.SignallingRef.of[IO, Boolean](false)
      cursorVisible <- Ref.of[IO, Boolean](true)
      _ <- AppRuntime.onWindowFocusChanged(
        focused = true,
        windowFocused = windowFocused,
        cursorVisible = cursorVisible,
        requestFastRender = IO.unit
      )
      focusedAfter <- windowFocused.get
    yield focusedAfter shouldBe true

    program.unsafeRunTimed(10.seconds) shouldBe defined
  }

  it should "block the idle tick while unfocused and unblock once focus returns" in {
    val program = for
      windowFocused <- fs2.concurrent.SignallingRef.of[IO, Boolean](false)
      earlyRace <- IO.race(
        AppRuntime.awaitFocusedIdleTick(
          IO.pure(AppState.initial(AppConfig.conventional)),
          windowFocused,
          GuiFrontend.cursorIdleInterval
        ),
        IO.sleep(150.millis)
      )
      _ <- windowFocused.set(true)
      lateRace <- IO.race(
        AppRuntime.awaitFocusedIdleTick(
          IO.pure(AppState.initial(AppConfig.conventional)),
          windowFocused,
          GuiFrontend.cursorIdleInterval
        ),
        IO.sleep(2.seconds)
      )
    yield
      earlyRace shouldBe Right(())
      lateRace.isLeft shouldBe true

    runVirtualOwning(program)
  }

  it should "sleep for the cursor idle interval, not block, while the window is focused" in {
    val fastConfig = AppConfig.conventional
    val state      = AppState.initial(fastConfig)

    val program = for
      windowFocused <- fs2.concurrent.SignallingRef.of[IO, Boolean](true)
      result <- IO.race(
        AppRuntime.awaitFocusedIdleTick(IO.pure(state), windowFocused, GuiFrontend.cursorIdleInterval),
        IO.sleep(1.second)
      )
    yield result shouldBe Left(())

    runVirtualOwning(program)
  }

  private val tuiFrontend = TuiFrontend(com.serenity.keystroke.KeyboardFidelityTier.Full)

  it should "never wake the idle tick in TUI blink mode -- the caret is delegated to the terminal, zero wakeups" in {
    val tuiBlinkState =
      AppState
        .initial(AppConfig.conventional)
        .copy(runtime =
          AppState.initial(AppConfig.conventional).runtime.copy(capabilities = FrontendCapabilities.tui())
        )

    val program = for
      windowFocused <- fs2.concurrent.SignallingRef.of[IO, Boolean](true)
      // If awaitFocusedIdleTick ever produced a finite sleep here, the race would resolve Left before the 2s
      // sleep on the right; genuinely sleeping forever is the only way this resolves Right.
      result <- IO.race(
        AppRuntime.awaitFocusedIdleTick(IO.pure(tuiBlinkState), windowFocused, tuiFrontend.cursorIdleInterval),
        IO.sleep(2.seconds)
      )
    yield result shouldBe Right(())

    runVirtualOwning(program)
  }

  it should "never wake the idle tick in GUI steady mode -- a solid caret has nothing to redraw (#1886)" in {
    val steadyState = AppState.initial(AppConfig.conventional.withCursorMode(CursorMode.Steady))

    GuiFrontend.cursorIdleInterval(steadyState.persisted.config) shouldBe None

    val program = for
      windowFocused <- fs2.concurrent.SignallingRef.of[IO, Boolean](true)
      result <- IO.race(
        AppRuntime.awaitFocusedIdleTick(IO.pure(steadyState), windowFocused, GuiFrontend.cursorIdleInterval),
        IO.sleep(2.seconds)
      )
    yield result shouldBe Right(())

    runVirtualOwning(program)
  }

  it should "skip idle cursor rendering entirely while unfocused, then resume once focus returns" in {
    val fastConfig = AppConfig.conventional
    val state      = AppState.initial(fastConfig)

    val program = for
      fastModeSignal     <- fs2.concurrent.SignallingRef.of[IO, Boolean](false)
      windowFocused      <- fs2.concurrent.SignallingRef.of[IO, Boolean](false)
      pendingPaintDamage <- Ref.of[IO, Damage](Damage.Nothing)
      cursorVisible      <- Ref.of[IO, Boolean](true)
      renderCalls        <- Ref.of[IO, Int](0)
      given Logger[IO] = new RecordingLogger(Ref.unsafe[IO, Vector[LogEntry]](Vector.empty))
      fiber <- AppRuntimeRenderLoops
        .idleRenderPhase(
          loadModel = IO.pure(com.serenity.state.manager.Model(state, com.serenity.state.undo.UndoState())),
          fastModeSignal = fastModeSignal,
          windowFocused = windowFocused,
          pendingPaintDamage = pendingPaintDamage,
          currentStateForDiagnostics = IO.pure(Some(state)),
          checkResizeAndHandle = IO.unit,
          cursorVisible = cursorVisible,
          renderCursorOnly = (
            _: AppState,
            _: Boolean,
            _: Option[RenderColor],
            _: Damage,
            _: com.serenity.state.manager.RenderCaches
          ) => renderCalls.update(_ + 1),
          requestFastRender = IO.unit,
          cursorIdleInterval = GuiFrontend.cursorIdleInterval,
          renderCaches = com.serenity.testkit.TestMeasure.renderCaches()
        )
        .compile
        .drain
        .start
      _                   <- IO.sleep(1.second)
      callsWhileUnfocused <- renderCalls.get
      _                   <- windowFocused.set(true)
      _                   <- IO.sleep(1.second)
      callsAfterFocus     <- renderCalls.get
      _                   <- fiber.cancel
    yield
      callsWhileUnfocused shouldBe 0
      callsAfterFocus should be > 0

    runVirtualOwning(program)
  }

  it should "never render an idle cursor frame in TUI blink mode -- zero idle wakeups, terminal owns the caret" in {
    val fastConfig = AppConfig.conventional
    val state = AppState
      .initial(fastConfig)
      .copy(runtime = AppState.initial(fastConfig).runtime.copy(capabilities = FrontendCapabilities.tui()))

    val program = for
      fastModeSignal     <- fs2.concurrent.SignallingRef.of[IO, Boolean](false)
      windowFocused      <- fs2.concurrent.SignallingRef.of[IO, Boolean](true)
      pendingPaintDamage <- Ref.of[IO, Damage](Damage.Nothing)
      cursorVisible      <- Ref.of[IO, Boolean](true)
      renderCalls        <- Ref.of[IO, Int](0)
      given Logger[IO] = new RecordingLogger(Ref.unsafe[IO, Vector[LogEntry]](Vector.empty))
      fiber <- AppRuntimeRenderLoops
        .idleRenderPhase(
          loadModel = IO.pure(com.serenity.state.manager.Model(state, com.serenity.state.undo.UndoState())),
          fastModeSignal = fastModeSignal,
          windowFocused = windowFocused,
          pendingPaintDamage = pendingPaintDamage,
          currentStateForDiagnostics = IO.pure(Some(state)),
          checkResizeAndHandle = IO.unit,
          cursorVisible = cursorVisible,
          renderCursorOnly = (
            _: AppState,
            _: Boolean,
            _: Option[RenderColor],
            _: Damage,
            _: com.serenity.state.manager.RenderCaches
          ) => renderCalls.update(_ + 1),
          requestFastRender = IO.unit,
          cursorIdleInterval = tuiFrontend.cursorIdleInterval,
          renderCaches = com.serenity.testkit.TestMeasure.renderCaches()
        )
        .compile
        .drain
        .start
      _     <- IO.sleep(1.second) // several multiples of what would have been a 500ms*0.02=10ms idle cadence
      calls <- renderCalls.get
      _     <- fiber.cancel
    yield calls shouldBe 0

    runVirtualOwning(program)
  }

  it should "pause idle cursor rendering while unfocused and resume once focus returns, via registerFocusCallback wiring" in {
    given Logger[IO] = LoggerFactory[IO].getLogger(using LoggerName("AppRuntimeFocusWiringSpec"))

    val fastConfig          = AppConfig.conventional
    val focusCallbackHolder = new java.util.concurrent.atomic.AtomicReference[Option[Boolean => Unit]](None)

    val program = for
      stateManager <- acquire(
        StateManager.apply(
          LoggerFactory[IO].getLogger(using LoggerName("AppRuntimeFocusWiringSpec")),
          policy = SessionManager.SessionPolicy(saveOnAppClose = false),
          initialConfig = fastConfig,
          dictionaryCache = SharedDictionary.cacheFor(fastConfig),
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
      )
      idleRenderCalls <- Ref.of[IO, Int](0)
      closeRequested  <- Deferred[IO, Unit]
      fiber <- AppRuntime
        .run(
          systemClipboard = SystemClipboard.infallible[IO](read = IO.none, write = _ => IO.unit),
          initialViewportSize = ViewportSize(120, 40),
          checkResize = IO.pure(None),
          runtime = FrontendRuntime(
            inputHandler = _ => IO.pure(new SilentInputHandler),
            renderFull = (
              _: AppState,
              _: Boolean,
              _: Option[RenderColor],
              _: Damage,
              _: com.serenity.state.manager.RenderCaches
            ) => IO.unit,
            renderCursorOnly = (
              _: AppState,
              _: Boolean,
              _: Option[RenderColor],
              _: Damage,
              _: com.serenity.state.manager.RenderCaches
            ) => idleRenderCalls.update(_ + 1)
          ),
          appConfig = fastConfig,
          makeStateManager = Some((_, _) => Resource.pure(stateManager)),
          awaitExternalQuit = closeRequested.get,
          registerResizeCallback = _ => (),
          registerFocusCallback = cb => focusCallbackHolder.set(Some(cb))
        )
        .start
      _                   <- IO.sleep(2.seconds)
      callsBeforeBlur     <- idleRenderCalls.get
      _                   <- IO(focusCallbackHolder.get().foreach(_.apply(false)))
      _                   <- IO.sleep(100.millis)
      _                   <- idleRenderCalls.set(0)
      _                   <- IO.sleep(2.seconds)
      callsWhileUnfocused <- idleRenderCalls.get
      _                   <- IO(focusCallbackHolder.get().foreach(_.apply(true)))
      _                   <- IO.sleep(2.seconds)
      callsAfterRefocus   <- idleRenderCalls.get
      _                   <- closeRequested.complete(())
      _                   <- fiber.joinWithNever
    yield
      callsBeforeBlur should be > 0
      callsWhileUnfocused shouldBe 0
      callsAfterRefocus should be > 0

    runVirtualOwning(program)
  }

  it should "recover idle cursor render failures with phase and state diagnostics" in {
    val program = for
      logs <- Ref.of[IO, Vector[LogEntry]](Vector.empty)
      given Logger[IO] = new RecordingLogger(logs)
      result <- IO.race(
        AppRuntime
          .run(
            systemClipboard = SystemClipboard.infallible[IO](read = IO.none, write = _ => IO.unit),
            initialViewportSize = ViewportSize(120, 40),
            checkResize = IO.pure(None),
            runtime = FrontendRuntime(
              inputHandler = _ => IO.pure(new SilentInputHandler),
              renderFull = (
                _: AppState,
                _: Boolean,
                _: Option[RenderColor],
                _: Damage,
                _: com.serenity.state.manager.RenderCaches
              ) => IO.unit,
              renderCursorOnly = (
                _: AppState,
                _: Boolean,
                _: Option[RenderColor],
                _: Damage,
                _: com.serenity.state.manager.RenderCaches
              ) => IO.raiseError(RuntimeException("idle render failed"))
            ),
            appConfig = AppConfig.conventional,
            makeStateManager = Some((logger, _) =>
              StateManager.apply(
                logger,
                policy = SessionManager.SessionPolicy(saveOnAppClose = false),
                dictionaryCache = SharedDictionary.default,
                layoutMeasurerFor = TestMeasure.layoutMeasurerFor
              )
            ),
            awaitExternalQuit = IO.never,
            registerResizeCallback = _ => ()
          )
          .as("completed"),
        IO.sleep(3.seconds).as("still-running")
      )
      entries <- logs.get
    yield
      result shouldBe Right("still-running")
      entries.exists(_.message.contains("[RUNTIME] render loop failed")) shouldBe false
      val failure = entries.find(_.message.contains("[RUNTIME] idle cursor render failed"))
      failure.map(_.message) shouldBe defined
      failure.get.message should include("phase=idle.cursor-render")
      failure.get.message should include("viewport=120x40")
      failure.get.message should include("buffers=0")
      failure.get.message should include("surfaces=1")
      failure.get.message should include("activeBuffer=none")
      failure.flatMap(_.error).map(_.getMessage) should contain("idle render failed")

    runVirtualOwning(program)
  }
