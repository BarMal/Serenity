package com.serenity.state.manager

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref}
import com.serenity.TestTemp
import com.serenity.config.PreferredWindowSize
import com.serenity.keystroke.events.{
  Event,
  InsertChar,
  InsertText,
  ModalInsertChar,
  MoveUp,
  ResizeEvent,
  ToggleCommandRunner
}
import com.serenity.rope.Balance
import com.serenity.session.SessionManager
import com.serenity.state.models.*
import com.serenity.state.undo.UndoState
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary}
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.presets.UiPresetStore
import com.serenity.ui.theme.config.AppThemeManager
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** A write that lands between an event's read of the state and its commit must survive the commit (#3240). The model
  * ref below performs one such write, once armed, just before the next write to it -- standing in for any writer
  * outside the dispatcher -- and each event must keep it as well as its own change.
  */
class PipelineCommitRaceSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  /** A model ref that, once armed, applies `race` immediately before its next write. */
  final private class RacingRef(underlying: Ref[IO, Model], armed: Ref[IO, Option[Model => Model]])
      extends Ref[IO, Model]:
    private def raced: IO[Unit]                   = armed.getAndSet(None).flatMap(_.fold(IO.unit)(underlying.update))
    def get: IO[Model]                            = underlying.get
    def set(a: Model): IO[Unit]                   = raced >> underlying.set(a)
    def access: IO[(Model, Model => IO[Boolean])] = underlying.access
    def tryUpdate(f: Model => Model): IO[Boolean] = raced >> underlying.tryUpdate(f)
    def tryModify[B](f: Model => (Model, B)): IO[Option[B]]                = raced >> underlying.tryModify(f)
    def update(f: Model => Model): IO[Unit]                                = raced >> underlying.update(f)
    def modify[B](f: Model => (Model, B)): IO[B]                           = raced >> underlying.modify(f)
    def tryModifyState[B](state: cats.data.State[Model, B]): IO[Option[B]] = raced >> underlying.tryModifyState(state)
    def modifyState[B](state: cats.data.State[Model, B]): IO[B]            = raced >> underlying.modifyState(state)

  private def bumped(model: Model): Model =
    model.copy(app =
      model.app.copy(runtime =
        model.app.runtime.copy(nextBufferId = BufferId(model.app.runtime.nextBufferId.value + 1))
      )
    )

  private def stateManagerOver(modelRef: Ref[IO, Model]): IO[StateManager] =
    for
      directory           <- IO.blocking(TestTemp.directory("pipeline-commit-race"))
      themeNamesRef       <- Ref.of[IO, List[String]](Nil)
      quitSignal          <- Deferred[IO, Unit]
      lspQueue            <- LspEffectQueue.create
      mouseTargetCacheRef <- Ref.of[IO, Option[MouseTargetCache]](None)
      runtime = StateManagerRuntime.create(
        modelRef = modelRef,
        themeNamesRef = themeNamesRef,
        quitSignal = quitSignal,
        logger = NoOpLogger.impl[IO],
        policy = SessionManager.SessionPolicy(),
        sessionRootOverride = Some(directory.resolve("session")),
        themeManager = AppThemeManager.create,
        lspQueue = lspQueue,
        mouseTargetCacheRef = mouseTargetCacheRef,
        onFontConfigChanged = (_: FontConfig) => IO.unit,
        configPersistencePath = None,
        uiPresetStore = UiPresetStore(directory.resolve("presets.json")),
        windowSizeProvider = IO.pure(None),
        onPreferredWindowSizeChanged = (_: PreferredWindowSize) => IO.unit,
        fileDialog = None,
        dictionaryCache = SharedDictionary.default
      )
      stateManager <- acquire(StateManager.fromRuntime(runtime))
    yield stateManager

  /** Applies `setup`, then `event` with one racing write armed; the race's mark before and after, and the state. */
  private def raced(setup: List[Event], event: Event): (Int, Int, AppState) =
    (for
      underlying   <- Ref.of[IO, Model](Model(AppState.initial, UndoState()))
      armed        <- Ref.of[IO, Option[Model => Model]](None)
      stateManager <- stateManagerOver(RacingRef(underlying, armed))
      _            <- setup.foldLeft(IO.unit)((io, e) => io >> stateManager.applyEvent(e))
      before       <- stateManager.getCurrentState
      _            <- armed.set(Some(bumped))
      _            <- stateManager.applyEvent(event)
      after        <- stateManager.getCurrentState
    yield (before.runtime.nextBufferId.value, after.runtime.nextBufferId.value, after)).unsafeRunSync()

  "A resize" should "keep a write that landed after the event read the state" in {
    val (before, after, state) = raced(Nil, ResizeEvent(ViewportSize(97, 31)))

    after shouldBe before + 1
    state.runtime.viewportSize shouldBe Some(ViewportSize(97, 31))
  }

  "Opening the command runner" should "keep a write that landed after the event read the state" in {
    val (before, after, state) = raced(Nil, ToggleCommandRunner)

    after shouldBe before + 1
    com.serenity.CommandPaletteProbe.queryText(state) shouldBe Some("")
  }

  "Moving the caret up a line" should "keep a write that landed after the event read the state" in {
    val (before, after, state) = raced(List(InsertText("first\nsecond")), MoveUp)

    after shouldBe before + 1
    state.activeCursorPosition.map(_.line) shouldBe Some(0)
  }

  "Typing a character into the editor" should "keep a write that landed after the event read the state" in {
    val (before, after, state) = raced(Nil, InsertChar('x'))

    after shouldBe before + 1
    state.activeBuffer.map(_.document.content.toString) shouldBe Some("x")
  }

  "Typing into the command runner" should "keep a write that landed after the event read the state" in {
    val (before, after, state) = raced(List(ToggleCommandRunner), ModalInsertChar('x'))

    after shouldBe before + 1
    com.serenity.CommandPaletteProbe.queryText(state) shouldBe Some("x")
  }
