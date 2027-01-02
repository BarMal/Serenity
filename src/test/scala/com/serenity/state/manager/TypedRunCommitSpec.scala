package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.{Event, ImeCommit, InsertChar, InsertText, ResizeEvent}
import com.serenity.lsp.model.{Diagnostic, LspPosition, LspRange}
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.{createBuffer, updateState}
import com.serenity.state.models.{BufferId, CursorPosition, EditingState, Focus, LineDiagnostics, PaneId}
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, SteppedClock, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import com.serenity.{TestTemp, setBufferForPane, setCursorPosition}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}

/** Each key of a typed run is prepared for commit as it is stepped, so the run's own commit -- which only adds the
  * centred viewport -- must neither apply a key's fix-ups a second time nor go unvalidated.
  */
class TypedRunCommitSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = NoOpFactory[IO]
  given IORuntime         = SteppedClock.runtime

  private val oneSlice: EventBatchSteps[Event] = EventBatchSteps((_, event) => event, _ => false, 1.hour)

  private def range(from: Int, to: Int): LspRange = LspRange(LspPosition(0, from), LspPosition(0, to))

  /** An editor on a two-line buffer, its caret at column 2 of the first line, holding one diagnostic at `flagged`.
    * `beforeAnalysis` runs ahead of each document analysis job, so a spec can make the first one slow to start.
    */
  private def editor(flagged: LspRange, beforeAnalysis: IO[Unit] = IO.unit): IO[(StateManager, BufferId)] =
    for
      stateManager <- acquire(
        StateManager(
          NoOpLogger[IO],
          sessionRootOverride = Some(TestTemp.directory("typed-run-commit")),
          dictionaryCache = SharedDictionary.default,
          analysisHooks = AnalysisHooks(beforeJob = beforeAnalysis),
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
      )
      bufferId <- stateManager.createBuffer("0123456789abcdefghij\nsecond line\n", None)
      state    <- stateManager.getCurrentState
      paneId = state.persisted.layout.editorPanes.keys.head
      _ <- stateManager.setBufferForPane(paneId, bufferId)
      _ <- stateManager.applyEvent(ResizeEvent(ViewportSize(100, 30)))
      _ <- stateManager.setCursorPosition(paneId, 0, 2)
      _ <- stateManager.updateState { current =>
        val uri      = current.runtime.bufferIndexMemos.uriFor(current.persisted.buffers(bufferId))
        val language = current.runtime.languageService
        val held = language.diagnosticsState.copy(diagnostics =
          Map(uri -> LineDiagnostics.of(List(Diagnostic(flagged, None, "flag"))))
        )
        current.copy(runtime = current.runtime.copy(languageService = language.copy(diagnosticsState = held)))
      }
      // Setup starts the buffer's first spell check; a spec comparing two reads of the model needs it landed first.
      _ <- stateManager.runtimeLifecycle.awaitEffects
    yield (stateManager, bufferId)

  private def diagnosticRanges(stateManager: StateManager): IO[List[LspRange]] =
    stateManager.getCurrentState.map(
      _.runtime.languageService.diagnosticsState.diagnostics.values.flatten.map(_.range).toList
    )

  "A typed key" should "carry a diagnostic after the caret by its own edit, dispatched alone" in {
    val program = for
      (stateManager, _) <- editor(range(10, 15))
      _                 <- stateManager.applyEvent(InsertChar('x'))
      carried           <- diagnosticRanges(stateManager)
    yield carried
    program.unsafeRunSync() shouldBe List(range(11, 16))
  }

  it should "carry a diagnostic after the caret by the run's edits, folded into a batch" in {
    val program = for
      (stateManager, _) <- editor(range(10, 15))
      _       <- stateManager.applyEventBatch(List(InsertChar('x'), InsertChar('y'), InsertChar('z')), oneSlice)
      carried <- diagnosticRanges(stateManager)
    yield carried
    program.unsafeRunSync() shouldBe List(range(13, 18))
  }

  it should "carry a diagnostic after the caret by inserted text, as a paste inserts it" in {
    val program = for
      (stateManager, _) <- editor(range(10, 15))
      _                 <- stateManager.applyEvent(InsertText("abc"))
      carried           <- diagnosticRanges(stateManager)
    yield carried
    program.unsafeRunSync() shouldBe List(range(13, 18))
  }

  it should "carry a diagnostic after the caret once with a second cursor on another line" in {
    val program = for
      (stateManager, bufferId) <- editor(range(10, 15))
      _ <- stateManager.updateState(state =>
        state.persisted.buffers.get(bufferId).fold(state) { buffer =>
          val cursors = EditingState(List(CursorPosition(0, 2), CursorPosition(1, 0)))
          state.copy(persisted =
            state.persisted.copy(buffers = state.persisted.buffers.updated(bufferId, buffer.copy(editing = cursors)))
          )
        }
      )
      _       <- stateManager.applyEvent(InsertChar('x'))
      carried <- diagnosticRanges(stateManager)
    yield carried
    program.unsafeRunSync() shouldBe List(range(11, 16))
  }

  "An IME commit" should "carry a diagnostic after the caret by its committed text" in {
    val program = for
      (stateManager, _) <- editor(range(10, 15))
      _                 <- stateManager.applyEvent(ImeCommit("ab"))
      carried           <- diagnosticRanges(stateManager)
    yield carried
    program.unsafeRunSync() shouldBe List(range(12, 17))
  }

  /** Types a key from the editor's model, commits a run that would focus a pane that doesn't exist, and reads the model
    * again after `stall`: whether the key stepped, and whether the model is the very one it started from.
    */
  private def rejectedRun(stateManager: StateManager, stall: IO[Unit]): IO[(Boolean, Boolean)] =
    for
      start <- stateManager.getModel
      events = stateManager.composition.events
      typed <- IO(events.typedRunStep(InsertChar('x'), start, 0L))
      invalid = typed.map(model =>
        model.copy(app =
          model.app.copy(persisted = model.app.persisted.copy(focus = Focus.EditorPane(PaneId(Int.MaxValue))))
        )
      )
      _     <- invalid.fold(IO.unit)(typed => events.dispatch(events.commitTypedRun(start, typed, _ => None).flatten))
      _     <- stall
      after <- stateManager.getModel
    yield (typed.isDefined, after.app eq start.app)

  "A typed run's commit" should "be validated, rejecting a run that would leave the state invalid" in {
    val program = editor(range(10, 15)).flatMap((stateManager, _) => rejectedRun(stateManager, IO.unit))
    program.unsafeRunSync() shouldBe ((true, true))
  }

  it should "be judged against an editor whose first analysis has landed, however slow it was to start" in {
    // The editor's first spell check is slower to start than the rest of its setup, and the runner stalls between the
    // two reads for longer than that: a check still running when the editor was handed over would land in between.
    val program = editor(range(10, 15), beforeAnalysis = IO.sleep(300.millis))
      .flatMap((stateManager, _) => rejectedRun(stateManager, IO.sleep(1.second)))
    program.unsafeRunSync() shouldBe ((true, true))
  }
