package com.serenity.state.manager

import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import com.serenity.TestTemp
import com.serenity.config.PreferredWindowSize
import com.serenity.io.{DocumentRevision, FileManager}
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.session.SessionManager
import com.serenity.state.models.*
import com.serenity.state.reducers.AppEffect
import com.serenity.state.undo.UndoState
import com.serenity.testkit.VirtualTime.runVirtual
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary}
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.presets.UiPresetStore
import com.serenity.ui.theme.config.AppThemeManager
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger

/** The single-writer inbox (#1697 slice F1): background results, the external-change check and the render tick must
  * never write state in the middle of an event dispatch.
  *
  * The pipeline specs block a dispatch inside an effect that, like several real handlers, commits a state snapshot it
  * read before its I/O. Anything written to the state while that effect is blocked is either lost to the commit or
  * interleaved with a dispatch that has not finished yet.
  */
class StateManagerDispatchInboxSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val quietLogger: Logger[IO] = NoOpLogger.impl[IO]
  private val bufferId                = BufferId(0)

  final private case class PipelineHarness(
      stateRef: Ref[IO, AppState],
      operations: StateManagerOperationBoundary,
      pipeline: StateManagerEventPipeline
  )

  final private case class DispatchGate(entered: Deferred[IO, Unit], release: Deferred[IO, Unit])

  private def newGate: IO[DispatchGate] =
    (Deferred[IO, Unit], Deferred[IO, Unit]).tupled.map(DispatchGate.apply)

  /** Every interpreted effect reads the state, waits on `gate`, then commits what it read. */
  private def snapshotCommittingPipeline(initialState: AppState, gate: DispatchGate): IO[PipelineHarness] =
    for
      sharedModelRef <- Ref.of[IO, Model](Model(initialState, UndoState()))
      sharedStateRef = ModelViews.appRef(sharedModelRef)
      cacheRef   <- Ref.of[IO, Option[MouseTargetCache]](None)
      lspQueue   <- LspEffectQueue.create
      operations <- acquire(StateManagerOperationBoundary.create(sharedModelRef, quietLogger))
      statePort = new EventStatePort:
        val logger              = quietLogger
        val mouseTargetCacheRef = cacheRef
        val authoritativeScene  = AuthoritativeUiScene(com.serenity.testkit.TestMeasure.wrapCache())
      snapshotCommittingEffect = (_: AppEffect) =>
        sharedStateRef.get.flatMap { snapshot =>
          gate.entered.complete(()) >> gate.release.get >> operations.modelCommit.commitState(snapshot, snapshot)
        }
      effectPort = EventEffectPort(
        interpretEffect = snapshotCommittingEffect,
        interpretCommand = (_, _) => IO.unit
      )
      workflowPort = new EventWorkflowPort:
        def beginCloseAction(scope: CloseScope, state: AppState): IO[Unit] = IO.unit
      modelCommit = operations.modelCommit
      undoRecording = new UndoRecording(new UndoRecordingPort:
        def updateUndo(update: UndoState => UndoState): IO[Unit] = ModelViews.undoRef(sharedModelRef).update(update)
        export modelCommit.updateValidated as updateModelValidated
        export modelCommit.updateValidatedPlaced as updateModelPlaced)
      pipeline = new StateManagerEventPipeline(
        statePort,
        effectPort,
        workflowPort,
        UiPresetStore(Path.of("target", "state-manager-dispatch-inbox-spec.json")),
        update =>
          sharedStateRef.modify(state =>
            val config = update(state.persisted.config)
            (state.copy(persisted = state.persisted.copy(config = config)), config)
          ),
        (_, _) => IO.unit,
        operations,
        undoRecording
      )
    yield PipelineHarness(sharedStateRef, operations, pipeline)

  private val findSurfaceId = SurfaceId("find")

  /** A find panel over a buffer holding "needle", its query already typed and its matches not yet found. */
  private val needleFindState: AppState =
    val buffer = Buffer.fromString(bufferId, "needle")
    AppState.initial.copy(
      persisted =
        AppState.initial.persisted.copy(buffers = AppState.initial.persisted.buffers.updated(bufferId, buffer)),
      runtime = AppState.initial.runtime.copy(uiSurfaces =
        List(
          UiSurface(
            findSurfaceId,
            SurfaceContent.ModalWorkflow(Modal.Find(TextField.of("needle"), Vector.empty, 0)),
            SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
          )
        )
      )
    )

  private def findMatches(state: AppState): Option[Vector[FindResult]] =
    state.surfaceById(findSurfaceId).map(_.content).collect {
      case SurfaceContent.ModalWorkflow(find: Modal.Find) => find.results
    }

  "The state dispatcher" should "apply a background result offered mid-dispatch after that dispatch instead of losing it" in {
    val program =
      for
        gate     <- newGate
        harness  <- snapshotCommittingPipeline(needleFindState, gate)
        dispatch <- harness.pipeline.applyEvent(FileSearch).start
        _        <- gate.entered.get
        _ <- harness.operations.scheduleFindSearch(
          FindSearchRequest(
            findSurfaceId,
            bufferId,
            "needle",
            needleFindState.persisted.buffers(bufferId).document.content
          )
        )
        _     <- IO.sleep(1.second)
        _     <- gate.release.complete(())
        _     <- dispatch.joinWithNever
        _     <- IO.sleep(1.second)
        after <- harness.stateRef.get
      yield findMatches(after)

    runVirtual(program) shouldBe Some(Vector(FindResult(0, 0)))
  }

  /** Saves the buffer to disk for real, then holds the save open -- after the disk write, before the state records the
    * new revision -- until `release` completes: exactly the window the #1623 watcher used to observe.
    */
  final private class GatedSaveFileManager(
      written: Deferred[IO, Unit],
      release: Deferred[IO, Unit],
      revisionRead: Deferred[IO, Unit]
  ) extends FileManager:
    override def saveBuffer(buffer: Buffer): IO[Buffer] =
      super.saveBuffer(buffer) <* (written.complete(()) >> release.get)

    override def currentRevision(path: Path): IO[Option[DocumentRevision]] =
      super.currentRevision(path) <* revisionRead.complete(())

  final private case class SaveRace(
      stateManager: StateManager,
      bufferId: BufferId,
      written: Deferred[IO, Unit],
      release: Deferred[IO, Unit],
      revisionRead: Deferred[IO, Unit]
  )

  private def dirtyBufferWithGatedSave: IO[SaveRace] =
    for
      written      <- Deferred[IO, Unit]
      release      <- Deferred[IO, Unit]
      revisionRead <- Deferred[IO, Unit]
      directory    <- IO.blocking(TestTemp.directory("state-manager-dispatch-inbox-spec"))
      file = directory.resolve("notes.txt")
      _                   <- IO.blocking(Files.writeString(file, "draft"))
      modelRef            <- Ref.of[IO, Model](Model(AppState.initial, UndoState()))
      themeNamesRef       <- Ref.of[IO, List[String]](Nil)
      quitSignal          <- Deferred[IO, Unit]
      lspQueue            <- LspEffectQueue.create
      mouseTargetCacheRef <- Ref.of[IO, Option[MouseTargetCache]](None)
      runtime = StateManagerRuntime
        .create(
          modelRef = modelRef,
          themeNamesRef = themeNamesRef,
          quitSignal = quitSignal,
          logger = quietLogger,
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
        .copy(fileManager = new GatedSaveFileManager(written, release, revisionRead))
      stateManager <- acquire(StateManager.fromRuntime(runtime))
      _            <- stateManager.fileOpener.openFile(file)
      _            <- stateManager.applyEvent(InsertChar('!'))
      opened       <- stateManager.getCurrentState
      openedId <- IO.fromOption(opened.focusedBufferId)(new IllegalStateException("opening the file focused no buffer"))
      _ <- IO.raiseUnless(opened.persisted.buffers.get(openedId).exists(_.hasUnsavedChanges))(
        new IllegalStateException("typing into the opened file did not dirty it")
      )
    yield SaveRace(stateManager, openedId, written, release, revisionRead)

  private def raceExternalChangeCheckAgainstSave(check: SaveRace => IO[Unit]): AppState =
    val program =
      for
        race  <- dirtyBufferWithGatedSave
        save  <- race.stateManager.applyEvent(SaveFile).start
        _     <- race.written.get
        probe <- check(race).start
        _     <- race.revisionRead.get
        _     <- race.release.complete(())
        _     <- save.joinWithNever
        _     <- probe.joinWithNever
        // The save lands after `applyEvent(SaveFile)` returns: its result is posted from its file lane (#1671).
        after <- (IO.sleep(20.millis) >> race.stateManager.getCurrentState).iterateUntil(state =>
          state.focusedBufferId.flatMap(state.persisted.buffers.get).exists(!_.hasUnsavedChanges)
        )
      yield after
    program.timeout(30.seconds).unsafeRunSync()

  private def assertCleanWithoutConflict(after: AppState): Unit =
    after.runtime.modalStack shouldBe empty
    after.focusedBufferId.flatMap(after.persisted.buffers.get).map(_.hasUnsavedChanges) shouldBe Some(false)

  "The #1623 watcher check" should "not open a reload conflict for a save that has written the disk but not committed" in
    assertCleanWithoutConflict(
      raceExternalChangeCheckAgainstSave(race =>
        race.stateManager.fileService.checkBufferForExternalChanges(race.bufferId)
      )
    )

  "The #1623 focus-in check" should "not open a reload conflict for a save that has written the disk but not committed" in
    assertCleanWithoutConflict(
      raceExternalChangeCheckAgainstSave(race => race.stateManager.fileService.checkExternalChangesOnFocus)
    )
