package com.serenity.state.manager

import java.nio.file.Path

import scala.util.chaining.scalaUtilChainingOps

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref}
import com.serenity.TestTemp
import com.serenity.command.*
import com.serenity.io.{FileDialog, FileManager}
import com.serenity.keystroke.events.Event
import com.serenity.rope.Balance
import com.serenity.session.{SessionId, SessionManager, SessionPersistence, SessionSaveTrigger}
import com.serenity.state.effects.Lane
import com.serenity.state.models.*
import com.serenity.state.undo.UndoState
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.{PanelContent, PanelPosition, PanelTarget, PeekContent}
import com.serenity.ui.presets.UiPresetStore
import com.serenity.ui.theme.config.AppThemeManager
import org.typelevel.log4cats.noop.NoOpLogger

/** Shared harness for [[StateManagerEffectHandlers]] specs: wires a `StateManagerEffectHandlers` whose capability ports
  * (runtime, editor, surfaces, files, sessions, modal-workflow) are all recording doubles, so
  * `StateManagerEffectHandlersSpec` and `StateManagerExternalChangeEffectHandlersSpec` can each check "which
  * collaborator fired, with what" or "what landed in state" without duplicating the wiring.
  */
private[manager] trait StateManagerEffectHandlersHarness:

  given Balance = Balance.default

  protected val bufferId: BufferId = BufferId(0)

  final protected class RecordingSessionPersistence(triggers: Ref[IO, List[SessionSaveTrigger]], root: Path)
      extends SessionPersistence(
        SessionManager.create(root, AppThemeManager.create, NoOpLogger.impl[IO], SessionManager.SessionPolicy()),
        SessionManager.SessionPolicy()
      ):
    override def maybeSaveSession(appState: AppState, trigger: SessionSaveTrigger): IO[Unit] =
      triggers.update(_ :+ trigger)

  final protected class Harness(
      val stateRef: Ref[IO, AppState],
      val committedStates: Ref[IO, List[AppState]],
      val events: Ref[IO, List[Event]],
      val calls: Ref[IO, List[String]],
      val fontConfigs: Ref[IO, List[com.serenity.ui.fonts.FontLoader.FontConfig]],
      val sessionTriggers: Ref[IO, List[SessionSaveTrigger]],
      val quitSignal: Deferred[IO, Unit],
      val lspQueue: LspEffectQueue,
      val handlers: StateManagerEffectHandlers
  ):
    def currentState: AppState = stateRef.get.unsafeRunSync()

  protected def harness(
    initialState: AppState = AppState.initial,
    fileDialogOpt: Option[FileDialog] = None,
    saveExistingBufferHook: BufferId => IO[Unit] = _ => IO.unit,
    loadSessionResult: IO[Option[AppState]] = IO.pure(None)
  ): Harness =
    val modelRefVar        = Ref.of[IO, Model](Model(initialState, UndoState())).unsafeRunSync()
    val stateRefVar        = ModelViews.appRef(modelRefVar)
    val committedVar       = Ref.of[IO, List[AppState]](Nil).unsafeRunSync()
    val eventsVar          = Ref.of[IO, List[Event]](Nil).unsafeRunSync()
    val callsVar           = Ref.of[IO, List[String]](Nil).unsafeRunSync()
    val fontConfigsVar     = Ref.of[IO, List[com.serenity.ui.fonts.FontLoader.FontConfig]](Nil).unsafeRunSync()
    val sessionRoot        = TestTemp.directory("effect-handlers-spec")
    val sessionTriggersVar = Ref.of[IO, List[SessionSaveTrigger]](Nil).unsafeRunSync()
    val themeNamesRefVar   = Ref.of[IO, List[String]](Nil).unsafeRunSync()
    val quitSignalVar      = Deferred[IO, Unit].unsafeRunSync()
    val lspQueueVar        = LspEffectQueue.create.unsafeRunSync()

    val runtime = new EffectRuntimePort:
      val currentState                        = stateRefVar.get
      val themeNamesRef                       = themeNamesRefVar
      val quitSignal                          = quitSignalVar
      val logger                              = NoOpLogger.impl[IO]
      val themeManager                        = AppThemeManager.create
      val lspQueue                            = lspQueueVar
      val runProjectTask: ProjectTaskLauncher = (_, _) => IO.never
      val onFontConfigChanged =
        (config: com.serenity.ui.fonts.FontLoader.FontConfig) => fontConfigsVar.update(_ :+ config)
      val configPersistencePath = None
      val uiPresetStore         = UiPresetStore(sessionRoot.resolve("ui-presets.json"))
      val windowSizeProvider    = IO.pure(None)
      val renderCaches          = TestMeasure.renderCaches()

    val editor = new EffectEditorPort:
      def enqueueEvent(event: Event): IO[Unit] = eventsVar.update(_ :+ event)
      def commitTransition(transition: AppState => AppState): IO[Unit] =
        stateRefVar
          .modify(current => transition(current).pipe(next => (next, Option.when(next ne current)(next))))
          .flatMap(_.fold(IO.unit)(next => committedVar.update(_ :+ next)))
      def commitTransitionReturning[A](transition: AppState => (AppState, A)): IO[A] =
        stateRefVar
          .modify { current =>
            val (next, value) = transition(current)
            (next, (Option.when(next ne current)(next), value))
          }
          .flatMap((committedState, value) =>
            committedState.fold(IO.unit)(next => committedVar.update(_ :+ next)).as(value)
          )
      def updateModelValidated(transition: Model => Option[Model]): IO[Unit] =
        modelRefVar.get.flatMap(model =>
          transition(model).fold(IO.unit)(next => committedVar.update(_ :+ next.app) >> modelRefVar.set(next))
        )
      def scheduleDocumentAnalysis(): IO[Unit] = IO.unit
      def scheduleFindSearch(request: FindSearchRequest): IO[Unit] =
        callsVar.update(_ :+ s"scheduleFindSearch:$request")
      def submitEffect(lane: com.serenity.state.effects.Lane.Keyed, job: IO[Unit]): IO[Unit] = job
      def dispatchEffectResult(result: EffectResult, onApplied: AppState => IO[Unit]): IO[Unit] =
        stateRefVar.get.flatMap { current =>
          val next = EffectResult.applyIfCurrent(current, result)
          if next eq current then IO.unit else stateRefVar.set(next) >> onApplied(next)
        }

    val surfaces = new EffectSurfacePort:
      def showPeek(content: PeekContent, at: CursorPosition): IO[Unit] = callsVar.update(_ :+ s"showPeek:$content")
      def showModal(modal: Modal): IO[Unit]                            = callsVar.update(_ :+ s"showModal:$modal")
      def showNotice(notice: Notice): IO[Unit] = callsVar.update(_ :+ s"showNotice:${notice.message}")
      def pinPanel(content: PanelContent, position: PanelPosition, size: Int): IO[Unit] =
        callsVar.update(_ :+ s"pinPanel:$content:$position:$size")
      def pinOrUpdateTerminalPanel(text: String, position: PanelPosition, size: Int): IO[Unit] =
        callsVar.update(_ :+ s"pinOrUpdateTerminalPanel:$text")
      def unpinPanel(target: PanelTarget): IO[Unit]        = callsVar.update(_ :+ s"unpinPanel:$target")
      def expandPinnedPanel(target: PanelTarget): IO[Unit] = callsVar.update(_ :+ s"expandPinnedPanel:$target")
      def collapseExpandedPanel(): IO[Unit]                = callsVar.update(_ :+ "collapseExpandedPanel")
      def switchToPinnedPanel(target: PanelTarget): IO[Unit] =
        callsVar.update(_ :+ s"switchToPinnedPanel:$target")
      def resizePinnedPanel(target: PanelTarget, newSize: Int): IO[Unit] =
        callsVar.update(_ :+ s"resizePinnedPanel:$target:$newSize")

    val sessionPersistenceVar = new RecordingSessionPersistence(sessionTriggersVar, sessionRoot)

    // Real file loading, with every lane job and posted result run inline on the caller.
    val inlineLanes = new FileEffectLanes:
      val fileWrites                                                  = FileWriteLedger.create.unsafeRunSync()
      def submitToLane(lane: Lane.Scheduled, job: IO[Unit]): IO[Unit] = job
      def post(update: IO[Unit]): IO[Unit]                            = update
      def dispatchUpdate(update: IO[Unit]): IO[Unit]                  = update
    val filePersistence = new StateManagerFilePersistence(
      stateRefVar.get,
      editor.commitTransition,
      new FileManager(),
      sessionPersistenceVar,
      NoOpLogger.impl[IO],
      lspQueueVar,
      inlineLanes,
      notice => callsVar.update(_ :+ s"showNotice:${notice.message}"),
      TestDiscardedCopies.fresh()
    )

    val files = new EffectFilePort:
      val fileDialog  = fileDialogOpt
      val fileManager = new FileManager()
      def submitSave(id: BufferId, onFailure: Throwable => IO[Unit]): IO[Unit] =
        callsVar.update(_ :+ s"saveExistingBuffer:$id") >> saveExistingBufferHook(id).handleErrorWith(onFailure)
      def saveBufferAs(id: BufferId, path: Path): IO[Unit] = callsVar.update(_ :+ s"saveBufferAs:$id:$path")
      def reloadBuffer(id: BufferId): IO[Unit]             = callsVar.update(_ :+ s"reloadBuffer:$id")
      def afterKeepingUnsaved(id: BufferId, reason: com.serenity.session.DiscardReason)(discard: IO[Unit]): IO[Unit] =
        filePersistence.afterKeepingUnsaved(id, reason)(discard)
      def recoverDiscardedText(copyId: Option[String]): IO[Unit] =
        callsVar.update(_ :+ s"recoverDiscardedText:$copyId")
      def versionHistory(intent: com.serenity.command.VersionsIntent): IO[Unit] =
        callsVar.update(_ :+ s"versionHistory:$intent")
      def forceSaveExistingBuffer(id: BufferId): IO[Unit] = callsVar.update(_ :+ s"forceSaveExistingBuffer:$id")
      def loadFile(path: Path): IO[Unit]                  = filePersistence.loadFile(path)
      def openFileAtLine(path: Path, line: Int): IO[Unit] = filePersistence.openFileAtLine(path, line)
      def openFromExplorer(path: Path, preview: Boolean): IO[Unit] =
        filePersistence.openFromExplorer(path, preview)
      def openFile(path: Path): IO[Unit] = filePersistence.openFile(path)
      def openFromDialog(dialog: FileDialog, unavailable: IO[Unit]): IO[Unit] =
        filePersistence.openFromDialog(dialog, unavailable)
      def openFolderFromDialog(dialog: FileDialog, openFolder: Path => IO[Unit], unavailable: IO[Unit]): IO[Unit] =
        filePersistence.openFolderFromDialog(dialog, openFolder, unavailable)
      def openFileOrFolderFromDialog(
        dialog: FileDialog,
        openFolder: Path => IO[Unit],
        unavailable: IO[Unit]
      ): IO[Unit] =
        filePersistence.openFileOrFolderFromDialog(dialog, openFolder, unavailable)
      def isSaving(path: Path): IO[Boolean]                     = filePersistence.isSaving(path)
      override def openExternalUrl(uri: java.net.URI): IO[Unit] = callsVar.update(_ :+ s"openExternalUrl:$uri")

    val sessions = new EffectSessionPort:
      val sessionPersistence                  = sessionPersistenceVar
      def saveSession(): IO[Unit]             = callsVar.update(_ :+ "saveSession")
      def loadSession(): IO[Option[AppState]] = callsVar.update(_ :+ "loadSession") >> loadSessionResult
      def clearSession(): IO[Unit]            = callsVar.update(_ :+ "clearSession")

    val workflow = new EffectModalWorkflowPort:
      def clearCloseActions(state: AppState): AppState = state
      def beginCloseAction(scope: CloseScope, state: AppState): IO[Unit] =
        callsVar.update(_ :+ s"beginCloseAction:$scope")
      def showSaveAsWorkflow(state: AppState, bufferId: BufferId, statusMessage: String): IO[Unit] =
        callsVar.update(_ :+ s"showSaveAsWorkflow:$bufferId:$statusMessage")
      def openFileWorkflowModal(mode: FileWorkflowMode, state: AppState): IO[Unit] =
        callsVar.update(_ :+ s"openFileWorkflowModal:$mode")
      def requestSaveAsFileDialog(state: AppState, bufferIdOverride: Option[BufferId]): IO[Unit] =
        callsVar.update(_ :+ s"requestSaveAsFileDialog:$bufferIdOverride")
      def refreshFileWorkflowEffect(surfaceId: SurfaceId): IO[Unit] =
        callsVar.update(_ :+ s"refreshFileWorkflowEffect:$surfaceId")
      def submitFileWorkflowEffect(surfaceId: SurfaceId): IO[Unit] =
        callsVar.update(_ :+ s"submitFileWorkflowEffect:$surfaceId")
      def openFileWorkflowAsProjectRootEffect(surfaceId: SurfaceId, openProjectRoot: Path => IO[Unit]): IO[Unit] =
        callsVar.update(_ :+ s"openFileWorkflowAsProjectRootEffect:$surfaceId")
      def submitReplaceWorkflowEffect(surfaceId: SurfaceId): IO[Unit] =
        callsVar.update(_ :+ s"submitReplaceWorkflowEffect:$surfaceId")
      def resolveClose(choice: CloseWorkflowChoice): IO[Unit] =
        callsVar.update(_ :+ s"resolveClose:$choice")
      def openReloadConflictModal(bufferId: BufferId, bufferLabel: String): IO[Unit] =
        callsVar.update(_ :+ s"openReloadConflictModal:$bufferId:$bufferLabel")
      def createFileWorkflowDirectoriesEffect(surfaceId: SurfaceId): IO[Unit] =
        callsVar.update(_ :+ s"createFileWorkflowDirectoriesEffect:$surfaceId")
      def restoreSessionIntoCurrentViewport(restoredState: AppState, currentState: AppState): AppState =
        restoredState
      def createStartupSession(): IO[Unit]                        = callsVar.update(_ :+ "createStartupSession")
      def leaveStartPage(): IO[Unit]                              = callsVar.update(_ :+ "leaveStartPage")
      def restoreStartupSession(): IO[Unit]                       = callsVar.update(_ :+ "restoreStartupSession")
      def activeEditorBufferId(state: AppState): Option[BufferId] = state.focusedBufferId
      def openSaveSessionAsPrompt(state: AppState): IO[Unit]      = callsVar.update(_ :+ "openSaveSessionAsPrompt")
      def openSessionPicker(state: AppState, purpose: SessionListPurpose): IO[Unit] =
        callsVar.update(_ :+ s"openSessionPicker:$purpose")
      def openFileFinder: IO[Unit] = callsVar.update(_ :+ "openFileFinder")
      def refreshPickerEffect(surfaceId: SurfaceId, query: String): IO[Unit] =
        callsVar.update(_ :+ s"refreshPickerEffect:$surfaceId:$query")
      def submitSessionNamePromptEffect(surfaceId: SurfaceId): IO[Unit] =
        callsVar.update(_ :+ s"submitSessionNamePromptEffect:$surfaceId")
      def openNamedSession(sessionId: SessionId, state: AppState): IO[Unit] =
        callsVar.update(_ :+ s"openNamedSession:${sessionId.value}")
      def openRenameSessionPrompt(sessionId: SessionId, currentName: String): IO[Unit] =
        callsVar.update(_ :+ s"openRenameSessionPrompt:${sessionId.value}:$currentName")

    new Harness(
      stateRefVar,
      committedVar,
      eventsVar,
      callsVar,
      fontConfigsVar,
      sessionTriggersVar,
      quitSignalVar,
      lspQueueVar,
      new StateManagerEffectHandlers(runtime, editor, surfaces, files, sessions, workflow)
    )

  protected def command(intent: CommandIntent, category: CommandCategory = CommandCategory.Edit): Command =
    Command.typed("test-command", "A test command.", intent, category)
