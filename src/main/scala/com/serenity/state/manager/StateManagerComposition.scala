package com.serenity.state.manager

import java.nio.file.Path

import cats.effect.*
import cats.syntax.foldable.*
import com.serenity.config.{AppConfig, PreferredWindowSize}
import com.serenity.diagnostics.ShutdownTrace
import com.serenity.io.FileManager
import com.serenity.keystroke.events.Event
import com.serenity.lsp.{LspEffect, LspNotices}
import com.serenity.rope.Balance
import com.serenity.session.{DiscardedCopies, SessionId, SessionManager, SessionPersistence, VersionKeeper}
import com.serenity.state.effects.Lane
import com.serenity.state.models.*
import com.serenity.state.undo.UndoState
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.layout.{PanelContent, PanelPosition, PanelTarget, PeekContent}
import com.serenity.ui.presets.UiPresetStore
import com.serenity.ui.theme.appearance.OsAppearanceDetector
import com.serenity.ui.theme.config.AppThemeManager
import fs2.Stream
import org.typelevel.log4cats.Logger

/** Explicit composition boundary for the StateManager capabilities. */
private[manager] class StateManagerComposition(
    val themeNamesRef: Ref[IO, List[String]],
    val quitSignal: Deferred[IO, Unit],
    val logger: Logger[IO],
    val policy: SessionManager.SessionPolicy,
    val themeManager: AppThemeManager,
    val lspQueue: LspEffectQueue,
    val mouseTargetCacheRef: Ref[IO, Option[MouseTargetCache]],
    val onFontConfigChanged: FontConfig => IO[Unit],
    val endInputMethodComposition: IO[Unit],
    val configPersistencePath: Option[Path],
    val uiPresetStore: UiPresetStore,
    val windowSizeProvider: IO[Option[PreferredWindowSize]],
    val fileDialog: Option[com.serenity.io.FileDialog],
    val runProjectTask: ProjectTaskLauncher,
    val fileManager: FileManager,
    val sessionManager: SessionManager,
    val sessionPersistence: SessionPersistence,
    val discardedCopies: DiscardedCopies,
    val renderCaches: RenderCaches,
    operations: StateManagerOperationBoundary,
    val restarter: Option[RestartMode => IO[Unit]] = None,
    appearanceDetector: OsAppearanceDetector = OsAppearanceDetector.system,
    configOnDisk: Option[AppConfig] = None,
    urlOpener: com.serenity.io.ExternalBrowser.Opener = com.serenity.io.ExternalBrowser.desktop,
    windowFullScreen: WindowFullScreen = WindowFullScreen.none,
    windowFrame: WindowFrame = WindowFrame.none,
    val versionKeeper: VersionKeeper = VersionKeeper.disabled,
    keyClock: IO[scala.concurrent.duration.FiniteDuration] = IO.monotonic
)(using providedBalance: Balance):

  private val modelCommit = operations.modelCommit

  private val runtimeThemeNamesRef             = themeNamesRef
  private val runtimeQuitSignal                = quitSignal
  private val runtimeLogger                    = logger
  private val runtimeThemeManager              = themeManager
  private val runtimeLspQueue                  = lspQueue
  private val runtimeRunProjectTask            = runProjectTask
  private val runtimeMouseTargetCacheRef       = mouseTargetCacheRef
  private val runtimeOnFontConfigChanged       = onFontConfigChanged
  private val runtimeEndInputMethodComposition = endInputMethodComposition
  private val runtimeConfigPersistencePath     = configPersistencePath
  private val runtimeConfigOnDisk              = configOnDisk
  private val runtimeUiPresetStore             = uiPresetStore
  private val runtimeWindowSizeProvider        = windowSizeProvider
  private val runtimeFileDialog                = fileDialog
  private val runtimeUrlOpener                 = urlOpener
  private val runtimeFileManager               = fileManager
  private val runtimeSessionPersistence        = sessionPersistence
  private val runtimeRenderCaches              = renderCaches
  private val runtimeWindowFullScreen          = windowFullScreen
  private val runtimeWindowFrame               = windowFrame

  private val filePersistence =
    new StateManagerFilePersistence(
      modelCommit.currentState,
      modelCommit.commitTransition,
      runtimeFileManager,
      runtimeSessionPersistence,
      runtimeLogger,
      runtimeLspQueue,
      operations.fileLanes,
      operations.showNotice,
      discardedCopies,
      wrapCache = runtimeRenderCaches.wrappedLines
    )

  private val discardedTextRecovery = new DiscardedTextRecovery(
    modelCommit.commitTransition,
    discardedCopies,
    runtimeFileManager,
    operations.showNotice,
    runtimeLogger
  )

  private[manager] val autoSave = new StateManagerAutoSave(
    modelCommit.currentState,
    filePersistence.isSaving,
    filePersistence.submitSave,
    operations.showNotice,
    runtimeLogger
  )

  // Built here, before `effects` and `events`, `StateManagerPanelEffects`
  // (owned by `effects`) and `StateManagerSurfaceCapability` (`surfaces`, below) both need to record undo boundaries
  // for panel pin/unpin (#1016 PR4), and `events` already needed `UndoRecording` for Undo/Redo dispatch -- a single
  // instance shared by all three, rather than `events` building its own as it used to.
  private val undoRecording = new UndoRecording(new UndoRecordingPort:
    def updateUndo(update: UndoState => UndoState): IO[Unit] = modelCommit.updateUndo(update)
    def updateModelValidated(transition: Model => Option[Model]): IO[Unit] =
      modelCommit.updateValidated(transition)
    def updateModelPlaced(transition: Model => Option[Model]): IO[Unit] =
      modelCommit.updateValidatedPlaced(transition))

  private val effectRuntimePort: EffectRuntimePort = new EffectRuntimePort:
    def currentState: IO[AppState]         = modelCommit.currentState
    val themeNamesRef                      = runtimeThemeNamesRef
    val quitSignal                         = runtimeQuitSignal
    val logger                             = runtimeLogger
    val themeManager                       = runtimeThemeManager
    val lspQueue                           = runtimeLspQueue
    val runProjectTask                     = runtimeRunProjectTask
    val onFontConfigChanged                = runtimeOnFontConfigChanged
    override val endInputMethodComposition = runtimeEndInputMethodComposition
    val configPersistencePath              = runtimeConfigPersistencePath
    override val configOnDisk              = runtimeConfigOnDisk
    val uiPresetStore                      = runtimeUiPresetStore
    val windowSizeProvider                 = runtimeWindowSizeProvider
    val renderCaches                       = runtimeRenderCaches
    override val windowFullScreen          = runtimeWindowFullScreen
    override val windowFrame               = runtimeWindowFrame

  private val effectEditorPort: EffectEditorPort = new EffectEditorPort:
    def enqueueEvent(event: Event): IO[Unit]                         = operations.enqueueEvent(event)
    override def ensureOnDispatcher(write: IO[Unit]): IO[Unit]       = operations.dispatcher.ensureOn(write)
    def commitTransition(transition: AppState => AppState): IO[Unit] = modelCommit.commitTransition(transition)
    def commitTransitionReturning[A](transition: AppState => (AppState, A)): IO[A] =
      modelCommit.commitTransitionReturning(transition)
    def updateModelValidated(transition: Model => Option[Model]): IO[Unit] =
      modelCommit.updateValidated(transition)
    def scheduleDocumentAnalysis(): IO[Unit]                     = operations.scheduleDocumentAnalysis()
    def scheduleFindSearch(request: FindSearchRequest): IO[Unit] = operations.scheduleFindSearch(request)
    override def spellingSuggestions: String => IO[List[String]] = operations.spellingSuggestions
    def submitEffect(lane: Lane.Keyed, job: IO[Unit]): IO[Unit]  = operations.submitEffect(lane, job)
    // Called from lane jobs, off the dispatcher, so events `onApplied` enqueues are replayed the way `executeCommand`
    // replays them. `applyResult` folds a result's undo boundary into its own commit (`ModelCommit.applyModelEffects`),
    // so only non-model effects (e.g. a project task's follow-up work) ever reach `effects.interpretEffect` here.
    def dispatchEffectResult(result: EffectResult, onApplied: AppState => IO[Unit]): IO[Unit] =
      operations.dispatch(modelCommit.applyResult(result, onApplied, effects.interpretEffect)) >>
        drainPendingOperations

  private val versionHistoryBrowser = new VersionHistoryBrowser(
    modelCommit.currentState,
    effectEditorPort,
    modelCommit.commitTransition,
    versionKeeper,
    runtimeFileManager,
    operations.showNotice,
    runtimeLogger
  )

  // private[manager], not private: #1724 deleted the `panelManager`/`paneManager` records these backed, and none of
  // their methods (pinPanel, movePinnedPanel, loadDirectoryTree, createPane, switchToPane, ... -- see
  // `StateManagerTestFacade`) have a real production caller left, so they must not become new public `StateManager`
  // API purely for tests. `StateManagerTestFacade` (same package) reaches them via `StateManager.composition` instead.
  private[manager] val surfaces =
    new StateManagerSurfaceCapability(logger, operations, modelCommit)

  private[manager] val editor = new StateManagerEditorCapability(
    modelCommit,
    operations
  )

  private val workflow = new StateManagerWorkflowCapability(
    modelCommit,
    runtimeQuitSignal,
    runtimeLogger,
    runtimeFileDialog,
    runtimeFileManager,
    runtimeSessionPersistence,
    sessionManager,
    operations,
    effectEditorPort,
    filePersistence,
    restarter
  )

  private val effectSurfacePort: EffectSurfacePort = new EffectSurfacePort:
    def showPeek(content: PeekContent, at: CursorPosition): IO[Unit] = surfaces.showPeek(content, at)
    def showModal(modal: Modal): IO[Unit]                            = surfaces.showModal(modal)
    def showNotice(notice: Notice): IO[Unit]                         = operations.showNotice(notice)
    def pinPanel(content: PanelContent, position: PanelPosition, size: Int): IO[Unit] =
      surfaces.pinPanel(content, position, size)
    def pinOrUpdateTerminalPanel(text: String, position: PanelPosition, size: Int): IO[Unit] =
      surfaces.pinOrUpdateTerminalPanel(text, position, size)
    def unpinPanel(target: PanelTarget): IO[Unit]          = surfaces.unpinPanel(target)
    def expandPinnedPanel(target: PanelTarget): IO[Unit]   = surfaces.expandPinnedPanel(target)
    def collapseExpandedPanel(): IO[Unit]                  = surfaces.collapseExpandedPanel()
    def switchToPinnedPanel(target: PanelTarget): IO[Unit] = surfaces.switchToPinnedPanel(target)
    def resizePinnedPanel(target: PanelTarget, newSize: Int): IO[Unit] =
      surfaces.resizePinnedPanel(target, newSize)

  private val effectFilePort: EffectFilePort = new EffectFilePort:
    val fileDialog  = runtimeFileDialog
    val fileManager = runtimeFileManager
    def submitSave(bufferId: BufferId, onFailure: Throwable => IO[Unit]): IO[Unit] =
      filePersistence.submitSave(bufferId, onFailure)
    def saveBufferAs(bufferId: BufferId, path: Path): IO[Unit] = filePersistence.saveBufferAs(bufferId, path)
    def reloadBuffer(bufferId: BufferId): IO[Unit]             = filePersistence.reloadBuffer(bufferId)
    def afterKeepingUnsaved(bufferId: BufferId, reason: com.serenity.session.DiscardReason)(
      discard: IO[Unit]
    ): IO[Unit] =
      filePersistence.afterKeepingUnsaved(bufferId, reason)(discard)
    def recoverDiscardedText(copyId: Option[String]): IO[Unit]                = discardedTextRecovery.recover(copyId)
    def versionHistory(intent: com.serenity.command.VersionsIntent): IO[Unit] = versionHistoryBrowser.handle(intent)
    def forceSaveExistingBuffer(bufferId: BufferId): IO[Unit] = filePersistence.forceSaveExistingBuffer(bufferId)
    def loadFile(path: Path): IO[Unit]                        = filePersistence.loadFile(path)
    def openFileAtLine(path: Path, line: Int): IO[Unit]       = filePersistence.openFileAtLine(path, line)
    override val urlOpener                                    = runtimeUrlOpener
    def openFromExplorer(path: Path, preview: Boolean): IO[Unit] =
      filePersistence.openFromExplorer(path, preview)
    def openFile(path: Path): IO[Unit] = filePersistence.openFile(path)
    def openFromDialog(dialog: com.serenity.io.FileDialog, unavailable: IO[Unit]): IO[Unit] =
      filePersistence.openFromDialog(dialog, unavailable)
    def openFolderFromDialog(
      dialog: com.serenity.io.FileDialog,
      openFolder: Path => IO[Unit],
      unavailable: IO[Unit]
    ): IO[Unit] =
      filePersistence.openFolderFromDialog(dialog, openFolder, unavailable)
    def openFileOrFolderFromDialog(
      dialog: com.serenity.io.FileDialog,
      openFolder: Path => IO[Unit],
      unavailable: IO[Unit]
    ): IO[Unit] =
      filePersistence.openFileOrFolderFromDialog(dialog, openFolder, unavailable)
    def isSaving(path: Path): IO[Boolean] = filePersistence.isSaving(path)

  private val effectSessionPort: EffectSessionPort = new EffectSessionPort:
    val sessionPersistence = runtimeSessionPersistence
    def saveSession(): IO[Unit] =
      modelCommit.currentState
        .flatMap { state =>
          sessionManager.saveSession(state, persistUnsavedBuffers = true) >>
            runtimeLogger.info("[SESSION] Session saved")
        }
        .handleErrorWith(error =>
          runtimeLogger.error(error)("[SESSION] Saving the session failed") >>
            operations.showNotice(FileFailureNotice.sessionSaveFailed(error))
        )
    def loadSession(): IO[Option[AppState]] = sessionManager.loadSession()
    def clearSession(): IO[Unit]            = sessionManager.clearSession()

  private val effectModalWorkflowPort: EffectModalWorkflowPort = new EffectModalWorkflowPort:
    def clearCloseActions(state: AppState): AppState = workflow.clearCloseActions(state)
    def beginCloseAction(scope: CloseScope, state: AppState): IO[Unit] =
      workflow.beginCloseAction(scope, state)
    def showSaveAsWorkflow(state: AppState, bufferId: BufferId, statusMessage: String): IO[Unit] =
      workflow.showSaveAsWorkflow(state, bufferId, statusMessage)
    def openFileWorkflowModal(mode: FileWorkflowMode, state: AppState): IO[Unit] =
      workflow.openFileWorkflowModal(mode, state)
    def requestSaveAsFileDialog(state: AppState, bufferIdOverride: Option[BufferId]): IO[Unit] =
      workflow.requestSaveAsFileDialog(state, bufferIdOverride)
    def refreshFileWorkflowEffect(surfaceId: SurfaceId): IO[Unit] =
      workflow.refreshFileWorkflowEffect(surfaceId)
    def submitFileWorkflowEffect(surfaceId: SurfaceId): IO[Unit] =
      workflow.submitFileWorkflowEffect(surfaceId)
    def openFileWorkflowAsProjectRootEffect(surfaceId: SurfaceId, openProjectRoot: Path => IO[Unit]): IO[Unit] =
      workflow.openFileWorkflowAsProjectRootEffect(surfaceId, openProjectRoot)
    def submitReplaceWorkflowEffect(surfaceId: SurfaceId): IO[Unit] =
      workflow.submitReplaceWorkflowEffect(surfaceId)
    def resolveClose(choice: CloseWorkflowChoice): IO[Unit] =
      workflow.resolveClose(choice)
    def openReloadConflictModal(bufferId: BufferId, bufferLabel: String): IO[Unit] =
      workflow.openReloadConflictModal(bufferId, bufferLabel)
    def createFileWorkflowDirectoriesEffect(surfaceId: SurfaceId): IO[Unit] =
      workflow.createFileWorkflowDirectoriesEffect(surfaceId)
    def restoreSessionIntoCurrentViewport(restoredState: AppState, currentState: AppState): AppState =
      workflow.restoreSessionIntoCurrentViewport(restoredState, currentState)
    def createStartupSession(): IO[Unit]                        = workflow.createStartupSession()
    def leaveStartPage(): IO[Unit]                              = workflow.leaveStartPage()
    def restoreStartupSession(): IO[Unit]                       = workflow.restoreStartupSession()
    def activeEditorBufferId(state: AppState): Option[BufferId] = workflow.activeEditorBufferId(state)
    def openSaveSessionAsPrompt(state: AppState): IO[Unit]      = workflow.openSaveSessionAsPrompt()
    def openSessionPicker(state: AppState, purpose: SessionListPurpose): IO[Unit] =
      workflow.openSessionPicker(purpose)
    def submitSessionNamePromptEffect(surfaceId: SurfaceId): IO[Unit] =
      workflow.submitSessionNamePromptEffect(surfaceId)
    def openNamedSession(sessionId: SessionId, state: AppState): IO[Unit] =
      workflow.openNamedSession(sessionId, state)
    def openRenameSessionPrompt(sessionId: SessionId, currentName: String): IO[Unit] =
      workflow.openRenameSessionPrompt(sessionId, currentName)
    def openFileFinder: IO[Unit] = workflow.openFileFinder
    def refreshPickerEffect(surfaceId: SurfaceId, query: String): IO[Unit] =
      workflow.refreshPickerEffect(surfaceId, query)

  private val effects = new StateManagerEffectHandlers(
    effectRuntimePort,
    effectEditorPort,
    effectSurfacePort,
    effectFilePort,
    effectSessionPort,
    effectModalWorkflowPort,
    appearanceDetector
  )

  private val eventStatePort: EventStatePort =
    new EventStatePort:
      val logger              = runtimeLogger
      val mouseTargetCacheRef = runtimeMouseTargetCacheRef
      val authoritativeScene  = runtimeRenderCaches.authoritativeScene

  private val eventEffectPort: EventEffectPort = EventEffectPort(
    interpretEffect = effects.interpretEffect,
    interpretCommand = effects.interpretCommand
  )

  private val eventWorkflowPort: EventWorkflowPort =
    new EventWorkflowPort:
      def beginCloseAction(scope: CloseScope, state: AppState): IO[Unit] =
        workflow.beginCloseAction(scope, state)

  private[manager] val events =
    new StateManagerEventPipeline(
      eventStatePort,
      eventEffectPort,
      eventWorkflowPort,
      runtimeUiPresetStore,
      effects.updateConfig,
      surfaces.resizePinnedPanel,
      operations,
      undoRecording,
      keyClock = keyClock
    )

  private[manager] val viewport =
    new StateManagerViewportCapability(modelCommit, logger)

  private val files = new StateManagerFileCapability(
    modelCommit.currentState,
    editor.updateStateValidated,
    effects,
    events.dispatch,
    filePersistence.openFile,
    operations.refreshDictionaryFingerprints(),
    operations.dictionaryWatchDirectories,
    operations.explorerWatchDirectories,
    operations.markExplorerDirectoriesStale,
    effects.configWatch,
    autoSave
  )

  // PaneManager's/PanelManager's methods are excluded from the facade export (#1017/#1724): they have no real
  // production caller left, so `StateManagerTestFacade` (same package) reaches them through `StateManager.composition`
  // instead of them becoming new public `StateManager` API purely for tests.
  export editor.{createPane as _, switchToPane as _, getTabOrder as _, *}
  export events.applyEvent
  export files.*
  export viewport.{handleViewportResize as _, *}

  val lspEffectSource: LspEffectSource = LspEffectSource(
    lspEffectStream = lspEffectStream,
    notices = LspNotices(operations.showNotice, operations.withdrawPrompt)
  )

  private def lspEffectStream: Stream[IO, LspEffect] =
    lspQueue.stream
      .interruptWhen(Stream.eval(quitSignal.get).as(true))

  /** Runs the command on the dispatcher, as a command an event triggers runs (#3240), then returns once the lane work
    * it started has settled; the dispatcher is free while that work runs.
    */
  private[manager] def executeCommand(command: com.serenity.command.Command): IO[Unit] =
    events.dispatch(modelCommit.currentState.flatMap(state => effects.interpretCommand(command, state))) >>
      operations.awaitEffects

  /** The whole batch is one dispatch, so no other writer lands between its events, nor reads a typed run's keys before
    * the run is centred.
    */
  private[manager] def dispatchEventBatch[A](
    inputs: List[A],
    steps: EventBatchSteps[A],
    published: EventBatch[A] => IO[Unit]
  ): IO[EventBatch[A]] =
    operations.dispatch(
      operations.unobserved(
        EventBatch.applying(
          inputs,
          steps,
          modelCommit.model,
          events.applyEventOnDispatcher,
          TypedRuns(
            events.typedRunStep,
            events.commitTypedRun(_, _, _, steps.stages),
            TypedRuns.MaxKeys,
            events.keyClock
          ),
          published
        )
      )
    )

  private def drainPendingOperations: IO[Unit] =
    operations.takeOperations.flatMap {
      case Nil => IO.unit
      case pendingOperations =>
        pendingOperations.traverse_ {
          case StateManagerOperation.Event(event) => events.applyEvent(event)
        } >> drainPendingOperations
    }

  private[manager] def runSurfaceOperation(operation: IO[Unit]): IO[Unit] =
    operation >> drainPendingOperations

  def scheduleDocumentAnalysis(): IO[Unit]                  = events.scheduleDocumentAnalysis()
  def ensureCommandRunnerSurface(state: AppState): AppState = operations.ensureCommandRunnerSurface(state)
  def interpretEffect(effect: com.serenity.state.reducers.AppEffect): IO[Unit] =
    effects.interpretEffect(effect) >> drainPendingOperations
  def interpretCommand(command: com.serenity.command.Command, state: AppState): IO[Unit] =
    effects.interpretCommand(command, state) >> drainPendingOperations
  def directLoadFileEffect(path: Path): IO[Unit]     = effects.directLoadFileEffect(path)
  def saveBufferEffect(bufferId: BufferId): IO[Unit] = effects.saveBufferEffect(bufferId)
  def saveBufferAsEffect(bufferId: BufferId, path: Path): IO[Unit] =
    effects.saveBufferAsEffect(bufferId, path)
  def clearCloseActions(state: AppState): AppState                 = workflow.clearCloseActions(state)
  def updateFontConfig(update: FontConfig => FontConfig): IO[Unit] = effects.updateFontConfig(update)

  def updateConfig(
    update: com.serenity.config.AppConfig => com.serenity.config.AppConfig
  ): IO[com.serenity.config.AppConfig] = effects.updateConfig(update)

  def beginCloseAction(scope: CloseScope, state: AppState): IO[Unit] =
    workflow.beginCloseAction(scope, state)
  def requestSaveAsFileDialog(state: AppState, bufferIdOverride: Option[BufferId]): IO[Unit] =
    workflow.requestSaveAsFileDialog(state, bufferIdOverride)
  def refreshFileWorkflowEffect(surfaceId: SurfaceId): IO[Unit] =
    workflow.refreshFileWorkflowEffect(surfaceId)
  def submitFileWorkflowEffect(surfaceId: SurfaceId): IO[Unit] =
    workflow.submitFileWorkflowEffect(surfaceId)
  def submitReplaceWorkflowEffect(surfaceId: SurfaceId): IO[Unit] =
    workflow.submitReplaceWorkflowEffect(surfaceId)
  def resolveClose(choice: CloseWorkflowChoice): IO[Unit] =
    workflow.resolveClose(choice)
  def restoreSessionIntoCurrentViewport(restoredState: AppState, currentState: AppState): AppState =
    workflow.restoreSessionIntoCurrentViewport(restoredState, currentState)
  def createStartupSession(): IO[Unit]                        = workflow.createStartupSession()
  def restoreStartupSession(): IO[Unit]                       = workflow.restoreStartupSession()
  def activeEditorBufferId(state: AppState): Option[BufferId] = workflow.activeEditorBufferId(state)

  private def settled(effect: IO[Unit]): IO[Unit] = effect >> drainPendingOperations >> operations.awaitEffects

  def followSystemAppearance: IO[Unit] = settled(effects.followSystemAppearance)

  /** Not `settled`: the first frame waits for this, and draining every lane would hold it behind all startup work. */
  def followSystemAppearanceWithin(bound: scala.concurrent.duration.FiniteDuration): IO[Unit] =
    effects.followSystemAppearanceWithin(bound) >> drainPendingOperations

  val sessionService: SessionService = SessionService(loadSession = loadSession)

  private def loadSession: IO[Option[AppState]] =
    sessionManager.loadSession()

  val sessionStartupInfo: SessionStartupInfo = SessionStartupInfo(
    currentSessionThemeName = sessionManager.currentSessionThemeName,
    sessionExists = sessionManager.sessionExists,
    setAsideUnreadableSession = sessionManager.setAsideUnreadableCurrentSession(),
    lastSession = sessionManager.loadSession(),
    openLastSession = workflow.restoreStartupSession(),
    startPageSummary = sessionManager.currentSessionSummary
  )

  val runtimeLifecycle: RuntimeLifecycle = RuntimeLifecycle(
    // Quitting lets queued persistence finish before the runtime tears down (see `shutdownEffects`).
    awaitQuit = quitSignal.get >> operations.shutdownEffects(),
    awaitShutDown = quitSignal.get >> operations.awaitEffectsShutDown,
    requestQuit = workflow.requestQuit,
    awaitEffects = operations.awaitEffects,
    forceQuit = forceQuit,
    intervalSaveStream = intervalSaveStream,
    observeCommits = operations.observeCommits,
    framePresented = operations.firstSight.presentation.presented,
    followScreen = operations.shownState.follow
  )

  // Shutting the effects down also cancels a running project task, destroying its process.
  private def forceQuit: IO[Unit] =
    operations.shutdownEffects() >> modelCommit.currentState.flatMap { state =>
      ShutdownTrace.step("session save on close")(
        sessionPersistence
          .onAppClose(clearCloseActions(state))
          .handleErrorWith(error => logger.error(error)("[SESSION] Failed to save session during forced quit"))
      )(using logger) >>
        quitSignal.complete(()).attempt.void
    }

  private def intervalSaveStream: Stream[IO, Unit] =
    policy.saveInterval match
      case None => Stream.empty
      case Some(interval) =>
        Stream
          .fixedRate[IO](interval)
          .interruptWhen(Stream.eval(quitSignal.get).as(true))
          .evalMap(_ =>
            modelCommit.currentState.flatMap(
              sessionPersistence.maybeSaveSession(_, com.serenity.session.SessionSaveTrigger.Interval)
            )
          )
