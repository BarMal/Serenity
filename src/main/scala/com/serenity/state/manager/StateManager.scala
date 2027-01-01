package com.serenity.state.manager

import java.nio.file.{Files, Path}

import scala.annotation.unused

import cats.effect.*
import com.serenity.command.{Command, CommandRunner, CommandSurfaceItem}
import com.serenity.config.{AppConfig, PreferredWindowSize}
import com.serenity.io.FileDialog
import com.serenity.keystroke.events.Event
import com.serenity.lsp.{LspEffect, LspNotices}
import com.serenity.rope.Balance
import com.serenity.session.{
  RevisionHistory,
  SessionDecodes,
  SessionManager,
  SessionSaveTrigger,
  SessionSummary,
  UnreadableSession,
  VersionKeeper
}
import com.serenity.spellcheck.DictionaryCache
import com.serenity.state.models.*
import com.serenity.state.undo.UndoState
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.layout.{TextMeasurer, WrappedLineCache}
import com.serenity.ui.presets.UiPresetStore
import com.serenity.ui.renderer.{BackendCaches, CacheSlots}
import com.serenity.ui.theme.appearance.OsAppearanceDetector
import com.serenity.ui.theme.config.AppThemeManager
import fs2.Stream
import org.typelevel.log4cats.{Logger, LoggerFactory, LoggerName}

trait EventApplier:
  def applyEvent(event: Event): IO[Unit]

trait StateReader:
  def getCurrentState: IO[AppState]

  /** One consistent snapshot of everything the dispatcher owns: use it wherever app state and undo history are read
    * together, since two separate reads can straddle a write.
    */
  def getModel: IO[Model]

trait StateUpdater:

  /** The result is checked by `AppStateValidation` before it commits -- an update that would leave the state invalid is
    * rejected and the state before the call is kept instead (#1183).
    */
  def updateStateValidated(update: AppState => AppState): IO[Unit]

/** The hot-path state engine: reading, mutating, and applying events to `AppState`.
  *
  * Deliberately a cohesive trait, NOT a capability record (#1017). `getCurrentState`/`getModel` are read on the
  * per-frame render path (`AppRuntime.fastRenderPhase`), which #1017's acceptance criteria carve out from record
  * conversion exactly as they do `RenderSurface` -- a trait method at a monomorphic call site stays JIT-inlinable where
  * a record's function field would not. The three capabilities remain as sub-traits so narrow consumers can still
  * depend on exactly what they use (`RenderController` on `EventApplier`, `ClipboardEventSync` on `StateReader`/
  * `StateUpdater`); `StateEngine` names their union so the hot core is a single first-class type rather than an
  * anonymous intersection. This is the record-of-records epic's one deliberate hot-core exception.
  */
trait StateEngine extends StateReader, StateUpdater, EventApplier:

  /** Applies `inputs` in order and reports the models either side of them. This default dispatches each event on its
    * own; `StateManager` applies the whole batch in one dispatch whose commits the commit observer never sees, so the
    * caller diffs `before` and `after` once instead. `published` runs once the batch is applied and before the
    * follow-up work of the typed run that ends it, which draws nothing: what it publishes reaches the frame first.
    */
  def applyEventBatch[A](
    inputs: List[A],
    steps: EventBatchSteps[A],
    published: EventBatch[A] => IO[Unit] = (_: EventBatch[A]) => IO.unit
  ): IO[EventBatch[A]] =
    EventBatch.applying(inputs, steps, getModel, applyEvent, published = published)

enum QuitOutcome:
  case Completed, Abandoned

/** Owns application shutdown and periodic session persistence.
  *
  * A capability record per #1017 -- see `FileService` below for the shape rationale. `StateManager` holds one of these
  * as a field instead of mixing this trait in directly. `awaitQuit` and `intervalSaveStream` hold their descriptions
  * directly (same as `LspEffectSource.lspEffectStream`); `forceQuit` does too, since every call site invokes it
  * immediately rather than passing the unapplied function around, so a plain `IO[Unit]` field (not `() => IO[Unit]`)
  * matches how it's actually used despite the trait's empty-parens method having declared it as a `def`.
  */
final case class RuntimeLifecycle(
    awaitQuit: IO[Unit],
    /** Completes once a quit is confirmed and the effects have shut down, asking for neither: what the runtime's loops
      * stop on, so a loop cancelled when it stops is never a caller of the shutdown (#3133).
      */
    awaitShutDown: IO[Unit],
    /** Runs the same orderly quit as the quit hotkey -- unsaved-changes prompt included -- and answers once it has
      * either finished or been called off, so a caller outside the editor knows which.
      */
    requestQuit: IO[QuitOutcome],
    forceQuit: IO[Unit],
    intervalSaveStream: Stream[IO, Unit],
    /** Completes once lane work accepted so far (config/preset writes, searches) and the results it hands back have
      * settled. Event dispatch returns without waiting for that work, so this is the point to observe it.
      */
    awaitEffects: IO[Unit],
    /** Registers the one observer of committed state changes -- input, effect results and background work alike --
      * given the states before and after each commit. Render-loop animation ticks are not reported.
      */
    observeCommits: ((AppState, AppState) => IO[Unit]) => IO[Unit],
    /** Tells the state manager a frame showing the model at this many commits, or a later one, is on screen (#3225). */
    framePresented: Long => IO[Unit],
    /** Registers where to read the state the frame on screen was drawn from, which clicks aim at (#3297). */
    followScreen: IO[Option[AppState]] => IO[Unit]
)

/** Supplies effects for the language-server interpreter.
  *
  * A `StateManager` capability-record slice (see #1017): a case class holding the stream description directly instead
  * of a trait mixed into `StateManager`.
  */
final case class LspEffectSource(lspEffectStream: Stream[IO, LspEffect], notices: LspNotices)

/** Reads persisted session metadata needed before startup restoration.
  *
  * A cold capability expressed as a record of functions rather than a trait -- see #1017 and `FileService` below for
  * the shape rationale. `StateManager` holds one of these as a field (a "record of records") instead of mixing this
  * trait in directly.
  */
final case class SessionStartupInfo(
    currentSessionThemeName: IO[Option[String]],
    sessionExists: IO[Boolean],
    setAsideUnreadableSession: IO[Option[UnreadableSession]] = IO.none,
    // The saved session, and opening it as the start page's resume action does, for a launch that opens it
    // directly (#2422).
    lastSession: IO[Option[AppState]] = IO.none,
    openLastSession: IO[Unit] = IO.unit,
    // What the start page shows about the saved session, read without restoring it (#2422).
    startPageSummary: IO[Option[SessionSummary]] = IO.none
)

/** Opens a file into editor state, or a folder as the Explorer root.
  *
  * A capability record per #1017 -- see `FileService` below for the shape rationale. `StateManager` holds one of these
  * as a field instead of mixing this trait in directly.
  */
final case class FileOpener(openFile: Path => IO[Unit], openFolder: Path => IO[Unit])

/** Reads the persisted editor session.
  *
  * A capability record per #1017 -- see `FileService` below for the shape rationale. `StateManager` holds one of these
  * as a field instead of mixing this trait in directly.
  */
final case class SessionService(loadSession: IO[Option[AppState]])

/** Saves buffers and watches their files for changes made outside the editor.
  *
  * A capability record per #1017: a case class of functions rather than a trait, one of `StateManager`'s "record of
  * records" slices from its original 18-trait facade -- `StateManager` holds one of these as a field instead of mixing
  * this trait in directly.
  */
final case class FileService(
    saveBuffer: BufferId => IO[Unit],
    saveBufferAs: (BufferId, Path) => IO[Unit],
    // #1623: re-checks the focused buffer's on-disk revision on window focus-gain, called from AppRuntime's focus
    // callback -- see StateManagerEffectHandlers.resolveExternalRevisionEffect for the reload-or-prompt logic.
    checkExternalChangesOnFocus: IO[Unit],
    // #1623: the background counterpart -- AppRuntime's FileChangeWatcher loop calls openBufferPaths whenever a commit
    // may have changed its watched directory set, then checkBufferForExternalChanges for whichever buffers' files the
    // watcher saw change.
    openBufferPaths: IO[Map[Path, BufferId]],
    checkBufferForExternalChanges: BufferId => IO[Unit],
    // #1691: the same FileChangeWatcher loop also watches these directories (re-derived from the current
    // spell-check config with the rest of the set) and calls refreshDictionaryFingerprints when it sees a change
    // under one of them, so an on-disk dictionary edit invalidates StateManagerOperationBoundary's fingerprint cache
    // in real time rather than only on window focus-gain.
    dictionaryWatchDirectories: IO[Set[Path]],
    refreshDictionaryFingerprints: IO[Unit],
    // The directories docked explorers show, and a way to have them re-listed after a change made outside the editor.
    explorerWatchDirectories: IO[Set[Path]],
    markExplorerDirectoriesStale: Set[Path] => IO[Unit],
    // #1934: the config file the same loop watches, absent when this session keeps no config file.
    configWatch: Option[ConfigFileWatch],
    // #1992: AppRuntime's focus callback calls this when the window loses focus, for the auto-save modes that write
    // then; it does nothing under the others.
    autoSaveOnWindowFocusLost: IO[Unit]
)

trait StateManager extends StateEngine:
  def sessionStartupInfo: SessionStartupInfo
  def lspEffectSource: LspEffectSource
  def runtimeLifecycle: RuntimeLifecycle
  def sessionService: SessionService
  def fileOpener: FileOpener
  def fileService: FileService

  /** Switches theme to match the OS appearance when `theme.follow_system` is on; returns once the switch has settled.
    */
  def followSystemAppearance: IO[Unit]

  def followSystemAppearanceWithin(bound: scala.concurrent.duration.FiniteDuration): IO[Unit]

  /** The instance-scoped render/mouse-hit-testing cache bundle for this manager (issue #1677): threaded down through
    * [[com.serenity.ui.renderer.RenderContext]] to every render entry point, and via [[EventStatePort]] to every
    * mouse-hit-testing capability, so nothing in the render/hit-testing call graph reaches a JVM-wide singleton cache.
    * `AppRuntime` reads this once (after building the manager) and threads it into the render-loop callbacks it drives.
    */
  def renderCaches: RenderCaches

  /** Not part of `StateManager`'s production API: #1724 deleted the `paneManager`/`panelManager` records whose methods
    * (`pinPanel`, `movePinnedPanel`, `loadDirectoryTree`, `createPane`, `switchToPane`, ...) have no real production
    * caller left, so they must not become new public `StateManager` methods purely to satisfy tests. `private[manager]`
    * keeps this reachable only from `StateManagerTestFacade` (same package), which rebuilds those methods as test-scope
    * extensions over the underlying capabilities this exposes.
    */
  private[manager] def composition: StateManagerComposition

  /** The effect lanes and dispatcher, package-private like [[composition]], so specs can occupy a lane. */
  private[manager] def operations: StateManagerOperationBoundary

  /** Runs a `Command` directly, bypassing the palette's UI wiring -- a test-harness concern (#1724), not a production
    * capability: nothing outside `state.manager` calls this, so it stays package-private rather than a record field
    * (`CommandExecutor`, deleted in #1724) on the public façade. `StateManagerTestFacade.executeCommand` reaches it for
    * specs.
    */
  private[manager] def executeCommand(command: Command): IO[Unit]

object StateManager:

  /** Names a directory the test build owns and removes after the run; each `StateManager` made without an explicit
    * session root gets its own folder inside it, so a suite never touches the user's real session.
    */
  private val TestTempRootProperty = "serenity.test.tempRoot"

  private[manager] def ephemeralSessionRoot(tempRoot: Option[Path]): IO[Option[Path]] =
    tempRoot.fold(IO.pure(Option.empty[Path]))(root =>
      IO.blocking(Some(Files.createTempDirectory(root, "serenity-state-manager-test")))
    )

  private def resolveSessionRootOverride(sessionRootOverride: Option[Path]): IO[Option[Path]] =
    sessionRootOverride match
      case some @ Some(_) => IO.pure(some)
      case None           => ephemeralSessionRoot(sys.props.get(TestTempRootProperty).map(Path.of(_)))

  def apply(
    @unused parentLogger: Logger[IO],
    policy: SessionManager.SessionPolicy = SessionManager.SessionPolicy(),
    onFontConfigChanged: FontConfig => IO[Unit] = _ => IO.unit,
    endInputMethodComposition: IO[Unit] = IO.unit,
    sessionRootOverride: Option[Path] = None,
    initialConfig: AppConfig = AppConfig.default,
    configPersistencePath: Option[Path] = None,
    uiPresetStore: UiPresetStore = UiPresetStore.default,
    windowSizeProvider: IO[Option[PreferredWindowSize]] = IO.pure(None),
    onPreferredWindowSizeChanged: PreferredWindowSize => IO[Unit] = _ => IO.unit,
    fileDialog: Option[FileDialog] = None,
    projectTasksEnabled: Boolean = true,
    restarter: Option[RestartMode => IO[Unit]] = None,
    dictionaryCache: DictionaryCache = DictionaryCache(),
    // Runs on the analysis lane ahead of each document analysis; a spec can make one slow to start.
    beforeDocumentAnalysisJob: IO[Unit] = IO.unit,
    appearanceDetector: OsAppearanceDetector = OsAppearanceDetector.system,
    scrollCounting: ScrollCounting = ScrollCounting.Inline,
    layoutMeasurerFor: BackendCaches => Option[TextMeasurer] = _ => None,
    sharedBackendCaches: CacheSlots = new CacheSlots,
    wrapAhead: WrappedLineCache => WrapAhead = _ => WrapAhead.none,
    // Off unless asked for: a frontend that draws frames turns it on (`ScenePrefetch.into`).
    scenePrefetch: RenderCaches => WrapAhead = _ => WrapAhead.none,
    sessionDecodes: SessionDecodes = SessionDecodes(),
    urlOpener: com.serenity.io.ExternalBrowser.Opener = com.serenity.io.ExternalBrowser.desktop,
    fullScreen: WindowFullScreen = WindowFullScreen.none,
    frame: WindowFrame = WindowFrame.none,
    // When debounced work (idle session save, analysis, search, autosave delay) falls due; a spec can drive it by hand.
    delayClock: com.serenity.state.effects.DelayClock = com.serenity.state.effects.DelayClock.real,
    // When each typed key is stamped, for undo grouping and the typing quiet window; a spec can drive it by hand.
    keyClock: IO[scala.concurrent.duration.FiniteDuration] = IO.monotonic
  )(using Balance, LoggerFactory[IO]): Resource[IO, StateManager] =
    val themeManager = AppThemeManager.create
    val renderCaches =
      RenderCaches.create(
        initialConfig.surfaceConfig.rendererFrameStateCacheCapacity,
        scrollCounting,
        measurerFor = layoutMeasurerFor,
        sharedBackendCaches = sharedBackendCaches
      )
    val logger = LoggerFactory[IO].getLogger(using LoggerName("com.serenity.state.manager.StateManager"))
    def prepared(resolvedSessionRootOverride: Option[Path], versionKeeper: VersionKeeper) = for
      themeNames <- themeManager.listAvailableThemes.handleErrorWith(_ => IO.pure(Nil))
      initialState = AppState.initial(initialConfig)
      modelRef <- Ref.of[IO, Model](
        Model(
          app = initialState.copy(runtime =
            initialState.runtime
              .copy(
                themeDiscovery = initialState.runtime.themeDiscovery.copy(availableThemeNames = themeNames),
                anchorWraps = renderCaches.anchorWraps
              )
          ),
          undo = UndoState(maxUndoDepth = policy.maxUndoDepth)
        )
      )
      mouseTargetCacheRef <- Ref.of[IO, Option[MouseTargetCache]](None)
      themeNamesRef       <- Ref.of[IO, List[String]](themeNames)
      quitSignal          <- Deferred[IO, Unit]
      lspQueue            <- LspEffectQueue.create
      runtime = StateManagerRuntime.create(
        modelRef = modelRef,
        themeNamesRef = themeNamesRef,
        quitSignal = quitSignal,
        logger = logger,
        policy = policy,
        sessionRootOverride = resolvedSessionRootOverride,
        themeManager = themeManager,
        lspQueue = lspQueue,
        mouseTargetCacheRef = mouseTargetCacheRef,
        onFontConfigChanged = onFontConfigChanged,
        endInputMethodComposition = endInputMethodComposition,
        configPersistencePath = configPersistencePath,
        configOnDisk = configPersistencePath.map(_ => initialConfig),
        uiPresetStore = uiPresetStore,
        windowSizeProvider = windowSizeProvider,
        onPreferredWindowSizeChanged = onPreferredWindowSizeChanged,
        fileDialog = fileDialog,
        renderCaches = renderCaches,
        projectTasksEnabled = projectTasksEnabled,
        restarter = restarter,
        dictionaryCache = dictionaryCache,
        appearanceDetector = appearanceDetector,
        sessionDecodes = sessionDecodes,
        urlOpener = urlOpener,
        windowFullScreen = fullScreen,
        windowFrame = frame,
        versionKeeper = versionKeeper,
        delayClock = delayClock,
        keyClock = keyClock
      )
    yield runtime
    for
      resolvedSessionRootOverride <- Resource.eval(resolveSessionRootOverride(sessionRootOverride))
      sessionRoot = resolvedSessionRootOverride.getOrElse(SessionManager.defaultSessionRoot())
      versionKeeper <- VersionKeeper.resource(
        RevisionHistory.create(sessionRoot.resolve(RevisionHistory.DirectoryName), logger),
        logger
      )
      runtime <- Resource.eval(prepared(resolvedSessionRootOverride, versionKeeper))
      manager <- fromRuntime(
        runtime,
        WrapAhead.both(wrapAhead(runtime.renderCaches.wrappedLines), scenePrefetch(runtime.renderCaches)),
        beforeDocumentAnalysisJob
      )
    yield manager

  /** Assembles a state manager over an already-built runtime -- the seam specs use to substitute infrastructure such as
    * a gated `FileManager`.
    */
  private[manager] def fromRuntime(
    runtime: StateManagerRuntime,
    wrapAhead: WrapAhead = WrapAhead.none,
    beforeDocumentAnalysisJob: IO[Unit] = IO.unit
  )(using Balance): Resource[IO, StateManager] =
    StateManagerOperationBoundary
      .create(
        runtime.modelRef,
        runtime.logger,
        listDirectory = StateManagerOperationBoundary.explorerListing(runtime.fileManager.listDirectory),
        wrapCache = runtime.renderCaches.wrappedLines,
        editIdleSessionSave = runtime.policy.saveOnEditIdle.map(idle =>
          EditIdleSessionSave(
            idle,
            runtime.policy.saveOnEditIdleMaxWait,
            runtime.sessionPersistence.maybeSaveSession(_, SessionSaveTrigger.EditIdle)
          )
        ),
        announceClosedDocuments = LspDocumentSync.announceClosed(runtime.lspQueue),
        forgetClosedBuffers = ClosedBufferRetention.forgetRenderCaches(runtime.renderCaches),
        announceModeChange = ModeTransition.announceLsp(runtime.lspQueue),
        dictionaryCache = runtime.dictionaryCache,
        beforeDocumentAnalysisJob = beforeDocumentAnalysisJob,
        wrapAhead = wrapAhead,
        delayClock = runtime.delayClock
      )
      .evalMap { operations =>
        val manager = new StateManagerImpl(runtime, operations)
        (operations.installAutoSave(manager.composition.autoSave.saveBuffer) >>
          operations.installRunnerOpenedLoads(manager.composition.events.requestRunnerLoads)).as(manager)
      }

  def describeCommandRunnerEvent(event: Event, runner: CommandRunner): String =
    // issue #931: category tabs (and the `activeCategory` field they drove) are retired, so this no longer names a
    // category -- just whether there's a live search.
    val modePart =
      if runner.searchTerm.isEmpty then "mode=browse" else "mode=search"
    val selectedPart =
      runner.selectedItem match
        case Some(CommandSurfaceItem.CommandItem(command, _)) => s"selected=command:${command.name}"
        case Some(option: CommandSurfaceItem.OptionItem)      => s"selected=option:${option.id}"
        case Some(toggle: CommandSurfaceItem.ToggleItem)      => s"selected=toggle:${toggle.id}"
        case Some(item: CommandSurfaceItem.InputItem)         => s"selected=input:${item.id}"
        case Some(item: CommandSurfaceItem.SettingSearchItem) => s"selected=setting:${item.targetItemId}"
        case Some(group: CommandSurfaceItem.GroupItem)        => s"selected=group:${group.id}"
        case None                                             => "selected=none"

    s"event=${structuralName(event)} $modePart $selectedPart"

  def describeCommandExecution(command: Command): String =
    s"command=${command.name} category=${command.category} intent=${structuralName(command.intent)}"

  /** Structural, non-sensitive name for a domain event or command intent: the chain of case names down to (but never
    * including) any leaf payload. Recursion is restricted to our own sealed hierarchies (`com.serenity` types) so it
    * can never descend into a `String`, `Path`, `List`, or other free-form user-supplied value - those always stop the
    * walk at their enclosing case name. This keeps rolling logs identifying *what* happened without ever capturing
    * typed characters, search text, comments, dictionary words/paths, preset names, or key bindings.
    */
  private def structuralName(value: Any): String =
    value match
      case p: Product if p.productArity == 1 =>
        p.productElement(0) match
          case nested: Product if nested.getClass.getName.startsWith("com.serenity") =>
            s"${p.productPrefix}(${structuralName(nested)})"
          case _ => p.productPrefix
      case p: Product => p.productPrefix
      case other      => other.getClass.getSimpleName

  private class StateManagerImpl(
      runtime: StateManagerRuntime,
      private[manager] val operations: StateManagerOperationBoundary
  )(using Balance)
      extends StateManager:

    private[manager] val composition = new StateManagerComposition(
      runtime.themeNamesRef,
      runtime.quitSignal,
      runtime.logger,
      runtime.policy,
      runtime.themeManager,
      runtime.lspQueue,
      runtime.mouseTargetCacheRef,
      runtime.onFontConfigChanged,
      runtime.endInputMethodComposition,
      runtime.configPersistencePath,
      runtime.uiPresetStore,
      runtime.windowSizeProvider,
      runtime.fileDialog,
      runtime.runProjectTask,
      runtime.fileManager,
      runtime.sessionManager,
      runtime.sessionPersistence,
      runtime.discardedCopies,
      runtime.renderCaches,
      operations,
      runtime.restarter,
      runtime.appearanceDetector,
      runtime.configOnDisk,
      runtime.urlOpener,
      runtime.windowFullScreen,
      runtime.windowFrame,
      runtime.versionKeeper,
      runtime.keyClock
    )

    export composition.*

    override def applyEventBatch[A](
      inputs: List[A],
      steps: EventBatchSteps[A],
      published: EventBatch[A] => IO[Unit]
    ): IO[EventBatch[A]] =
      composition.dispatchEventBatch(inputs, steps, published)
