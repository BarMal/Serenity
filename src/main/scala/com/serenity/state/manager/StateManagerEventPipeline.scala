package com.serenity.state.manager

import cats.syntax.foldable.*
import cats.syntax.traverse.*
import com.serenity.command.{CommandRegistry, CommandRunner}
import com.serenity.diagnostics.Trace
import com.serenity.keystroke.events.*
import com.serenity.project.ProjectPresence
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.components.*
import com.serenity.state.effects.Lane
import com.serenity.state.models.*
import com.serenity.state.reducers.*
import com.serenity.ui.layout.WrappedLineCache
import com.serenity.ui.presets.UiPresetStore

/** Routes resize transitions without depending on command, workflow, or runtime services. */
final private[manager] class ResizeEventHandler(
    reductions: ReductionCommit,
    wrapCache: WrappedLineCache = WrappedLineCache.Uncached
):

  def apply(event: ResizeEvent): cats.effect.IO[Unit] =
    reductions.commitReduced(EventPipelineTransitions.resized(event, _, wrapCache))

private[manager] object StateManagerEventPipeline:

  private def focusedBufferId(state: AppState): Option[BufferId] =
    state.persisted.focus match
      case Focus.EditorPane(paneId) => state.persisted.layout.editorPanes.get(paneId).flatMap(_.bufferId)
      case _                        => None

  /** The buffer(s) a single event dispatch could plausibly have changed: the focused buffer before dispatch, and the
    * focused buffer after (covering focus-snapping events like undo/redo). Every content-mutating reducer in this
    * codebase updates exactly one buffer per event -- always the one it's targeting via focus -- so checking these two
    * candidates instead of every open buffer is exhaustive, not a heuristic.
    */
  private[manager] def candidateLspBufferIds(previousState: AppState, currentState: AppState): Set[BufferId] =
    Set(focusedBufferId(previousState), focusedBufferId(currentState)).flatten

final private[manager] class StateManagerEventPipeline(
    state: EventStatePort,
    effects: EventEffectPort,
    workflow: EventWorkflowPort,
    uiPresetStore: UiPresetStore,
    updateConfig: (com.serenity.config.AppConfig => com.serenity.config.AppConfig) => cats.effect.IO[
      com.serenity.config.AppConfig
    ],
    resizePinnedPanel: (com.serenity.ui.layout.PanelTarget, Int) => cats.effect.IO[Unit],
    operations: StateManagerOperationBoundary,
    undoRecording: UndoRecording,
    detectProjectPresence: AppState => cats.effect.IO[ProjectPresence] = ProjectTaskStart.presence
)(using balance: com.serenity.rope.Balance):

  import state.*
  import workflow.*

  private val modelCommit = operations.modelCommit

  // The same cache the scene wraps with, so a keystroke and the frame that follows it measure each line once.
  private val wrappedLines = authoritativeScene.wrappedLines

  private val focusHandlers = new FocusHandlerRouting(wrappedLines)

  private def drainPendingOperations: cats.effect.IO[Unit] =
    operations.takeOperations.flatMap {
      case Nil => cats.effect.IO.unit
      case pendingOperations =>
        pendingOperations.traverse_ {
          // Already on the dispatcher: offering through the public `applyEvent` would queue behind this very dispatch
          // and deadlock waiting for it.
          case StateManagerOperation.Event(event) => applyEventOnDispatcher(event)
        } >> drainPendingOperations
    }

  private def interpretEffect(effect: AppEffect): cats.effect.IO[Unit] =
    effect match
      case AppEffect.Undo(UndoEffect.RecordBoundary(entry, grouping)) =>
        undoRecording.recordUndoBoundary(entry, grouping)
      case other =>
        effects.interpretEffect(other) >> drainPendingOperations

  private def interpretCommand(command: com.serenity.command.Command, state: AppState): cats.effect.IO[Unit] =
    effects.interpretCommand(command, state) >> drainPendingOperations

  // Called from lane jobs, off the dispatcher: the result is applied there, and what it enqueues replayed.
  private val lanePort = new EffectLanePort:
    def submitEffect(lane: Lane.Keyed, job: cats.effect.IO[Unit]): cats.effect.IO[Unit] =
      operations.submitEffect(lane, job)
    def dispatchEffectResult(result: EffectResult, onApplied: AppState => cats.effect.IO[Unit]): cats.effect.IO[Unit] =
      dispatch(modelCommit.applyResult(result, onApplied, effects.interpretEffect))

  private val commandRunnerLoads = new CommandRunnerOpeningLoads(uiPresetStore, detectProjectPresence, lanePort, logger)

  /** Every reducer the pipeline commits runs inside the write, on the state current then (#3240). */
  private val reductions: ReductionCommit = new ReductionCommit:
    def commitReduction[A](reduce: AppState => (ReducerResult, A)): cats.effect.IO[A] =
      modelCommit
        .updateValidatedReturning { model =>
          val (result, value) = reduce(model.app)
          if (result.state eq model.app) && result.effects.isEmpty then (None, (Nil, value))
          else (Some(EventPipelineTransitions.committed(model, result)), (result.effects, value))
        }
        .flatMap((effects, value) => effects.filterNot(ModelCommit.isModelEffect).traverse_(interpretEffect).as(value))

  private val resizeEvents = new ResizeEventHandler(reductions, wrappedLines)

  private val lspDocumentSync = new LspDocumentSync(
    LspDocumentSyncPort(
      currentState = modelCommit.currentState,
      interpretEffect = effects.interpretEffect,
      candidateLspBufferIds = StateManagerEventPipeline.candidateLspBufferIds
    )
  )

  private val editorMouseTargeting = new EditorMouseTargeting(
    EditorMouseTargetingPort(
      mouseTargetCacheRef = state.mouseTargetCacheRef,
      authoritativeScene = state.authoritativeScene
    )
  )

  private val modalMouseHitTesting = new ModalMouseHitTesting(
    ModalMouseHitTestingPort(reductions = reductions)
  )

  private val startupPageMouseHitTesting = new StartupPageMouseHitTesting(
    StartupPageMouseHitTestingPort(reductions = reductions)
  )

  private val editorContextMenuHitTesting = new EditorContextMenuHitTesting(
    EditorContextMenuHitTestingPort(
      reductions = reductions,
      resolveMouseTarget = editorMouseTargeting.resolveMouseTarget,
      spellingItems = (state, buffer, at) =>
        SpellChecker
          .misspellingAt(state, buffer, at)
          .traverse(found => operations.spellingSuggestions(found.word).map(SpellingMenu.items(found, _)))
          .map(_.getOrElse(Nil))
    )
  )

  private val contextualToolbarHitTesting = new ContextualToolbarHitTesting(
    ContextualToolbarHitTestingPort(
      reductions = reductions,
      authoritativeScene = state.authoritativeScene
    )
  )

  private val commandRunnerMouseHitTesting = new CommandRunnerMouseHitTesting(
    CommandRunnerMouseHitTestingPort(
      reductions = reductions,
      authoritativeScene = state.authoritativeScene
    )
  )

  private val pinnedPanelMouseHitTesting = new PinnedPanelMouseHitTesting(
    PinnedPanelMouseHitTestingPort(
      reductions = reductions,
      runComponent = runComponent,
      updateConfig = updateConfig,
      resizePinnedPanel = resizePinnedPanel,
      authoritativeScene = state.authoritativeScene
    )
  )

  private val commentLensMouseHitTesting = new CommentLensMouseHitTesting(
    CommentLensMouseHitTestingPort(
      reductions = reductions,
      authoritativeScene = state.authoritativeScene
    )
  )

  private val tabBarDragHitTesting = new TabBarDragHitTesting(
    TabBarDragHitTestingPort(reductions = reductions)
  )

  private val scrollbarHitTesting = new ScrollbarHitTesting(
    ScrollbarHitTestingPort(
      reductions = reductions,
      authoritativeScene = state.authoritativeScene
    )
  )

  private val mouseHitTesting = new MouseHitTesting(
    MouseHitTestingPort(
      reductions = reductions,
      authoritativeScene = state.authoritativeScene,
      wrapCache = wrappedLines
    ),
    editorMouseTargeting,
    editorContextMenuHitTesting,
    contextualToolbarHitTesting,
    commandRunnerMouseHitTesting,
    pinnedPanelMouseHitTesting,
    startupPageMouseHitTesting,
    commentLensMouseHitTesting,
    tabBarDragHitTesting,
    scrollbarHitTesting
  )

  /** Offers `event` to the state dispatcher and returns once it has been applied (#1570, #1697). Never called from code
    * already on the dispatcher -- follow-up events enqueued there are replayed by `drainPendingOperations`.
    */
  def applyEvent(event: Event): cats.effect.IO[Unit] =
    operations.dispatch(applyEventOnDispatcher(event))

  /** Runs a state decision on the dispatcher, replaying whatever operations it enqueues there too. */
  def dispatch(decision: cats.effect.IO[Unit]): cats.effect.IO[Unit] =
    operations.dispatch(decision >> drainPendingOperations)

  private[manager] def applyEventOnDispatcher(event: Event): cats.effect.IO[Unit] =
    given org.typelevel.log4cats.Logger[cats.effect.IO] = logger
    def eventLabel                                      = s"event.${event.getClass.getSimpleName}"
    Trace.timed(eventLabel) {
      cats.effect.IO.monotonic.product(modelCommit.model).flatMap { (now, model) =>
        typedRunStep(event, model, now.toNanos) match
          case Some(typed) => commitTypedRun(model, typed).flatten
          case None        => dispatchGeneral(event, eventLabel, now.toNanos, model.app)
      }
    }

  private def dispatchGeneral(event: Event, eventLabel: String, nowNanos: Long, rawState: AppState)(using
    org.typelevel.log4cats.Logger[cats.effect.IO]
  ): cats.effect.IO[Unit] =
    // Not written back on its own: every handler builds on `prevState`, so the normalised focus and any typing
    // activity land in the event's own commit (and `prepareCommit` normalises every commit anyway).
    def prepared(state: AppState): AppState =
      EventPipelineTransitions.typingObserved(event, nowNanos)(
        EventPipelineTransitions.commandRunnerFocusNormalized(state)
      )
    val prevState = prepared(rawState)
    val handleEvent: cats.effect.IO[Unit] =
      if FallbackHeaderReducer.isShown(prevState) && takenByFallbackHeader(event) then
        dismissOrConsumeFallbackHeader(event)
      else if prevState.hasBlockingModal && !allowedWhileBlockingModal(event) then cats.effect.IO.unit
      else Trace.timed(s"$eventLabel.dispatch")(dispatchEvent(event, prevState, prepared))
    handleEvent >>
      Trace.timed(s"$eventLabel.enqueueChangedLspDocuments")(
        lspDocumentSync.enqueueChangedLspDocuments(prevState)
      )

  /** The model a character typed, an edit or a one-character caret step in an editor pane commits, before centring,
    * when its only effect is undo bookkeeping; `None` for any other event, which takes the general dispatch. Every such
    * key goes through here, whether dispatched alone or folded into a batch's run, and [[commitTypedRun]] centres and
    * commits it (#1985, #1879).
    *
    * A key joins a run even when it records an undo snapshot: the buffer it leaves is marked `FollowCaret`, so the
    * snapshot holds a viewport waiting for the caret, which undo and redo place when they restore it.
    */
  private[manager] def typedRunStep(event: Event, model: Model, nowNanos: Long): Option[Model] =
    typedKeyModel(event, model, nowNanos)

  private def typedKeyModel(event: Event, model: Model, nowNanos: Long): Option[Model] =
    event match
      case key: TextEntryEvent if EditorPaneComponent.joinsRun(key) =>
        val prevState = EventPipelineTransitions.typingObserved(event, nowNanos)(
          EventPipelineTransitions.commandRunnerFocusNormalized(model.app)
        )
        if prevState.hasBlockingModal then None
        else
          FocusScopes.peekKeyOutcome(key, prevState) match
            case FocusScopes.PeekKeyOutcome.PassedOn(base) =>
              base.persisted.focus match
                case Focus.EditorPane(paneId) =>
                  new EditorPaneComponent(paneId, wrapCache = wrappedLines)(using balance)
                    .typedWithoutCentring(key, base)
                    .filter(_.effects.forall(ModelCommit.isModelEffect))
                    .flatMap(result =>
                      StateManagerOperationBoundary
                        .prepareCommit(result.state, model.app)
                        .toOption
                        .map(committed =>
                          EventPipelineTransitions
                            .committed(model, result)
                            .copy(app =
                              ViewportResolution
                                .markFollow(model.app, committed, ViewportResolution.focusedEditorBuffer(base))
                            )
                        )
                    )
                case _ => None
            case FocusScopes.PeekKeyOutcome.Consumed(_) => None
      case _ => None

  /** Commits a run [[typedRunStep]] folded from `start`, with the cursor placed once for all of its keys, and hands
    * back the commit's follow-up work and the run's LSP changes for the caller to run: none of it draws anything.
    */
  private[manager] def commitTypedRun(
    start: Model,
    typed: Model,
    stages: ApplyStages = ApplyStages.none
  ): cats.effect.IO[cats.effect.IO[Unit]] =
    val centred = stages.sync(ApplyStage.Placement)(
      typed.copy(app =
        ViewportResolution.resolve(
          ViewportResolution.markFollow(start.app, typed.app, ViewportResolution.focusedEditorBuffer(start.app)),
          wrappedLines,
          Some(operations.placements)
        )
      )
    )
    // Each key was prepared over the one before it as it was stepped, so the commit is prepared over the last of them.
    modelCommit
      .commitPreparedDeferringFollowUps(typed.app, start.app)(_ => centred)
      .map(_ >> lspDocumentSync.enqueueChangedLspDocuments(start.app))

  /** Escape and a mouse event on the header's row are the header's, ahead of the modal gate and any peek. */
  private def takenByFallbackHeader(event: Event): Boolean =
    event match
      case Escape            => true
      case click: MouseClick => click.row == 0
      case press: MousePress => press.row == 0
      case _                 => false

  private def dismissOrConsumeFallbackHeader(event: Event): cats.effect.IO[Unit] =
    event match
      case press: MousePress => mouseHitTesting.pressTakenElsewhere(press)
      case _                 => modelCommit.commitTransition(FallbackHeaderReducer.dismissed)

  private def allowedWhileBlockingModal(event: Event): Boolean =
    event match
      case _: SystemEvent | _: MouseInputEvent         => true
      case _: InsertText | _: ImeCommit | ImeCancelled => true
      case _                                           => ModalInputEvent.fromEvent(event).nonEmpty

  private def dispatchEvent(event: Event, prevState: AppState, prepared: AppState => AppState): cats.effect.IO[Unit] =
    event match
      case Undo                     => undoRecording.applyUndo(prevState)
      case Redo                     => undoRecording.applyRedo(prevState)
      case resize: ResizeEvent      => resizeEvents.apply(resize)
      case appEvent: GlobalAppEvent => dispatchGlobalAppEvent(appEvent, prevState)
      case systemEvent: SystemEvent =>
        reductions.commitReduced(SystemEventReducer.reduce(systemEvent, _))
      case themeEvent: ThemeEvent =>
        reductions.commitReduced(ThemeEventReducer.reduce(themeEvent, _))
      case fileEvent: FileEvent =>
        reductions.commitReduced(FileEventReducer.reduce(fileEvent, _))
      case wheel: MouseWheel =>
        dispatchWheel(wheel, prevState, prepared)
      case press: MousePress if prevState.hasBlockingModal =>
        modalMouseHitTesting.handleModalMouseInput(press, prevState) >> mouseHitTesting.pressTakenElsewhere(press)
      case mouse: MouseInputEvent if prevState.hasBlockingModal =>
        modalMouseHitTesting.handleModalMouseInput(mouse, prevState)
      case click: MouseClick
          if modalMouseHitTesting.focusedFloatingModalWorkflow(prevState).nonEmpty &&
            modalMouseHitTesting.modalHitAt(click, prevState).nonEmpty =>
        modalMouseHitTesting.handleModalMouseInput(click, prevState)
      case paste: PrimaryPaste =>
        mouseHitTesting.placeForPrimaryPaste(paste, prevState).flatMap { placed =>
          cats.effect.IO.whenA(placed)(
            modelCommit.currentState.flatMap(dispatchEvent(PastePrimarySelection(paste.text), _, identity))
          )
        }
      case click: MouseClick =>
        afterOutsideModalDismissed(click, prevState)(mouseHitTesting.handleMouseClick(click, _))
      case press: MousePress =>
        afterOutsideModalDismissed(press, prevState)(mouseHitTesting.handleMousePress(press, _))
      case drag: MouseDrag =>
        mouseHitTesting.handleMouseDrag(drag, prevState)
      case move: MouseMove =>
        mouseHitTesting.handleMouseMove(move, prevState)
      case key: (VerticalNavigationEvent | TextEntryEvent | SurfaceEvent) =>
        logCommandRunnerKey(key, prevState) >> runSteps(current => keySteps(key, prepared(current)))

  /** The wheel over a docked list panel scrolls it; anywhere else -- or under a blocking modal, or over a floating
    * surface -- it is the plain scroll the focused component has always had, gated exactly as before.
    */
  private def dispatchWheel(
    wheel: MouseWheel,
    prevState: AppState,
    prepared: AppState => AppState
  ): cats.effect.IO[Unit] =
    val overPanel =
      if prevState.hasBlockingModal || MouseHitTestGeometry.isInsideFloatingSurface(
            wheel,
            prevState,
            authoritativeScene
          )
      then cats.effect.IO.pure(false)
      else pinnedPanelMouseHitTesting.handlePinnedPanelWheel(wheel, prevState)
    overPanel.flatMap { scrolledPanel =>
      if scrolledPanel || (prevState.hasBlockingModal && !allowedWhileBlockingModal(wheel.scroll)) then
        cats.effect.IO.unit
      else dispatchEvent(wheel.scroll, prevState, prepared)
    }

  private def afterOutsideModalDismissed(event: MouseInputEvent, prevState: AppState)(
    handle: AppState => cats.effect.IO[Unit]
  ): cats.effect.IO[Unit] =
    def inside(surface: UiSurface): Boolean =
      prevState.runtime.viewportSize.forall(
        MouseHitTestGeometry.insideFloatingSurface(event, prevState, _, surface, authoritativeScene)
      )
    reductions
      .commitReduction { current =>
        ModalMouseHitTesting
          .dismissedByOutsideInput(event, current, inside)
          .fold((ReducerResult(current, Nil), false))((_, true))
      }
      .flatMap(dismissed => if dismissed then modelCommit.currentState.flatMap(handle) else handle(prevState))

  /** The steps a key takes from `prevState`, the event's state with its typing observed (#3240): a peek that consumes
    * it, else the focused handler, whose unhandled key bubbles out to the editor pane (#1940).
    */
  private def keySteps(
    key: VerticalNavigationEvent | TextEntryEvent | SurfaceEvent,
    prevState: AppState
  ): List[ComponentStep] =
    FocusScopes.peekKeyOutcome(key, prevState) match
      case FocusScopes.PeekKeyOutcome.Consumed(closed)     => List(ComponentStep.Pure(_ => closed))
      case FocusScopes.PeekKeyOutcome.PassedOn(afterPeeks) => focusedSteps(key, afterPeeks)

  private def focusedSteps(event: Event, base: AppState): List[ComponentStep] =
    ComponentStep.Pure(_ => base) :: (base.persisted.focus match
      case Focus.EditorPane(paneId) => editorSteps(event, paneId, base)
      case focus if FocusScopes.composing(event).isDefined && keepsTyping(focus, "a", base) =>
        List(ComponentStep.Pure(_ => FocusScopes.composing(event).fold(base)(FocusScopes.withFieldComposing(_, base))))
      case focus if FocusScopes.wholeText(event).exists(keepsTyping(focus, _, base)) =>
        List(
          ComponentStep.Pure(_ => FocusScopes.withCompositionEnded(event, base)),
          ComponentStep.After(
            FocusScopes.wholeText(event).toList.flatten.traverse_(char => applyEventOnDispatcher(InsertChar(char)))
          )
        )
      case focus =>
        val result = getLocalHandlerForFocus(focus, base).processEvent(event, base)
        componentSteps(result) :+ ComponentStep.Then { handled =>
          FocusScopes.bubbleTarget(focus, result, base).zip(FocusScopes.asEditorEvent(event)) match
            case Some((paneId, editorEvent)) => editorSteps(editorEvent, paneId, handled)
            case None                        => List(ComponentStep.Pure(FocusScopes.withCompositionEnded(event, _)))
        })

  /** Logs a key a focused command runner takes, as the steps above will route it. */
  private def logCommandRunnerKey(event: Event, prevState: AppState): cats.effect.IO[Unit] =
    event match
      case key: (VerticalNavigationEvent | TextEntryEvent | SurfaceEvent) =>
        FocusScopes.peekKeyOutcome(key, prevState) match
          case FocusScopes.PeekKeyOutcome.PassedOn(base) =>
            base.persisted.focus match
              case Focus.EditorPane(_) => cats.effect.IO.unit
              case focus if FocusScopes.composing(event).isDefined && keepsTyping(focus, "a", base) =>
                cats.effect.IO.unit
              case focus if FocusScopes.wholeText(event).exists(keepsTyping(focus, _, base)) => cats.effect.IO.unit
              case _ =>
                focusedCommandRunner(base).traverse_(runner =>
                  logger.debug(s"[COMMAND-RUNNER] ${StateManager.describeCommandRunnerEvent(event, runner)}")
                )
          case _ => cats.effect.IO.unit
      case _ => cats.effect.IO.unit

  /** Whether typing `text` would stay with the focused surface. Its fields read typed characters only, so whole text is
    * replayed to it as those; text it would pass on to the editor stays whole, and so one edit.
    */
  private def keepsTyping(focus: Focus, text: String, state: AppState): Boolean =
    text.headOption.exists { char =>
      val typed = getLocalHandlerForFocus(focus, state).processEvent(InsertChar(char), state)
      FocusScopes.bubbleTarget(focus, typed, state).isEmpty
    }

  private def editorSteps(event: Event, paneId: PaneId, base: AppState): List[ComponentStep] =
    val verticalGeometry = event match
      case vertical: VerticalNavigationEvent =>
        EditorGeometryProducer.forPane(base, paneId, wrapCache = wrappedLines).map(vertical -> _)
      case _ => None
    verticalGeometry match
      case Some((vertical, geometry)) =>
        val reducedState = EditorEventReducer.reduceVerticalNavigation(vertical, paneId, base, geometry).state
        // #1042 carved vertical nav out to dispatch here directly rather than through EditorPaneComponent, which is the
        // only place that otherwise applies this pass -- without it, MoveUp/MoveDown/ExtendSelectionUp/
        // ExtendSelectionDown move the cursor but never scroll the viewport to follow it.
        List(
          ComponentStep.Pure(_ =>
            CursorViewport.ensureVisibleCursors(
              base,
              reducedState,
              wrapCache = wrappedLines,
              keyedIn = base.persisted.layout.editorPanes.get(paneId).flatMap(_.bufferId)
            )
          )
        )
      case None =>
        componentSteps(
          new EditorPaneComponent(paneId, wrapCache = wrappedLines)(using balance).processEvent(event, base)
        )

  /** Routed by type alone: `CloseTab` and `Quit` previously had to precede the `GlobalAppEvent` branch. */
  private def dispatchGlobalAppEvent(event: GlobalAppEvent, prevState: AppState): cats.effect.IO[Unit] =
    val registry                = CommandRegistry.withToggleUI
    def result(state: AppState) = AppEventReducer.reduce(event, state, registry)(using balance)
    def reduced                 = reductions.commitReduced(result)
    event match
      case CloseTab            => beginCloseAction(CloseScope.Current, prevState)
      case Quit                => beginCloseAction(CloseScope.Quit, prevState)
      case ToggleCommandRunner => openCommandRunner(event, registry)
      case ToggleContextualToolbar | ToggleShortcutsHelp | ToggleTabList | ToggleRecentFilesInMode | NewTab | NextTab |
          PreviousTab | FileSearch | GoToFile | TogglePanel(_) | SplitPaneHorizontal | SplitPaneVertical | ClosePane |
          _: CloseTabById | MoveTabLeft | MoveTabRight | _: FocusInDirection | ToggleChapterGhosts | OpenChapterNote |
          OpenKeywordNote | ToggleNotesPin | _: RunCommand | SettingsPreviewAbandoned | _: ActivateBuffer |
          _: OpenRecentPath | _: OpenRecentFolder | _: ChromeSummonPressed | _: ChromeSummonReleased |
          ChromeSummonLocked | _: ChromeSummonToggled =>
        reduced
      case _: CursorPeekModifierPressed | _: CursorPeekModifierReleased | CursorPeekOtherKeyPressed =>
        reductions.commitReduced(state => EventPipelineTransitions.withCursorPeekAnchorResolved(result(state)))

  /** Commits the toggle with project presence `Unchecked` and no presets listed, then starts the reads that fill them
    * in on their lanes (#1911): none of that disk work holds up the key that opened the palette. The project is probed
    * from the state before the toggle (the commit boundary's `before`), since the palette takes focus from the buffer
    * whose file locates it.
    */
  private def openCommandRunner(event: GlobalAppEvent, registry: CommandRegistry): cats.effect.IO[Unit] =
    reductions.commitReduced { current =>
      val unchecked = current.copy(runtime = current.runtime.copy(projectPresence = ProjectPresence.Unchecked))
      AppEventReducer.reduce(event, unchecked, registry)(using balance)
    }

  /** The reads a just-opened command picker or settings view fills in (#1911): installed on the commit boundary, so it
    * runs however the surface was opened -- Ctrl+P, or the Open Settings command.
    */
  private[manager] def requestRunnerLoads(surfaceId: SurfaceId, before: AppState): cats.effect.IO[Unit] =
    commandRunnerLoads.request(surfaceId, before)

  private[manager] def scheduleDocumentAnalysis(): cats.effect.IO[Unit] =
    operations.scheduleDocumentAnalysis()

  /** `paneId` is per-editor-pane identity, not a closed set of kinds -- unlike the `SurfaceContent`/ `PanelPosition`
    * associations in [[FocusHandlerRouting]], it cannot be pooled, so this branch alone still builds a component per
    * dispatch.
    */
  private def getLocalHandlerForFocus(focus: Focus, state: AppState): LocalEventHandler =
    focus match
      case Focus.EditorPane(paneId) => new EditorPaneComponent(paneId, wrapCache = wrappedLines)(using balance)
      case Focus.Modal =>
        state.topModal match
          case None         => NoOpLocalEventHandler
          case Some(dialog) => focusHandlers.forModalType(ModalEventReducer.modalType(dialog.modal))
      case Focus.Surface(surfaceId) =>
        state.surfaceById(surfaceId) match
          case None =>
            NoOpLocalEventHandler
          case Some(surface) =>
            surface.presentation match
              case SurfacePresentation.Docked =>
                state.persisted.layout.workspaceTree.flatMap(_.positionForSurface(surface.id)) match
                  case Some(position) => focusHandlers.forPinnedPanel(position)
                  case None           => focusHandlers.forSurfaceContent(surface.content)
              case SurfacePresentation.Floating(_, _) =>
                focusHandlers.forSurfaceContent(surface.content)

  /** A reducer committed on the state current at the write; for callers outside the event pipeline. */
  private[manager] def commitReduced(reduce: AppState => ReducerResult): cats.effect.IO[Unit] =
    reductions.commitReduced(reduce)

  /** Runs a component result decided from the state current at the write, a stretch at a time (see [[runSteps]]). */
  private[manager] def runComponent(process: AppState => ComponentResult): cats.effect.IO[Unit] =
    runSteps(current => componentSteps(process(current)))

  private def componentSteps(result: ComponentResult): List[ComponentStep] =
    ComponentSteps.of(
      result,
      state => EventPipelineTransitions.dismissedToPriorFocus(dismissCurrentFocus(state)),
      // The command reads the committed state, so the one built so far commits (validated) first.
      execute => modelCommit.currentState.flatMap(interpretCommand(execute.command, _))
    )

  /** Runs `steps`, decided from the state current at the write, a stretch at a time (#3240). A stretch ends where a
    * component result has always committed -- a reducer update, or a command or other IO that reads the committed state
    * -- and commits in one write; the IO and the reducer's effects then run, and the next stretch starts from the state
    * as they left it. Only the first stretch is decided at the write: steps after a command were computed before it
    * ran, as they always were, so a reducer update among them still replaces the state with its precomputed one.
    */
  private def runSteps(steps: AppState => List[ComponentStep]): cats.effect.IO[Unit] =
    modelCommit
      .updateValidatedReturning { model =>
        val stretch = ComponentSteps.segment(model, steps(model.app))
        (Some(stretch.commit), (stretch.effects, stretch.after, stretch.rest))
      }
      .flatMap { (effects, after, rest) =>
        effects.traverse_(interpretEffect) >> after.getOrElse(cats.effect.IO.unit) >>
          cats.effect.IO.whenA(rest.nonEmpty)(runSteps(_ => rest))
      }

  private def dismissCurrentFocus(state: AppState): AppState =
    state.persisted.focus match
      case Focus.Surface(surfaceId) =>
        state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id == surfaceId)))
      case _ =>
        state

  private def focusedCommandRunner(state: AppState): Option[CommandRunner] =
    state.activeSurface.flatMap {
      _.content match
        case SurfaceContent.CommandPalette(runner) => Some(runner)
        case _                                     => None
    }

  private[manager] def ensureCommandRunnerSurface(state: AppState): AppState =
    operations.ensureCommandRunnerSurface(state)
