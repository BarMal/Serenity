package com.serenity.state.manager

import java.nio.file.Path

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.command.ViewIntent
import com.serenity.config.{AppConfig, AppMode, MarkdownViewMode}
import com.serenity.frontend.MarkdownPreviewWindowAvailability
import com.serenity.io.FileUtils
import com.serenity.keystroke.events.Event
import com.serenity.state.core.ChapterNoteTransitions
import com.serenity.state.models.*
import com.serenity.state.reducers.{
  DirectionalFocus,
  ModalStateReducer,
  NoticeReducer,
  PanelStateReducer,
  PinnedPanelContentReducer
}
import com.serenity.ui.layout.{PanelPosition, PanelTarget, SplitAxis}

/** Pinned-panel management: pinning/unpinning/moving/resizing the explorer, outline, comments, diagnostics, and
  * markdown-preview panels, plus the [[ViewIntent]] entry points that drive them. The changes themselves are
  * [[PanelTransitions]]; each commits as a single validated model write.
  */
final private[manager] class StateManagerPanelEffects(
    currentState: IO[AppState],
    logger: org.typelevel.log4cats.Logger[IO],
    markdownPreviewWindow: MarkdownPreviewWindowAvailability,
    updateModelValidated: (Model => Option[Model]) => IO[Unit],
    enqueueEvent: Event => IO[Unit],
    showPeek: (com.serenity.ui.layout.PeekContent, CursorPosition) => IO[Unit],
    updateConfig: (AppConfig => AppConfig) => IO[AppConfig],
    unpinPanel: PanelTarget => IO[Unit],
    expandPinnedPanel: PanelTarget => IO[Unit],
    collapseExpandedPanel: () => IO[Unit],
    switchToPinnedPanel: PanelTarget => IO[Unit],
    resizePinnedPanel: (PanelTarget, Int) => IO[Unit],
    showModal: Modal => IO[Unit]
)(using com.serenity.rope.Balance):

  /** Floor for command/keyboard panel resize (issue #1310) -- prevents a panel from shrinking to zero or negative
    * cells; `WorkspaceTree.resizeSurface`'s own ratio clamp is the further backstop against it eating the viewport.
    */
  private val MinimumPanelSize = 4

  private def commitModel(transition: Model => Model): IO[Unit] =
    updateModelValidated(model => Some(transition(model)))

  private def commitApp(update: AppState => AppState): IO[Unit] =
    commitModel(model => model.copy(app = update(model.app)))

  private[manager] def interpret(intent: ViewIntent, state: AppState): IO[Unit] =
    intent match
      case ViewIntent.NextTab =>
        commitApp(com.serenity.state.core.EditorState.navigateToNextBuffer)
      case ViewIntent.PreviousTab =>
        commitApp(com.serenity.state.core.EditorState.navigateToPreviousBuffer)
      case ViewIntent.SplitPaneHorizontal =>
        commitApp(com.serenity.state.core.EditorState.splitFocusedPane(_, SplitAxis.Horizontal))
      case ViewIntent.SplitPaneVertical =>
        commitApp(com.serenity.state.core.EditorState.splitFocusedPane(_, SplitAxis.Vertical))
      case ViewIntent.ClosePane =>
        commitApp(com.serenity.state.core.EditorState.removeFocusedPane)
      case ViewIntent.OpenChapterNote =>
        commitApp(ChapterNoteTransitions.openCurrentChapterNote(_, SplitAxis.Horizontal))
      case ViewIntent.OpenKeywordNote =>
        commitApp(ChapterNoteTransitions.openCurrentKeywordNote(_, SplitAxis.Horizontal))
      case ViewIntent.ToggleChapterGhosts =>
        commitApp(ChapterNoteTransitions.toggleGhosts)
      case ViewIntent.ToggleTermHighlights =>
        commitApp(ChapterNoteTransitions.toggleTermHighlights)
      case ViewIntent.ToggleNotesPin =>
        commitApp(ChapterNoteTransitions.toggleNotesPin)
      case ViewIntent.TogglePanelShown(id) =>
        if isShown(id, state) then hidePanel(id, state) else pinAtDefaultEdge(id)
      case ViewIntent.FocusPanel(id) =>
        pinAtDefaultEdge(id).unlessA(isShown(id, state)) >>
          switchToPinnedPanel(PanelTarget.ById(id.surfaceId))
      case ViewIntent.ToggleMaximisePanel =>
        toggleMaximisePanel(state)
      case ViewIntent.FocusInDirection(direction) =>
        commitApp(DirectionalFocus.moved(_, direction))
      case ViewIntent.OpenMarkdownPreview =>
        // In-pane preview is structurally unavailable on a fixed-cell surface (cell surfaces cannot `drawImage`) --
        // toggle the spawned Swing window there instead of pinning the GUI-only panel (issue #1113).
        if state.runtime.capabilities.isCellGrid then toggleMarkdownPreviewWindow(state)
        else pinAtDefaultEdge(PanelId.MarkdownPreview)
      case ViewIntent.SetPanelPin(id, position) =>
        setPanelPin(id, position)
      case ViewIntent.PlacePanel(id, position, index) =>
        placePanel(id, position, index)
      case ViewIntent.ArrangePanels =>
        commitApp(state => ModalStateReducer.show(Modal.PanelArrangement(PanelArrangement.of(state)), state).state)
      case ViewIntent.SetMarkdownViewMode(mode) =>
        setMarkdownViewMode(mode)
      case ViewIntent.SetMarkdownLiveInTerminal(enabled) =>
        updateConfig(_.withMarkdownLiveInTerminal(enabled)).void
      case ViewIntent.ToggleMarkdownReadMode =>
        setMarkdownViewMode(
          if state.persisted.config.markdownViewMode == MarkdownViewMode.Read then MarkdownViewMode.LivePreview
          else MarkdownViewMode.Read
        )
      case ViewIntent.SetDefaultDocumentMode(mode) =>
        updateConfig(_.withDefaultDocumentMode(mode)).void
      case ViewIntent.SetAppMode(mode) => setAppMode(state, mode)
      case ViewIntent.ToggleAppMode =>
        setAppMode(state, if state.persisted.config.appMode == AppMode.Code then AppMode.Prose else AppMode.Code)
      case ViewIntent.SetAppModeStoppingProjectTask(mode) =>
        switchAppMode(mode)
      case ViewIntent.SetShowAllSettingsRegardlessOfMode(value) =>
        updateConfig(_.withShowAllSettingsRegardlessOfMode(value)).void
      case ViewIntent.FocusNotice =>
        commitApp(NoticeReducer.focusToggled)
      case ViewIntent.ToggleShortcutsHelp =>
        enqueueEvent(com.serenity.keystroke.events.ToggleShortcutsHelp)
      case ViewIntent.ToggleTabList =>
        enqueueEvent(com.serenity.keystroke.events.ToggleTabList)
      case ViewIntent.ToggleRecentFilesInMode =>
        enqueueEvent(com.serenity.keystroke.events.ToggleRecentFilesInMode)
      case ViewIntent.TogglePanel(id) =>
        enqueueEvent(com.serenity.keystroke.events.TogglePanel(id))
      case ViewIntent.SetPanelSize(surfaceId, delta) =>
        setPanelSize(surfaceId, delta)

  private def setMarkdownViewMode(mode: MarkdownViewMode): IO[Unit] =
    val updateConfigEffect = updateConfig(_.withMarkdownViewMode(mode)).void
    mode match
      case MarkdownViewMode.SplitPreview =>
        updateConfigEffect >> openMarkdownPreview
      case MarkdownViewMode.Source | MarkdownViewMode.LivePreview | MarkdownViewMode.Read =>
        updateConfigEffect >> commitApp(PanelTransitions.removePanel(PanelId.MarkdownPreview))

  // Hidden through the same animated, undoable unpin a drag-off uses.
  private def hidePanel(id: PanelId, state: AppState): IO[Unit] =
    state.pinnedSurfaces
      .find(surface => PanelId.forContent(surface.content).contains(id))
      .traverse_(surface => unpinPanel(PanelTarget.ById(surface.id)))

  private def isShown(id: PanelId, state: AppState): Boolean =
    state.pinnedSurfaces.exists(surface => PanelId.forContent(surface.content).contains(id))

  private def toggleMaximisePanel(state: AppState): IO[Unit] =
    if state.persisted.layout.maximizedWorkspaceNodeId.isDefined then collapseExpandedPanel()
    else
      state.persisted.focus match
        case Focus.Surface(surfaceId) if state.pinnedSurfaces.exists(_.id == surfaceId) =>
          expandPinnedPanel(PanelTarget.ById(surfaceId))
        case _ =>
          showQuickInfo(state, "Focus a panel to maximise it.")

  private def leavesCodeTooling(state: AppState, mode: AppMode): Boolean =
    state.editingContext.hasCodeTooling && mode != AppMode.Code

  private def setAppMode(state: AppState, mode: AppMode): IO[Unit] =
    state.runtime.projectTasks.running match
      case Some(task) if leavesCodeTooling(state, mode) =>
        showModal(Modal.Confirm(ConfirmPrompt.stopProjectTaskToLeaveCode(task, mode)))
      case _ => switchAppMode(mode)

  private def switchAppMode(mode: AppMode): IO[Unit] =
    updateConfig(_.withAppMode(mode)).void

  private[manager] def openMarkdownPreview: IO[Unit] =
    pinPanel(PanelId.MarkdownPreview, PanelRegistry.registrationFor(PanelId.MarkdownPreview).defaultPosition)

  private def placePanel(id: PanelId, position: Option[PanelPosition], index: Int): IO[Unit] =
    position match
      case None => setPanelPin(id, None)
      case Some(edge) =>
        currentState.flatMap { state =>
          val onEdge = state.persisted.layout.workspaceTree.exists(_.positionForSurface(id.surfaceId).contains(edge))
          setPanelPin(id, Some(edge)).unlessA(onEdge) >> commitApp(PanelTransitions.movePanelTo(id, index))
        }

  private def pinAtDefaultEdge(id: PanelId): IO[Unit] =
    setPanelPin(id, Some(PanelRegistry.registrationFor(id).defaultPosition))

  private def setPanelPin(id: PanelId, position: Option[PanelPosition]): IO[Unit] =
    position match
      case None =>
        commitModel(PanelTransitions.panelChange(_, PanelTransitions.removePanel(id)))
      case Some(targetPosition) =>
        pinPanel(id, targetPosition)

  /** The command/keyboard resize entry point (issue #1310) onto the same `resizePinnedPanel` -- and, through it,
    * `PanelStateReducer.resize` -- the existing mouse-drag path already uses: one shared resize state fed by all three
    * input methods rather than three separate implementations. A surface that isn't currently pinned is a no-op, the
    * same policy `resizePinnedPanel`'s own target resolution already applies.
    */
  private def setPanelSize(surfaceId: SurfaceId, delta: Int): IO[Unit] =
    currentState.flatMap { state =>
      PanelStateReducer.currentSize(surfaceId, state) match
        case Some(currentSize) =>
          resizePinnedPanel(PanelTarget.ById(surfaceId), math.max(MinimumPanelSize, currentSize + delta))
        case None =>
          IO.unit
    }

  /** Only the per-panel pin/unpin mutations declare an undo boundary (#1016 PR4) -- not `PlacePanel`'s same-edge
    * reordering, which adjusts an already-pinned panel rather than pinning or unpinning one.
    */
  private def pinPanel(id: PanelId, position: PanelPosition): IO[Unit] =
    currentState.flatMap { state =>
      PanelTransitions.pinPlan(id, position, state) match
        case PanelPinPlan.Commit(update) =>
          commitModel(PanelTransitions.panelChange(_, update))
        case PanelPinPlan.LoadExplorerRoot(size) =>
          FileUtils.getCurrentDirectory.flatMap(pinExplorerPanelEffect(position, _, size))
        case PanelPinPlan.Report(message) =>
          showQuickInfo(state, message)
        case PanelPinPlan.Ignore(debugLog) =>
          logger.debug(debugLog)
    }

  /** Toggles the TUI's spawned Swing preview window (issue #1113): closes it when already open for the focused buffer,
    * opens it (following the focused buffer) when closed, and reports unavailability -- rather than silently no-op'ing
    * -- both when no display was reachable at startup and when there is no Markdown buffer to preview.
    */
  private def toggleMarkdownPreviewWindow(state: AppState): IO[Unit] =
    markdownPreviewWindow match
      case MarkdownPreviewWindowAvailability.Unavailable =>
        showQuickInfo(state, "Markdown preview window needs a graphical display.")
      case MarkdownPreviewWindowAvailability.Available(window) =>
        state.runtime.markdownPreviewWindowBuffer match
          case Some(_) =>
            window.hide() >> commitApp(PanelTransitions.withMarkdownPreviewWindowBuffer(_, None))
          case None =>
            PanelTransitions.markdownPreviewBufferId(state) match
              case Some(bufferId) =>
                window.show() >> commitApp(PanelTransitions.withMarkdownPreviewWindowBuffer(_, Some(bufferId)))
              case None =>
                showQuickInfo(state, "Markdown preview needs an active Markdown buffer.")

  private def showQuickInfo(state: AppState, message: String): IO[Unit] =
    showPeek(
      com.serenity.ui.layout.PeekContent.QuickInfo(message),
      state.activeCursorPosition.getOrElse(CursorPosition(0, 0))
    )

  /** Pins an explorer on `path`; the commit boundary lists it, as it does any directory a docked explorer shows. */
  private[manager] def pinExplorerPanelEffect(position: PanelPosition, path: Path, size: Int): IO[Unit] =
    commitModel { model =>
      val pinned = PinnedPanelContentReducer.pinExplorerRoot(position, path, size, model.app)
      ModelCommit.applyModelEffects(model.copy(app = pinned.state), pinned.effects)
    }
