package com.serenity.state.reducers

import com.serenity.command.{CommandAvailability, CommandPicker, CommandRegistry, CommandRunner, FileFinderCommands}
import com.serenity.input.{CursorPeekDetector, CursorPeekState}
import com.serenity.keystroke.Modifier
import com.serenity.keystroke.events.*
import com.serenity.state.core.{ChapterNoteTransitions, EditorState}
import com.serenity.state.models.*
import com.serenity.state.undo.{EditGrouping, HistoryEntry}
import com.serenity.ui.layout.SplitAxis

object AppEventReducer:

  def reduce(
    event: GlobalAppEvent,
    state: AppState,
    registry: CommandRegistry,
    panelRegistry: PanelRegistry = PanelRegistry.default
  )(using com.serenity.rope.Balance): ReducerResult =
    event match
      case Quit =>
        ReducerResult.withEffect(state, AppEffect.CompleteQuit)

      case ToggleCommandRunner =>
        if state.startPageSurface.isDefined then openDocumentTo(state, "use the command palette")
        else
          val abandoned = SettingsPreviewReducer.revert(state)
          ReducerResult(toggleCommandRunner(abandoned.state, registry), abandoned.effects)

      case SettingsPreviewAbandoned =>
        ReducerResult.withEffect(state, AppEffect.Settings(SettingsEffect.ReapplyConfig))

      case ToggleContextualToolbar =>
        if state.startPageSurface.isDefined then openDocumentTo(state, "use the toolbar")
        else ReducerResult.noEffects(toggleContextualToolbar(state))

      case ToggleShortcutsHelp =>
        if state.startPageSurface.isDefined then openDocumentTo(state, "see shortcut help")
        else ReducerResult.noEffects(toggleShortcutsHelp(state))

      case ToggleTabList =>
        if state.startPageSurface.isDefined then openDocumentTo(state, "use the tab list")
        else ReducerResult.noEffects(toggleTabList(state))

      case ToggleRecentFilesInMode =>
        if state.startPageSurface.isDefined then openDocumentTo(state, "show recent files")
        else ReducerResult.noEffects(toggleRecentFilesInMode(state))

      case NewTab =>
        ReducerResult.noEffects(EditorState.openNewTab(state))

      case CloseTab =>
        ReducerResult.noEffects(closeTabState(state, registry))

      case CloseTabById(bufferId) =>
        ReducerResult.noEffects(closeTabByIdState(state, registry, bufferId))

      case ToggleChapterGhosts =>
        ReducerResult.noEffects(ChapterNoteTransitions.toggleGhosts(state))

      case OpenChapterNote =>
        ReducerResult.noEffects(ChapterNoteTransitions.openCurrentChapterNote(state, SplitAxis.Horizontal))

      case OpenKeywordNote =>
        ReducerResult.noEffects(ChapterNoteTransitions.openCurrentKeywordNote(state, SplitAxis.Horizontal))

      case ToggleNotesPin =>
        ReducerResult.noEffects(ChapterNoteTransitions.toggleNotesPin(state))

      case SplitPaneHorizontal =>
        ReducerResult.noEffects(EditorState.splitFocusedPane(state, SplitAxis.Horizontal))

      case SplitPaneVertical =>
        ReducerResult.noEffects(EditorState.splitFocusedPane(state, SplitAxis.Vertical))

      case ClosePane =>
        closePaneResult(state)

      case NextTab =>
        tabCycled(state, EditorState.navigateToNextBuffer)

      case PreviousTab =>
        tabCycled(state, EditorState.navigateToPreviousBuffer)

      case MoveTabLeft =>
        ReducerResult.noEffects(EditorState.moveFocusedTabLeft(state))

      case MoveTabRight =>
        ReducerResult.noEffects(EditorState.moveFocusedTabRight(state))

      case FileSearch =>
        ReducerResult.withEffect(state, AppEffect.Surface(SurfaceEffect.OpenFileSearch))

      case GoToFile =>
        ReducerResult.withEffect(state, AppEffect.ExecuteCommand(FileFinderCommands.goToFile))

      case RunCommand(commandId) =>
        val context = state.commandRunnerContext
        val effect =
          registry.findCommand(commandId) match
            case None => AppEffect.ShowNotice(KeyNotices.unknownCommand(commandId))
            case Some(command) if CommandAvailability.of(command, context).isRunnable =>
              AppEffect.ExecuteCommand(command)
            case Some(command) => AppEffect.ShowNotice(KeyNotices.commandUnavailable(command, context))
        ReducerResult.withEffect(state, effect)

      case ActivateBuffer(bufferId) =>
        ReducerResult.noEffects(
          if state.persisted.buffers.contains(bufferId) then EditorState.switchToBuffer(state, bufferId) else state
        )

      case OpenRecentFolder(path) =>
        ReducerResult.withEffect(state, AppEffect.ExecuteCommand(FileFinderCommands.openFolder(path)))

      case OpenRecentPath(path) =>
        ReducerResult.withEffect(state, AppEffect.ExecuteCommand(FileFinderCommands.openFile(path)))

      case FocusInDirection(direction) =>
        ReducerResult.noEffects(DirectionalFocus.moved(state, direction))

      case ChromeSummonPressed(element) =>
        ReducerResult.noEffects(summoned(state, _.pressed(element)))

      case ChromeSummonReleased(element) =>
        ReducerResult.noEffects(summoned(state, _.released(element)))

      // Opening a menu needs the menus made from the model, which only the event pipeline has (MenuBarAltTap).
      case MenuBarAltTapped =>
        ReducerResult.noEffects(if state.runtime.menuBar.open.isDefined then state.withoutContextMenu else state)

      case MenuBarDrawnInApp =>
        val presence = MenuBarState.Presence.of(state.persisted.config.menuBarMode, drawnInApp = true)
        ReducerResult.noEffects(
          state.copy(runtime = state.runtime.copy(menuBar = state.runtime.menuBar.copy(presence = presence)))
        )

      case TitleBarDrawnInApp =>
        ReducerResult.noEffects(titleBar(state, _.copy(drawn = true)))

      case WindowMaximized(maximized) =>
        ReducerResult.noEffects(titleBar(state, _.copy(maximized = maximized)))

      case MenuBarAltHeld(held) =>
        ReducerResult.noEffects(
          state.copy(runtime = state.runtime.copy(menuBar = state.runtime.menuBar.withAltHeld(held)))
        )

      case ChromeSummonLocked =>
        ReducerResult.noEffects(summoned(state, _.lockHeld))

      case ChromeSummonToggled(element) =>
        ReducerResult.noEffects(summoned(state, _.toggled(element)))

      case CursorPeekModifierPressed(modifier, atMillis) =>
        ReducerResult.noEffects(handleCursorPeekModifierPressed(state, registry, modifier, atMillis))

      case CursorPeekModifierReleased(modifier, atMillis) =>
        ReducerResult.noEffects(handleCursorPeekModifierReleased(state, modifier, atMillis))

      case CursorPeekOtherKeyPressed =>
        ReducerResult.noEffects(handleCursorPeekOtherKeyPressed(state))

      case TogglePanel(id) =>
        if state.startPageSurface.isDefined then ReducerResult.noEffects(state)
        else ReducerResult.noEffects(togglePanel(state, panelRegistry, id))

  private def openDocumentTo(state: AppState, action: String): ReducerResult =
    ReducerResult.withEffect(state, AppEffect.ShowNotice(KeyNotices.openDocumentTo(action)))

  private def titleBar(state: AppState, change: TitleBarState => TitleBarState): AppState =
    state.copy(runtime = state.runtime.copy(titleBar = change(state.runtime.titleBar)))

  private def summoned(state: AppState, change: ChromeSummons => ChromeSummons): AppState =
    state.copy(runtime = state.runtime.copy(summons = change(state.runtime.summons)))

  def rebalancePanes(state: AppState, focusedBufferId: Option[BufferId] = None): AppState =
    EditorState.rebalancePanes(state, focusedBufferId)

  /** A focused modeless modal is dismissed first, as Escape would, rather than left open behind the switched-to pane.
    */
  private def tabCycled(state: AppState, navigate: AppState => AppState): ReducerResult =
    ModalEventReducer.dismissFocusedFloatingModalWorkflow(state) match
      case Some(dismissed) => dismissed.copy(state = navigate(dismissed.state))
      case None            => ReducerResult.noEffects(navigate(state))

  /** Ctrl+P closes the command picker or an open settings view, and otherwise opens the command picker (#2577). */
  private def toggleCommandRunner(state: AppState, registry: CommandRegistry): AppState =
    state.commandPickerSurface match
      case Some(_) => state.dismissTopModal
      case None =>
        state.commandRunnerSurface.flatMap(asCommandRunner) match
          case Some((surface, runner)) if runner.isActive =>
            state
              .copy(
                runtime = state.runtime.copy(
                  uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id == surface.id)
                )
              )
              .popFocus
          case _ =>
            openCommandRunner(state, registry)

  /** Opens the command runner surface below the cursor -- what the settings view lives on -- in place of any modal
    * workflow, the command picker included. Abandons a settings preview in progress, as Ctrl+P does.
    */
  private[reducers] def openRunnerSurface(state: AppState, registry: CommandRegistry): AppState =
    val reverted = SettingsPreviewReducer.revert(state).state
    val runner = CommandRunner
      .forFrontend(reverted.runtime.capabilities)
      .activate(registry, reverted.persisted.config, reverted.runtime.capabilities, reverted.commandRunnerContext)
      .copy(commandUsage = reverted.persisted.commandUsage)
    val (stateWithId, surfaceId) =
      reverted.commandRunnerSurface.map(surface => (reverted, surface.id)).getOrElse(reverted.allocateSurfaceId)
    val surface = UiSurface(
      id = surfaceId,
      content = SurfaceContent.CommandPalette(runner),
      presentation = SurfacePresentation.Floating(reverted.activeCursorPosition, SurfacePlacement.BelowCursor)
    )
    val clearedSurfaces = stateWithId.runtime.uiSurfaces.filterNot(current => isModalWorkflow(current.content))
    stateWithId
      .copy(runtime = stateWithId.runtime.copy(uiSurfaces = upsertSurface(clearedSurfaces, surface), modalStack = Nil))
      .pushFocus(Focus.Surface(surfaceId))

  /** Opens the command picker below the cursor, in place of any other modal workflow or inactive runner surface. */
  private def openCommandRunner(state: AppState, registry: CommandRegistry): AppState =
    val runner = CommandRunner
      .forFrontend(state.runtime.capabilities)
      .activate(registry, state.persisted.config, state.runtime.capabilities, state.commandRunnerContext)
      // issue #1048: `CommandRunner.empty` is reconstructed fresh on every open, so MRU ranking has to be seeded
      // back in from the one place it survives a close -- `state.persisted.commandUsage`.
      .copy(commandUsage = state.persisted.commandUsage)
    val cleared = state.copy(runtime =
      state.runtime.copy(
        uiSurfaces = state.runtime.uiSurfaces.filterNot(current =>
          isModalWorkflow(current.content) || asCommandRunner(current).isDefined
        ),
        // A blocking dialog (#814) is content-modal in the same sense isModalWorkflow's uiSurfaces filter already
        // was -- the command picker takes over the screen, so nothing it replaces should keep competing for it.
        modalStack = Nil
      )
    )
    ModalStateReducer.show(Modal.ListPicker(CommandPicker.opened(runner, registry)), cleared).state

  // --- Cursor-peek prototype (issue: command-runner-cursor-peek-prototype) -----------------------------------
  //
  // Experimental, off by default (`SurfaceConfig.commandRunnerCursorPeekEnabled`). `SwingInputHandler` drops the raw
  // `CursorPeekModifierPressed`/`Released`/`OtherKeyPressed` events while the flag is off (#1845), but the input side
  // only learns of a config change once the batch that made it is applied, so every handler below still bails out to
  // an unchanged `state` first when the flag is off -- disabling it is a true no-op, not just an unused code path.
  //
  // `state.runtime.pointerGesture.cursorPeekAnchor` is the cursor position frozen at the moment a peek begins
  // (`PeekBegin`), and is plain data -- reducers may not reach into `LayoutEngine`
  // (`ArchitectureChecks.ForbiddenImports`). Resolving it to an actual on-screen position -- once, cached, never
  // re-derived -- is `CursorPeekAnchorResolution`'s job (`state.manager`, which may use `LayoutEngine`); this reducer
  // only ever clears `cursorPeekResolvedAnchor` alongside `cursorPeekAnchor`, never sets it.
  //
  // The peek surface itself (`SurfaceId.CursorPeek`, `SurfaceContent.CommandRunnerPeek`) is created on `PeekBegin`
  // and removed on `PeekEnd`/`DoubleTapOpen` -- a distinct content case from `CommandPalette` (see UiSurface.scala's
  // doc comment on why), and never pushed into focus: "look but don't touch," the editor keeps focus throughout.

  private def cursorPeekEnabled(state: AppState): Boolean =
    state.persisted.config.surfaceConfig.commandRunnerCursorPeekEnabled

  private def peekModifier(state: AppState): Modifier =
    state.persisted.config.surfaceConfig.commandRunnerCursorPeekModifier

  private def beginCursorPeek(state: AppState, registry: CommandRegistry): AppState =
    val activatedRunner = CommandRunner
      .forFrontend(state.runtime.capabilities)
      .activate(registry, state.persisted.config, state.runtime.capabilities, state.commandRunnerContext)
    val peekSurface = UiSurface(
      id = SurfaceId.CursorPeek,
      content = SurfaceContent.CommandRunnerPeek(activatedRunner),
      presentation = SurfacePresentation.Floating(
        state.activeCursorPosition,
        state.persisted.config.surfaceConfig.commandRunnerCursorPeekPlacement
      )
    )
    state.copy(
      runtime = state.runtime.copy(
        pointerGesture = state.runtime.pointerGesture.copy(cursorPeekAnchor = state.activeCursorPosition),
        uiSurfaces = upsertSurface(state.runtime.uiSurfaces, peekSurface)
      )
    )

  private def endCursorPeek(state: AppState): AppState =
    state.copy(runtime =
      state.runtime.copy(
        pointerGesture = state.runtime.pointerGesture.copy(cursorPeekAnchor = None, cursorPeekResolvedAnchor = None),
        uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id == SurfaceId.CursorPeek)
      )
    )

  private def handleCursorPeekModifierPressed(
    state: AppState,
    registry: CommandRegistry,
    modifier: Modifier,
    atMillis: Long
  ): AppState =
    if !cursorPeekEnabled(state) then state
    else
      CursorPeekDetector.modifierPressed(
        state.runtime.pointerGesture.cursorPeekSession,
        modifier,
        peekModifier(state),
        atMillis
      ) match
        case CursorPeekDetector.Outcome.PeekBegin(next) =>
          val begun = beginCursorPeek(state, registry)
          withCursorPeekSession(begun, next)
        case CursorPeekDetector.Outcome.DoubleTapOpen(next) =>
          val ended = endCursorPeek(state)
          openCommandRunnerFully(withCursorPeekSession(ended, next), registry)
        case CursorPeekDetector.Outcome.PeekEnd(next) =>
          withCursorPeekSession(endCursorPeek(state), next)
        case CursorPeekDetector.Outcome.Unchanged(next) =>
          withCursorPeekSession(state, next)

  private def handleCursorPeekModifierReleased(state: AppState, modifier: Modifier, atMillis: Long): AppState =
    if !cursorPeekEnabled(state) then state
    else
      CursorPeekDetector.modifierReleased(
        state.runtime.pointerGesture.cursorPeekSession,
        modifier,
        peekModifier(state),
        atMillis
      ) match
        case CursorPeekDetector.Outcome.PeekEnd(next) =>
          withCursorPeekSession(endCursorPeek(state), next)
        case CursorPeekDetector.Outcome.Unchanged(next) =>
          withCursorPeekSession(state, next)
        // A release never begins a peek or opens the runner -- kept exhaustive rather than partial.
        case CursorPeekDetector.Outcome.PeekBegin(next) =>
          withCursorPeekSession(state, next)
        case CursorPeekDetector.Outcome.DoubleTapOpen(next) =>
          withCursorPeekSession(endCursorPeek(state), next)

  private def handleCursorPeekOtherKeyPressed(state: AppState): AppState =
    if !cursorPeekEnabled(state) then state
    else
      CursorPeekDetector.otherKeyPressed(state.runtime.pointerGesture.cursorPeekSession) match
        case CursorPeekDetector.Outcome.PeekEnd(next) =>
          withCursorPeekSession(endCursorPeek(state), next)
        case CursorPeekDetector.Outcome.Unchanged(next) =>
          withCursorPeekSession(state, next)
        // otherKeyPressed never begins a peek or opens the runner -- kept exhaustive rather than partial.
        case CursorPeekDetector.Outcome.PeekBegin(next) =>
          withCursorPeekSession(state, next)
        case CursorPeekDetector.Outcome.DoubleTapOpen(next) =>
          withCursorPeekSession(endCursorPeek(state), next)

  private def withCursorPeekSession(state: AppState, session: CursorPeekState): AppState =
    state.copy(runtime =
      state.runtime.copy(pointerGesture = state.runtime.pointerGesture.copy(cursorPeekSession = session))
    )

  /** A double-tap always means "open fully", not toggle-close -- unlike `ToggleCommandRunner`, a second gesture that
    * lands while the runner happens to already be open (e.g. opened some other way mid-peek) is just a no-op, never a
    * close.
    */
  private def openCommandRunnerFully(state: AppState, registry: CommandRegistry): AppState =
    if state.commandPickerSurface.isDefined then state
    else
      state.commandRunnerSurface.flatMap(asCommandRunner) match
        case Some((_, runner)) if runner.isActive => state
        case _                                    => openCommandRunner(state, registry)

  private def toggleContextualToolbar(state: AppState): AppState =
    if !state.persisted.config.surfaceConfig.contextualToolbarEnabled then state
    else
      state.contextualToolbarSurface match
        case Some(surface) =>
          val cleared =
            state.copy(runtime =
              state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id == surface.id))
            )
          if state.persisted.focus == Focus.Surface(surface.id) then cleared.popFocus
          else cleared
        case None =>
          val items = ContextualToolbar.itemsFor(state)
          if items.isEmpty then state
          else
            val (stateWithId, surfaceId) = state.allocateSurfaceId
            val surface = UiSurface(
              id = surfaceId,
              content = SurfaceContent.ContextualToolbar(
                ContextualToolbarState(displayMode = state.persisted.config.surfaceConfig.contextualToolbarDisplayMode)
              ),
              presentation = SurfacePresentation.Floating(state.activeCursorPosition, SurfacePlacement.BelowCursor)
            )
            stateWithId
              .copy(runtime =
                stateWithId.runtime.copy(uiSurfaces = upsertSurface(stateWithId.runtime.uiSurfaces, surface))
              )

  /** Opens or closes the shortcuts-help reference (issue #1247) at the fixed `SurfaceId.ShortcutsHelp` id, mirroring
    * `endCursorPeek`/`beginCursorPeek`'s single-instance pattern. Deliberately never pushes focus -- like
    * `SurfaceContent.CommandRunnerPeek`, this is a "look but don't touch" reference surface, so normal editing (and the
    * command runner, if already open) keeps working unchanged while it is on screen.
    */
  private def toggleShortcutsHelp(state: AppState): AppState =
    state.shortcutsHelpSurface match
      case Some(surface) =>
        state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id == surface.id)))
      case None =>
        val surface = UiSurface(
          id = SurfaceId.ShortcutsHelp,
          content = SurfaceContent.ShortcutsHelp(ShortcutsHelpContent.build(state.persisted.config)),
          presentation = SurfacePresentation.Floating(state.activeCursorPosition, SurfacePlacement.BelowCursor)
        )
        state.copy(runtime = state.runtime.copy(uiSurfaces = upsertSurface(state.runtime.uiSurfaces, surface)))

  /** Opens or closes the tab list at the fixed `SurfaceId.TabList` id (issue #1307), mirroring `toggleShortcutsHelp`'s
    * single-instance toggle exactly.
    */
  private def toggleTabList(state: AppState): AppState =
    state.tabListSurface match
      case Some(surface) =>
        state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id == surface.id)))
      case None =>
        val surface = UiSurface(
          id = SurfaceId.TabList,
          content = TabListContent.build(state),
          presentation = SurfacePresentation.Floating(state.activeCursorPosition, SurfacePlacement.BelowCursor)
        )
        state.copy(runtime = state.runtime.copy(uiSurfaces = upsertSurface(state.runtime.uiSurfaces, surface)))

  /** Opens or closes the "recent in this mode" list at the fixed `SurfaceId.RecentFilesInMode` id (issue #1307),
    * mirroring `toggleTabList`/`toggleShortcutsHelp`.
    */
  private def toggleRecentFilesInMode(state: AppState): AppState =
    state.recentFilesInModeSurface match
      case Some(surface) =>
        state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id == surface.id)))
      case None =>
        val surface = UiSurface(
          id = SurfaceId.RecentFilesInMode,
          content = RecentFilesInModeContent.build(state),
          presentation = SurfacePresentation.Floating(state.activeCursorPosition, SurfacePlacement.BelowCursor)
        )
        state.copy(runtime = state.runtime.copy(uiSurfaces = upsertSurface(state.runtime.uiSurfaces, surface)))

  /** Opens or closes a registered panel's floating (command-palette) presentation at a stable per-panel surface id
    * (issue #1310), mirroring `toggleTabList`/`toggleShortcutsHelp`'s single-instance toggle exactly. A panel id with
    * no registration, or one that doesn't declare `PanelDisplayMode.Palette` support, is a no-op -- the same "target
    * doesn't apply, ignore the request" policy `StateManagerSurfaceCapability`'s panel operations already use. The id
    * is distinct from `PanelId.surfaceId`, which the same panel's docked presentation owns.
    */
  private def togglePanel(state: AppState, panelRegistry: PanelRegistry, id: PanelId): AppState =
    val surfaceId = SurfaceId(s"palette-${id.key}")
    state.surfaceById(surfaceId) match
      case Some(surface) =>
        state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id == surface.id)))
      case None =>
        val content = panelRegistry
          .get(id)
          .filter(_.supportedModes.contains(PanelDisplayMode.Palette))
          .flatMap(_.paletteContent)
          .map(_(state))
        content match
          case Some(paletteContent) =>
            val surface = UiSurface(
              id = surfaceId,
              content = paletteContent,
              presentation = SurfacePresentation.Floating(state.activeCursorPosition, SurfacePlacement.BelowCursor)
            )
            state.copy(runtime = state.runtime.copy(uiSurfaces = upsertSurface(state.runtime.uiSurfaces, surface)))
          case None =>
            state

  /** Declares a pane's removal as undoable at the point of change (#1016), the same way `EditorEditSupport` does for
    * buffer edits: capturing the pre-removal `Layout`/`Focus` before calling the already-correct `removeFocusedPane`,
    * and skipping the effect entirely when there was no pane to remove (`removeFocusedPane` left state unchanged).
    */
  private def closePaneResult(state: AppState): ReducerResult =
    val updatedState = EditorState.removeFocusedPane(state)
    if updatedState == state then ReducerResult.noEffects(state)
    else
      val entry = HistoryEntry.PaneClose(state.persisted.layout, state.persisted.focus)
      ReducerResult.withEffect(updatedState, AppEffect.Undo(UndoEffect.RecordBoundary(entry, EditGrouping.Standalone)))

  private def closeTabState(state: AppState, registry: CommandRegistry): AppState =
    val closedState = EditorState.closeFocusedTab(state)
    if closedState.persisted.layout.activeEditorPaneId.isDefined then closedState
    else toggleCommandRunner(closedState, registry)

  /** Mouse close-by-id (issue #1078): identical to `closeTabState`'s wrap around `closeFocusedTab` -- same empty-editor
    * fallback -- but around `EditorState.closeBuffer` with a `bufferId` the tab-bar resolved directly, rather than only
    * the currently focused one.
    */
  private def closeTabByIdState(state: AppState, registry: CommandRegistry, bufferId: BufferId): AppState =
    val closedState = EditorState.closeBuffer(state, bufferId)
    if closedState.persisted.layout.activeEditorPaneId.isDefined then closedState
    else toggleCommandRunner(closedState, registry)

  private def asCommandRunner(surface: UiSurface): Option[(UiSurface, CommandRunner)] =
    surface.content match
      case SurfaceContent.CommandPalette(runner) => Some((surface, runner))
      case _                                     => None

  private def isModalWorkflow(content: SurfaceContent): Boolean =
    content match
      case SurfaceContent.ModalWorkflow(_) => true
      case _                               => false

  private def upsertSurface(surfaces: List[UiSurface], surface: UiSurface): List[UiSurface] =
    surfaces.movedToEndWhere(_.id == surface.id)(surface)
