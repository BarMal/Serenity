package com.serenity.state.models

import com.serenity.frontend.FrontendCapabilities
import com.serenity.markdown.MarkdownBlockIndexMemo
import com.serenity.project.ProjectPresence
import com.serenity.text.{RangeStatisticsMemo, SectionWordMemo}
import com.serenity.ui.layout.{AnchorWrapCache, ChromeLayoutMemo, ProseGlyphWidths, ViewportSize}

/** State that is never persisted -- reset to defaults (or recomputed) on every session restore. */
final case class Runtime(
    uiSurfaces: List[UiSurface] = List.empty,
    // The explicit modal layer (#814): blocking dialogs (ModalStateReducer.isBlocking), ordered parent-to-topmost.
    // Structurally separate from uiSurfaces -- never persisted, matching every other transient dialog.
    modalStack: List[ModalDialog] = List.empty,
    actionStack: List[AppAction] = Nil,
    viewportSize: Option[ViewportSize] = None,
    nextBufferId: BufferId = BufferId(0),
    // The tab the explorer last opened as a preview, which the next preview replaces; never saved with the workspace.
    previewTab: Option[PreviewTab] = None,
    nextPaneId: PaneId = PaneId(0),
    nextSurfaceId: SurfaceIdSupply = SurfaceIdSupply.initial,
    appQuestions: AppQuestions = AppQuestions(),
    clipboard: Option[String] = None,
    // Never persisted: recent copies for Paste from History. Its newest entry also says whether `clipboard` still holds
    // a whole-line copy, which pastes above the caret line (#1962).
    clipboardHistory: ClipboardHistory = ClipboardHistory.empty,
    // Never persisted: counts Copy and Cut so the system clipboard is rewritten for each, even for text it already
    // holds, which another application may have replaced since.
    clipboardExports: Long = 0L,
    focusHistory: List[Focus] = List.empty,
    navigation: NavigationHistory = NavigationHistory(),
    typingActivity: TypingActivity = TypingActivity.idle,
    // Never persisted: the word being typed, held back from its spell-check mark until the caret leaves it.
    wordInProgress: WordInProgress = WordInProgress.Idle,
    editClock: EditClock = EditClock(),
    // Theme discovery/loading state (issue #1693): grouped into its own sub-record since the available
    // theme names and the most recently requested theme are written together from
    // `ThemeStateReducer`/`StateManagerSurfacePopupEffects`'s theme-listing effect. See `ThemeDiscoveryState`'s own doc comment.
    themeDiscovery: ThemeDiscoveryState = ThemeDiscoveryState(),
    // LSP diagnostics and semantic tokens (issue #1693): grouped into their own sub-record since both are written
    // from the same `SystemEventReducer` LSP handling and read back together by `AppState.annotationIndex`/
    // `semanticTokensAvailability`.
    languageService: LanguageServiceState = LanguageServiceState(),
    // Never persisted -- set once at startup from the selected `Frontend` (see AppRuntime.run/AppStartup.initializeState,
    // issue #1669) so settings-surface rendering can hide or annotate controls that are inert in cell space
    // (typography), geometry can be measured on the right grid, and
    // `CommandRunnerReducer.assignRecordedBinding` can warn when a just-recorded bare-modifier chord can't fire at the
    // negotiated keyboard tier (issue #1194) -- all without threading a `Frontend` instance itself, or `AppConfig`,
    // into the pure core.
    capabilities: FrontendCapabilities = FrontendCapabilities.gui,
    // Pointer/gesture state (issue #1693): the editor position under the mouse, the in-progress tab-drag gesture, and
    // the experimental cursor-peek prototype's timing/anchor fields are grouped into their own sub-record since
    // `TabDragSession`'s doc comment already named all five as "every other transient mouse-interaction state" before
    // this grouping existed. See `PointerGestureState`'s own doc comment.
    pointerGesture: PointerGestureState = PointerGestureState(),
    // The UI-preset apply whose preset is still being loaded off the dispatcher (#1697), so its result can be dropped
    // once a later apply has been requested. Cleared when that request resolves.
    pendingUiPresetApply: Option[Long] = None,
    projectTasks: ProjectTasks = ProjectTasks(),
    // Never persisted: set once at startup when this launch is in safe mode, so the status line can say so.
    safeMode: Boolean = false,
    // Refreshed each time the command palette opens, which is where project commands are offered.
    projectPresence: ProjectPresence = ProjectPresence.Unchecked,
    // Never persisted: whether a chapter note's overview is painted, faded, under an empty chapter. The notes themselves
    // are untouched by hiding the ghosts.
    chapterGhostsVisible: Boolean = true,
    // Never persisted: whether keyword occurrences are highlighted while the notes pane is open on their document.
    keywordHighlightsVisible: Boolean = true,
    // Never persisted: the pane showing chapter notes, and whether it follows the cursor's chapter or is pinned.
    notesPane: Option[NotesPane] = None,
    // Never persisted: the paned buffers' indexes as of the last commit (#1864), so the copies made in between reuse
    // them. See `AppState.withBufferIndexesRefreshed`.
    bufferIndexMemos: BufferIndexMemos = BufferIndexMemos.empty,
    // Never persisted: the Markdown block index of recently indexed content, so caret movement need not rescan it.
    markdownBlockIndexes: MarkdownBlockIndexMemo = MarkdownBlockIndexMemo(),
    // Never persisted: the last word/character count of a selection, so the status line need not recount it every frame.
    rangeStatistics: RangeStatisticsMemo = RangeStatisticsMemo(),
    // Never persisted: each outline section's word count, so an outline refresh counts only the sections an edit changed.
    sectionWords: SectionWordMemo = SectionWordMemo(),
    // Never persisted: the headings of the book beside the focused document (#3225), as last read from disk.
    bookOutline: Option[BookOutline] = None,
    // Never persisted: what the cursor readout says where the caret last rested (#3225).
    cursorReadout: Option[CursorReadout] = None,
    // Never persisted: the last chrome layouts, which one keystroke's scene, hit-testing and accessibility paths share.
    chromeLayouts: ChromeLayoutMemo = ChromeLayoutMemo(),
    // Never persisted: the wraps measured while locating a caret, which are a function of the state alone.
    anchorWraps: AnchorWrapCache = AnchorWrapCache()(),
    // Never persisted: the prose font's measured widths, which only a font change alters.
    proseGlyphWidths: ProseGlyphWidths = ProseGlyphWidths(),
    // Never persisted: the notes pane's source headings as of its last retarget (#1848). See `NotesPaneSync`.
    chapterHeadingMemo: ChapterHeadingMemo = ChapterHeadingMemo.empty,
    // Never persisted: whether resolved comments still show in the lens, the highlights and comment navigation. Resolved
    // comments stay in the buffer either way.
    resolvedCommentsVisible: Boolean = false,
    // Never persisted: the settings value the command runner is previewing, with the config and theme to save instead.
    pendingSetting: Option[PendingSetting] = None,
    // The chrome summoned over the config. Only what is locked is written to the session (`SessionState.lockedChrome`);
    // the config file is never touched by it.
    summons: ChromeSummons = ChromeSummons.empty,
    // Never persisted: the menu bar the application draws for a window without its own, and which of its menus is open.
    menuBar: MenuBarState = MenuBarState.Off,
    // Never persisted: the title bar the application draws for a window that leaves it one.
    titleBar: TitleBarState = TitleBarState(),
    // Never persisted: the input method's uncommitted text (#2008). The buffer holds none of it until the commit.
    composition: Option[Composition] = None,
    // The input method started a composition where the editor takes no text, and was told to end it: its composing
    // events are ignored until it commits or cancels.
    compositionRefused: Boolean = false,
    // Never persisted: the same for a focused field. See `AppState.focusedFieldPreedit`.
    fieldPreedit: Option[FieldPreedit] = None
):

  def compositionEnded: Runtime = copy(composition = None, compositionRefused = false, fieldPreedit = None)

  /** A typed character restarts the quiet window for cursor-adjacent surfaces. */
  def observeTyping(nowNanos: Long): Runtime =
    copy(typingActivity = typingActivity.observed(nowNanos))

  def observeEditKey(nowNanos: Long): Runtime =
    copy(editClock = editClock.observed(nowNanos))
