package com.serenity.state.manager

import java.nio.file.Path

import com.serenity.command.CommandRegistry
import com.serenity.config.{AppConfig, SpellCheckDictionaryFingerprint}
import com.serenity.io.ProjectFileListing
import com.serenity.keystroke.events.RunnerBindingRecordingExpired
import com.serenity.lsp.client.DocumentUri
import com.serenity.project.{ProjectPresence, ProjectTaskResult}
import com.serenity.rope.Rope
import com.serenity.session.SessionMetadata
import com.serenity.spellcheck.{SpellChecker, SpellPreview}
import com.serenity.state.models.{
  AppState,
  BookOutline,
  Buffer,
  BufferId,
  FileWorkflowState,
  FindMatches,
  FindResult,
  FindSearchPurpose,
  FindSearchRequest,
  ListPicker,
  OutlineScope,
  ReadoutAnchor,
  SessionListPurpose,
  SpellCheckCacheEntry,
  SpellCheckFingerprint,
  SurfaceId,
  Viewport,
  WritingDays
}
import com.serenity.state.reducers.{
  CommandRunnerReducer,
  ModalEventReducer,
  NoticeReducer,
  PendingRename,
  PinnedPanelContentReducer,
  ReducerResult,
  RenameEditReducer,
  ThemeStateReducer
}
import com.serenity.text.TextEncoding
import com.serenity.ui.layout.{DirEntry, Symbol, WrappedLineCache}
import com.serenity.ui.presets.UiPreset
import com.serenity.ui.theme.Theme

/** What a background lane job hands back to the dispatcher (#1697). Each result carries the version it was computed
  * against, and [[EffectResult.applyIfCurrent]] drops it once that version is no longer the live one: a lane's newer
  * job cancels an older one, but a result already posted before the cancel still reaches the dispatcher.
  */
private[manager] enum EffectResult:
  case FindSearchCompleted(request: FindSearchRequest, matches: FindMatches)

  /** The page a preview of `request` takes the view to has been laid out, for the match `shown` and from the view
    * `from` the preview landed in: the view goes there if find still shows that match and the view is still `from`.
    */
  case FindPreviewLaidOut(request: FindSearchRequest, shown: FindResult, from: Viewport)

  /** The outline of `bufferId` as of `contentVersion`, for docked outline panels. */
  case OutlineRefreshed(
      bufferId: BufferId,
      contentVersion: Long,
      symbols: List[Symbol],
      scope: OutlineScope = OutlineScope.Document
  )

  /** The book beside documents in `folder` (#3225), or `None` when that folder holds none. */
  case BookOutlineRead(folder: java.nio.file.Path, book: Option[BookOutline])

  /** The caret came to rest at `anchor` (#3225): the readout is read there if the caret is still there. */
  case ReadoutRested(anchor: ReadoutAnchor)

  /** Today's count of words is due (#3225), taken `at` this wall-clock time of the document focused when it lands. */
  case WordsCounted(at: java.time.ZonedDateTime)

  case DocumentAnalysisCompleted(
      analyzed: Map[DocumentUri, SpellCheckCacheEntry],
      expected: Map[DocumentUri, SpellCheckFingerprint],
      dictionaryFingerprints: List[SpellCheckDictionaryFingerprint]
  )

  /** The lines on screen of documents just opened, checked ahead of the rest of them (#3225). */
  case SpellPreviewed(previews: List[SpellPreview])

  // File I/O (#1671, #1672): posted by StateManagerFilePersistence's file-lane jobs; see FileResults.
  case FileSaved(save: FileSave, saved: Buffer)
  case FileSaveFailed(save: FileSave, error: Throwable)
  case FileReloaded(bufferId: BufferId, path: Path, contentAtRequest: Rope, disk: Buffer)

  /** A kept version of the buffer's file, read back, to put into the buffer as one undoable edit (#1208). */
  case VersionRestored(bufferId: BufferId, version: Buffer)

  /** A reopen as `encoding` found the file's bytes don't fit it (#1627). */
  case FileReopenFailed(bufferId: BufferId, encoding: TextEncoding)
  case FileLoaded(path: Path, loaded: Buffer, intent: OpenIntent = OpenIntent.Tab)
  case FileLoadFailed(path: Path, error: Throwable)

  /** The files a rename names that no buffer held are open now, so its remaining edits can be applied (#1965). */
  case RenameFilesOpened(pending: PendingRename)

  /** A preset store operation finished: `previews` is the store's listing afterwards, when it was read. Always applied,
    * so a failed write is still reported.
    */
  case UiPresetFeedback(previews: Option[List[UiPreset.Preview]], context: UiPresetContext)
  case UiPresetReviewReady(preset: UiPreset)
  case UiPresetApplyResolved(request: Long, resolution: UiPresetApplyResolution)

  // ---- Explorer and theme results (#1697 Wave 3: explorer/theme lanes) ----
  /** A docked explorer's listing of `path`, or why it could not be read. */
  case ExplorerListed(surfaceId: SurfaceId, path: Path, listing: Either[String, List[DirEntry]])
  case ExplorerFileMoved(source: Path)
  case ThemeLoaded(requestedName: String, theme: Theme)
  case ThemeReloaded(requestedName: String, theme: Theme)
  case ThemeNamesListed(names: List[String])
  // ---- end explorer and theme results ----

  // File dialog (#1697 Wave 3): posted by StateManagerFileWorkflow's lane jobs, each for the dialog `surfaceId` showing
  // the input `requested`; dropped once the dialog is gone or shows other input. See FileWorkflowTransitions.
  case FileWorkflowListed(surfaceId: SurfaceId, requested: FileWorkflowState, listing: FileWorkflowListing)
  case FileWorkflowTargetResolved(surfaceId: SurfaceId, requested: FileWorkflowState, target: FileWorkflowTarget)

  case FileWorkflowProjectRootResolved(
      surfaceId: SurfaceId,
      requested: FileWorkflowState,
      target: Path,
      isDirectory: Boolean
  )

  // Named sessions (#1390, #1697 Wave 3): posted by StateManagerWorkflowCapability's Session-lane jobs. A listing fills
  // the picker it was taken for, and a session picked from a picker loads only while that picker still waits on it.
  // See SessionWorkflowTransitions.
  case SessionsListed(pickerId: SurfaceId, purpose: SessionListPurpose, listing: Either[String, List[SessionMetadata]])
  case NamedSessionLoaded(pickerId: Option[SurfaceId], restored: Option[AppState])

  /** The "Go to File" finder `pickerId`'s walk of `root`, or why it failed; dropped once that finder has closed. See
    * FileFinderTransitions.
    */
  case FilesListed(pickerId: SurfaceId, root: Path, listing: Either[String, ProjectFileListing])

  /** The list picker `pickerId` recomputed for `query`; dropped unless that picker is open and still holds `query`. See
    * PickerSearchTransitions.
    */
  case PickerSearched(pickerId: SurfaceId, query: String, searched: ListPicker)

  // What opening the command palette loads (#1911): each result is for the palette `surfaceId` it was started by, and
  // is dropped once that palette has closed. See CommandRunnerOpening.
  case CommandRunnerPresetsListed(surfaceId: SurfaceId, previews: List[UiPreset.Preview])
  case ProjectPresenceDetected(surfaceId: SurfaceId, presence: ProjectPresence)

  /** The session as `saved` has been written; the start page replaces the editor if it is still what was saved. See
    * StartPageTransitions.
    */
  case StartPageReady(saved: AppState, readableRecentFiles: List[Path], readableRecentFolders: List[Path])

  // Project tasks (#1697 Wave 3): posted by `LaneKey.Project` jobs; see ProjectTaskTransitions.
  /** Output the task wrote since its previous batch. */
  case ProjectTaskOutput(taskId: Long, chunk: String)
  case ProjectTaskFinished(taskId: Long, outcome: Either[Throwable, ProjectTaskResult])

  // Timers (#1697 Wave 3): posted by `LaneKey.Timer` jobs once their delay has run out.
  /** The double-tap window of the binding recorded at `recordedAtMillis` has closed. */
  case CommandRunnerBindingExpired(recordedAtMillis: Long)

  /** The config file as edited from outside. `base` is the config the file was last known to match: the edit applies
    * only while the live config is still that, so a setting changed here in the meantime is not undone by it.
    */
  case ConfigReloaded(base: Option[AppConfig], loaded: AppConfig)

  /** A notice's time ran out by `nowNanos`; every notice due by then leaves (#1717). */
  case NoticesExpired(nowNanos: Long)

/** How a loaded file takes its place: `Tab` always as a new tab; the explorer's `Keep` and `Preview` switch to the
  * file's tab when it is already open, and `Preview` otherwise opens a tab that the next preview replaces.
  */
private[manager] enum OpenIntent:
  case Tab, Keep, Preview

private[manager] object EffectResult:

  def withIntent(result: EffectResult, intent: OpenIntent): EffectResult =
    result match
      case EffectResult.FileLoaded(path, loaded, _) => EffectResult.FileLoaded(path, loaded, intent)
      case other                                    => other

  def applyIfCurrent(
    state: AppState,
    result: EffectResult,
    wrapCache: WrappedLineCache = WrappedLineCache.Uncached
  ): AppState =
    result match
      case FindSearchCompleted(request, matches) =>
        val found = ModalEventReducer.applyFindSearchResults(state, request, matches.results, matches.capped)
        val shown = CursorViewport.ensureVisibleCursors(state, found, wrapCache = wrapCache)
        // A preview's view waits for its page to be laid out (`FindPreviewLaidOut`).
        if request.purpose != FindSearchPurpose.Seed || found.eq(state) then shown
        else FindViewport.showingMatch(shown, request.bufferId, wrapCache)
      case FindPreviewLaidOut(request, shown, from) =>
        // A view the writer moved while the page was laid out stays where they put it.
        val unmoved = state.persisted.buffers.get(request.bufferId).exists(_.viewport == from)
        val current =
          ModalEventReducer.findRequestStillCurrent(state, request) &&
            ModalEventReducer.shownFindMatch(state).contains(shown)
        if unmoved && current then FindViewport.showingMatch(state, request.bufferId, wrapCache) else state
      case OutlineRefreshed(bufferId, contentVersion, symbols, scope) =>
        PanelContentSync.withRefreshedOutline(state, bufferId, contentVersion, symbols, scope)
      case BookOutlineRead(folder, book) => ManuscriptProjectSync.withBook(state, folder, book)
      case ReadoutRested(anchor)         => CursorReadoutRest.rested(state, anchor)
      case WordsCounted(at)              => WritingDays.checkpointed(state, at)
      case DocumentAnalysisCompleted(analyzed, expected, dictionaryFingerprints) =>
        SpellChecker.applyIfCurrent(state, analyzed, expected, dictionaryFingerprints)
      case SpellPreviewed(previews) => SpellPreview.published(state, previews)

      case FileSaved(save, saved) => FileResults.saved(state, save, saved)
      case FileReloaded(bufferId, path, contentAtRequest, disk) =>
        FileResults.reloaded(state, bufferId, path, contentAtRequest, disk)
      case FileReopenFailed(bufferId, encoding) => ReopenWithEncoding.withFailureShown(state, bufferId, encoding)
      case FileLoaded(path, loaded, intent)     => FileResults.loaded(state, path, loaded, intent)
      // A failed save changes nothing: the buffer stays dirty. Its error is not lost here -- it travels in the result
      // to `commitSave`, which hands it to the submitter's `onFailure` or raises it to the caller that awaited the save.
      case FileSaveFailed(_, _)         => state
      case FileLoadFailed(_, _)         => state
      case NoticesExpired(nowNanos)     => NoticeReducer.expired(state, nowNanos)
      case ConfigReloaded(base, loaded) => ConfigTransitions.reloaded(state, base, loaded)

      case UiPresetFeedback(previews, context) =>
        UiPresetTransitions.withFeedback(state, previews, context)
      case UiPresetReviewReady(preset) =>
        UiPresetTransitions.openDiffReview(state, preset)
      case UiPresetApplyResolved(request, resolution) =>
        UiPresetTransitions.resolveApply(state, request, resolution)

      // ---- Explorer and theme results (#1697 Wave 3: explorer/theme lanes) ----
      case ExplorerListed(surfaceId, path, listing) =>
        PinnedPanelContentReducer.applyListing(surfaceId, path, listing, state)
      case ExplorerFileMoved(source) =>
        PinnedPanelContentReducer.forgetMovedFile(source, state).state
      case ThemeLoaded(requestedName, theme) =>
        ThemeStateReducer.applyRequestedTheme(requestedName, theme, state)
      case ThemeReloaded(requestedName, theme) =>
        ThemeStateReducer.applyRequestedTheme(requestedName, theme, state)
      case ThemeNamesListed(names) =>
        ThemeStateReducer.withAvailableThemeNames(names, state).state
      // ---- end explorer and theme results ----

      case FileWorkflowListed(surfaceId, requested, listing) =>
        FileWorkflowTransitions.withListing(state, surfaceId, requested, listing)
      case FileWorkflowTargetResolved(surfaceId, requested, target) =>
        FileWorkflowTransitions.withTargetResolved(state, surfaceId, requested, target)
      case FileWorkflowProjectRootResolved(surfaceId, requested, target, isDirectory) =>
        FileWorkflowTransitions.withProjectRootResolved(state, surfaceId, requested, target, isDirectory)

      case SessionsListed(pickerId, purpose, listing) =>
        SessionWorkflowTransitions.withSessionsListed(state, pickerId, purpose, listing)
      case NamedSessionLoaded(pickerId, restored) =>
        SessionWorkflowTransitions.withNamedSessionLoaded(state, pickerId, restored)
      case FilesListed(pickerId, root, listing) =>
        FileFinderTransitions.withFilesListed(state, pickerId, root, listing)
      case PickerSearched(pickerId, query, searched) =>
        PickerSearchTransitions.applied(state, pickerId, query, searched).state

      case CommandRunnerPresetsListed(surfaceId, previews) =>
        CommandRunnerOpening.withPresetsListed(state, surfaceId, previews)
      case ProjectPresenceDetected(surfaceId, presence) =>
        CommandRunnerOpening.withPresenceDetected(state, surfaceId, presence)
      case StartPageReady(saved, readableRecentFiles, readableRecentFolders) =>
        StartPageTransitions.withStartPageShown(state, saved, readableRecentFiles, readableRecentFolders)

      case projectTask @ (ProjectTaskOutput(_, _) | ProjectTaskFinished(_, _)) =>
        reduce(state, projectTask, wrapCache).state
      case expired: CommandRunnerBindingExpired => reduce(state, expired, wrapCache).state
      case renamed: RenameFilesOpened           => reduce(state, renamed, wrapCache).state
      case restored: VersionRestored            => reduce(state, restored, wrapCache).state

  /** [[applyIfCurrent]] together with the effects its transition emits; only the cases matched here emit any. */
  def reduce(
    state: AppState,
    result: EffectResult,
    wrapCache: WrappedLineCache = WrappedLineCache.Uncached
  ): ReducerResult =
    result match
      case PickerSearched(pickerId, query, searched) =>
        PickerSearchTransitions.applied(state, pickerId, query, searched)
      case RenameFilesOpened(pending)           => RenameEditReducer.afterOpening(pending, state)
      case VersionRestored(bufferId, version)   => VersionRestore.restored(state, bufferId, version)
      case ProjectTaskOutput(taskId, chunk)     => ProjectTaskTransitions.outputArrived(state, taskId, chunk)
      case ProjectTaskFinished(taskId, outcome) => ProjectTaskTransitions.finished(state, taskId, outcome)
      case CommandRunnerBindingExpired(recordedAtMillis) =>
        CommandRunnerReducer.reduce(
          RunnerBindingRecordingExpired(recordedAtMillis),
          state,
          CommandRegistry.withToggleUI
        )
      case other => ReducerResult.noEffects(applyIfCurrent(state, other, wrapCache = wrapCache))
