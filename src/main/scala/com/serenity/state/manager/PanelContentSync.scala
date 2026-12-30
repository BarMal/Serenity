package com.serenity.state.manager

import java.nio.file.Path

import com.serenity.lsp.config.LanguageId
import com.serenity.lsp.model.{Diagnostic as LspDiagnostic, DiagnosticSeverity as LspSeverity}
import com.serenity.state.models.*
import com.serenity.ui.layout.{Diagnostic, DiagnosticSeverity, DirectoryTreeData, Location, Symbol}

/** Keeps docked panels that derive from the active document -- outline, comments, diagnostics, markdown preview -- in
  * step with it, and project output in step with the latest task output, and marks every directory a docked explorer
  * shows but hasn't listed as loading, whatever docked it (a pin, a restored session, a UI preset) or expanded it. Runs
  * on every commit, so no event source has to remember to refresh them, and recomputes a panel only when something it
  * derives from actually changed: a panel's stored content is otherwise left exactly as it was.
  *
  * Follows the active editor pane rather than the focused one, so focusing a panel doesn't empty it. An outline is
  * re-parsed synchronously only when the active document switches; an edit instead makes [[outlineRefreshDue]] ask for
  * a debounced re-parse, since a novel-length document takes around 10ms to parse -- too long for every keystroke.
  */
private[manager] object PanelContentSync:

  def synced(state: AppState, previous: AppState): AppState =
    val source         = state.activeBuffer
    val previousSource = previous.activeBuffer
    val updated = state.runtime.uiSurfaces.map {
      case surface @ UiSurface(_, content, SurfacePresentation.Docked, _) =>
        refreshed(content, state, source, previous, previousSource).fold(surface) { next =>
          val kept = if sourceSwitched(source, previousSource) then next else withHighlightKept(content, next)
          surface.copy(content = kept)
        }
      case surface => surface
    }
    if updated.corresponds(state.runtime.uiSurfaces)(_ eq _) then state
    else state.copy(runtime = state.runtime.copy(uiSurfaces = updated))

  /** The directories docked explorers show a listing of, to watch for changes made outside the editor. */
  def explorerWatchDirectories(state: AppState): Set[Path] =
    dockedTrees(state).flatMap((_, tree) => tree.entries.keySet.intersect(tree.shownExpanded)).toSet

  /** Marks each of `directories` a docked explorer has listed as stale, so it is listed again. */
  def withStaleDirectories(state: AppState, directories: Set[Path]): AppState =
    val updated = state.runtime.uiSurfaces.map {
      case surface @ UiSurface(
            _,
            SurfaceContent.DirectoryTree(tree, selectedPath, scroll),
            SurfacePresentation.Docked,
            _
          ) if directories.exists(tree.entries.contains) =>
        val stale = tree.stale ++ directories.filter(tree.entries.contains)
        surface.copy(content = SurfaceContent.DirectoryTree(tree.copy(stale = stale), selectedPath, scroll))
      case surface => surface
    }
    state.copy(runtime = state.runtime.copy(uiSurfaces = updated))

  /** Every directory a docked explorer started waiting on in this commit, for the caller to list. */
  def explorerListingsDue(state: AppState, previous: AppState): List[(SurfaceId, Path)] =
    val previouslyLoading = explorerLoading(previous).toMap
    explorerLoading(state).flatMap { (surfaceId, loading) =>
      (loading -- previouslyLoading.getOrElse(surfaceId, Set.empty)).toList.sorted.map(surfaceId -> _)
    }

  /** The active buffer, when a docked outline shows it and it changed, was switched to, or the outline was just docked:
    * the commit showed its headings, and only the re-parse counts their sections.
    */
  def outlineRefreshDue(state: AppState, previous: AppState): Option[BufferId] =
    val source = state.activeBuffer
    source
      .filter(_ => hasDockedOutline(state))
      .filter(current =>
        !hasDockedOutline(previous) || sourceSwitched(source, previous.activeBuffer) ||
          previous.activeBuffer.exists(prior => documentChanged(current, prior)) ||
          outlineScope(state) != outlineScope(previous) ||
          (outlineScope(state).contains(OutlineScope.Book) &&
            !(state.runtime.bookOutline eq previous.runtime.bookOutline))
      )
      .map(_.id)

  /** The docked outline's rows for `buffer`, counted, in the scope it shows -- what the debounced re-parse posts. */
  def countedOutlineRows(state: AppState, buffer: Buffer): (OutlineScope, List[Symbol]) =
    val scope = outlineScope(state).getOrElse(OutlineScope.Document)
    scope -> OutlineRows.scoped(state, buffer, PanelSymbolLookup.countedOutlineSymbols(state, buffer), scope)

  /** Toggle Outline Scope (#3225): the docked outline lists the book instead of the document, or the reverse. */
  def withOutlineScopeToggled(state: AppState): AppState =
    val updated = state.runtime.uiSurfaces.map {
      case surface @ UiSurface(_, outline: SurfaceContent.Outline, SurfacePresentation.Docked, _) =>
        surface.copy(content = outlineContent(state, state.activeBuffer, outline.scope.toggled))
      case surface => surface
    }
    state.copy(runtime = state.runtime.copy(uiSurfaces = updated))

  private def outlineScope(state: AppState): Option[OutlineScope] =
    state.runtime.uiSurfaces.collectFirst {
      case UiSurface(_, outline: SurfaceContent.Outline, SurfacePresentation.Docked, _) => outline.scope
    }

  /** Applies a debounced re-parse, unless the buffer is no longer active or has been edited since it was parsed. */
  def withRefreshedOutline(
    state: AppState,
    bufferId: BufferId,
    contentVersion: Long,
    symbols: List[Symbol],
    scope: OutlineScope = OutlineScope.Document
  ): AppState =
    val current =
      state.activeBuffer.exists(buffer => buffer.id == bufferId && buffer.document.contentVersion == contentVersion)
    if !current then state
    else
      val updated = state.runtime.uiSurfaces.map {
        case surface @ UiSurface(_, outline: SurfaceContent.Outline, SurfacePresentation.Docked, _)
            if outline.scope == scope && outline.symbols != symbols =>
          surface.copy(content = withHighlightKept(outline, SurfaceContent.Outline(symbols, scope = scope)))
        case surface => surface
      }
      if updated.corresponds(state.runtime.uiSurfaces)(_ eq _) then state
      else state.copy(runtime = state.runtime.copy(uiSurfaces = updated))

  /** The outline as a commit can afford it: headings without section counts, which the re-parse [[outlineRefreshDue]]
    * asks for adds in the background.
    */
  def outlineContent(source: Option[Buffer]): SurfaceContent.Outline =
    SurfaceContent.Outline(source.map(PanelSymbolLookup.outlineSymbolsForBuffer).getOrElse(Nil))

  /** [[outlineContent]] in `scope`: the book's rows around the document's own when it lists the book. */
  def outlineContent(state: AppState, source: Option[Buffer], scope: OutlineScope): SurfaceContent.Outline =
    SurfaceContent.Outline(
      source
        .map(buffer => OutlineRows.scoped(state, buffer, PanelSymbolLookup.outlineSymbolsForBuffer(buffer), scope))
        .getOrElse(Nil),
      scope = scope
    )

  def commentsContent(source: Option[Buffer]): SurfaceContent.Comments =
    SurfaceContent.Comments(source.map(PanelSymbolLookup.commentSymbolsForBuffer).getOrElse(Nil))

  def diagnosticsContent(state: AppState, source: Option[Buffer]): SurfaceContent.Diagnostics =
    SurfaceContent.Diagnostics(sourceDiagnostics(state, source).map(asPanelDiagnostic))

  def markdownPreviewContent(buffer: Buffer): SurfaceContent.MarkdownPreview =
    val title = buffer.document.filePath.flatMap(path => Option(path.getFileName).map(_.toString)).getOrElse("Untitled")
    SurfaceContent.MarkdownPreview(buffer.id, title)

  private def refreshed(
    content: SurfaceContent,
    state: AppState,
    source: Option[Buffer],
    previous: AppState,
    previousSource: Option[Buffer]
  ): Option[SurfaceContent] =
    content match
      case outline: SurfaceContent.Outline if sourceSwitched(source, previousSource) =>
        Some(outlineContent(state, source, outline.scope))
      case SurfaceContent.Comments(_, _, _) if commentsChanged(source, previousSource) =>
        Some(commentsContent(source))
      case SurfaceContent.Diagnostics(_, _, _)
          if sourceSwitched(source, previousSource) ||
            !(sourceDiagnostics(state, source) eq sourceDiagnostics(previous, source)) =>
        Some(diagnosticsContent(state, source))
      case SurfaceContent.DirectoryTree(tree, selectedPath, scroll) if tree.awaitingListing.nonEmpty =>
        Some(SurfaceContent.DirectoryTree(tree.listingRequested(tree.awaitingListing), selectedPath, scroll))
      case SurfaceContent.Terminal(shown, cursor)
          if state.runtime.projectTasks.terminalText != previous.runtime.projectTasks.terminalText =>
        // Scrolled back (the cursor short of the end), the panel stays where it is; otherwise it follows the output.
        ProjectTaskTransitions.terminalContent(state) match
          case SurfaceContent.Terminal(latest, _) if cursor < shown.length =>
            Some(SurfaceContent.Terminal(latest, cursor.min(latest.length)))
          case latest => Some(latest)
      case SurfaceContent.MarkdownPreview(bufferId, _) =>
        source
          .filter(buffer => buffer.id != bufferId && buffer.document.language.contains(LanguageId.Markdown))
          .map(markdownPreviewContent)
      case _ => None

  /** `next` scrolled where `previous` was, and still highlighting the row `previous` had highlighted when that row is
    * still listed.
    */
  def withHighlightKept(previous: SurfaceContent, next: SurfaceContent): SurfaceContent =
    (previous, next) match
      case (SurfaceContent.Outline(_, at, scroll, _), outline @ SurfaceContent.Outline(symbols, _, _, _)) =>
        outline.copy(activeLocation = at.filter(location => symbols.exists(_.location == location)), scroll = scroll)
      case (SurfaceContent.Comments(_, at, scroll), SurfaceContent.Comments(symbols, _, _)) =>
        SurfaceContent.Comments(symbols, at.filter(location => symbols.exists(_.location == location)), scroll)
      case (SurfaceContent.Diagnostics(_, at, scroll), SurfaceContent.Diagnostics(issues, _, _)) =>
        SurfaceContent.Diagnostics(issues, at.filter(location => issues.exists(_.location == location)), scroll)
      case _ => next

  private def sourceSwitched(source: Option[Buffer], previousSource: Option[Buffer]): Boolean =
    source.map(_.id) != previousSource.map(_.id)

  private def explorerLoading(state: AppState): List[(SurfaceId, Set[Path])] =
    dockedTrees(state).map((id, tree) => id -> tree.loading)

  private def dockedTrees(state: AppState): List[(SurfaceId, DirectoryTreeData)] =
    state.runtime.uiSurfaces.collect {
      case UiSurface(id, SurfaceContent.DirectoryTree(tree, _, _), SurfacePresentation.Docked, _) => id -> tree
    }

  private def hasDockedOutline(state: AppState): Boolean =
    state.runtime.uiSurfaces.exists {
      case UiSurface(_, SurfaceContent.Outline(_, _, _, _), SurfacePresentation.Docked, _) => true
      case _                                                                               => false
    }

  private def documentChanged(current: Buffer, prior: Buffer): Boolean =
    !(current.document.content eq prior.document.content) ||
      current.document.language != prior.document.language ||
      !(current.richText eq prior.richText) ||
      !(current.annotations eq prior.annotations)

  private def commentsChanged(source: Option[Buffer], previousSource: Option[Buffer]): Boolean =
    sourceSwitched(source, previousSource) || (source, previousSource).match
      case (Some(current), Some(prior)) =>
        !(current.annotations.documentComments eq prior.annotations.documentComments)
      case _ => false

  private def sourceDiagnostics(state: AppState, source: Option[Buffer]): List[LspDiagnostic] =
    source
      .flatMap(buffer =>
        state.runtime.languageService.diagnosticsState.diagnostics.get(state.runtime.bufferIndexMemos.uriFor(buffer))
      )
      .fold(Nil)(_.all)

  private def asPanelDiagnostic(diagnostic: LspDiagnostic): Diagnostic =
    Diagnostic(
      message = diagnostic.message,
      severity = diagnostic.severity.fold(DiagnosticSeverity.Error)(asPanelSeverity),
      location = Location(diagnostic.range.start.line, diagnostic.range.start.character)
    )

  // LSP says a diagnostic with no severity is for the client to interpret; an error is the conservative reading.
  private def asPanelSeverity(severity: LspSeverity): DiagnosticSeverity =
    severity match
      case LspSeverity.Error       => DiagnosticSeverity.Error
      case LspSeverity.Warning     => DiagnosticSeverity.Warning
      case LspSeverity.Information => DiagnosticSeverity.Info
      case LspSeverity.Hint        => DiagnosticSeverity.Hint
