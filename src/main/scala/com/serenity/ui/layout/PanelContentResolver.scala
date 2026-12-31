package com.serenity.ui.layout

import com.serenity.state.models.*
import com.serenity.ui.widget.{ListScroll, SelectableList}

/** Resolves the fixed-shape informational panels -- directory listings/trees, the terminal, outline/comments/
  * diagnostics lists, the shortcuts reference, and the tab/recent-files corner widgets -- into overlay rows. Split out
  * of `SurfaceContentResolver` to keep that file's dispatcher readable -- see the doc comment there.
  */
private[layout] object PanelContentResolver:

  def resolveDirectoryListing(
    rect: LayoutRect,
    mode: SurfaceRenderMode,
    rootName: String,
    entryNames: List[String],
    selectedName: Option[String]
  ): ResolvedSurfaceContent =
    val layoutKind = SurfaceLayoutKind.classify(rect)
    val lines = (mode, layoutKind) match
      case (SurfaceRenderMode.Floating, SurfaceLayoutKind.Horizontal) =>
        List(s"$rootName  ${entryNames.take(4).mkString(" | ")}")
      case (SurfaceRenderMode.Floating, SurfaceLayoutKind.Vertical) =>
        rootName :: entryNames.take(4)
      case (SurfaceRenderMode.Floating, SurfaceLayoutKind.Square) =>
        s"Directory: $rootName" :: entryNames.take(3)
      case (SurfaceRenderMode.Floating, SurfaceLayoutKind.Compact) =>
        List(s"$rootName (${entryNames.length})")
      case (SurfaceRenderMode.Pinned, SurfaceLayoutKind.Horizontal) =>
        List(entryNames.take(4).mkString(" | ")).filter(_.nonEmpty)
      case (SurfaceRenderMode.Pinned, SurfaceLayoutKind.Vertical) =>
        entryNames.take(4)
      case (SurfaceRenderMode.Pinned, SurfaceLayoutKind.Square) =>
        selectedName.map(name => s"Selected: $name").toList ++ entryNames.take(3)
      case (SurfaceRenderMode.Pinned, SurfaceLayoutKind.Compact) =>
        List(s"${entryNames.length} entries")

    ResolvedSurfaceContent(
      title = SurfaceContentResolver.titleFor(mode, rootName),
      rows = lines.map(OverlayRow(_))
    )

  /** One rendered directory-tree row paired with the filesystem path it represents -- shared by `resolveDirectoryTree`
    * (which only needs `row`) and `DirectoryTreeSurfaceComposition` (issue #819, slice 4), which also needs `path` to
    * build the row's hit region, so both build the exact same row text and clipping from one place.
    */
  final private[layout] case class DirectoryTreeRowView(row: OverlayRow, path: java.nio.file.Path)

  /** The tree's rows and the window `rect` shows of them, where `scroll` puts it. */
  private[layout] def directoryTreeWindow(
    rect: LayoutRect,
    tree: com.serenity.ui.layout.DirectoryTreeData,
    selectedPath: Option[java.nio.file.Path],
    scroll: ListScroll
  ): SelectableList[DirectoryTreeRow] =
    DirectoryTreeData.rowList(tree, selectedPath, scroll, ListPanelScrolling.itemRows(rect))

  private[layout] def directoryTreeRowViews(
    rect: LayoutRect,
    tree: com.serenity.ui.layout.DirectoryTreeData,
    selectedPath: Option[java.nio.file.Path],
    scroll: ListScroll
  ): List[DirectoryTreeRowView] =
    val window = directoryTreeWindow(rect, tree, selectedPath, scroll)
    window.visible(ListPanelScrolling.itemRows(rect)).map(_._1).toList.map { row =>
      val marker =
        if row.isDirectory then
          if row.isExpanded then "▾ "
          else if row.isLoaded then "▸ "
          else "▹ "
        else ""
      val indent   = "  " * row.depth
      val label    = s"$indent$marker${row.name}"
      val selected = selectedPath.contains(row.path)
      val status = row.failure
        .map(reason => OverlaySegment(s"  couldn't open: $reason", selected, OverlayTone.Error))
        .orElse(Option.when(row.isLoading)(OverlaySegment("  loading…", selected, OverlayTone.Muted)))
      DirectoryTreeRowView(
        row = OverlayRow(
          plainText = label + status.fold("")(_.text),
          selected = selected,
          segments = status.fold(Nil)(note => List(OverlaySegment(label, selected), note))
        ),
        path = row.path
      )
    }

  def resolveDirectoryTree(
    rect: LayoutRect,
    tree: com.serenity.ui.layout.DirectoryTreeData,
    selectedPath: Option[java.nio.file.Path],
    scroll: ListScroll
  ): ResolvedSurfaceContent =
    ResolvedSurfaceContent(
      title = None,
      rows = directoryTreeRowViews(rect, tree, selectedPath, scroll).map(_.row)
    )

  def resolveTerminal(
    rect: LayoutRect,
    mode: SurfaceRenderMode,
    buffer: String,
    cursor: Int
  ): ResolvedSurfaceContent =
    val lines = buffer.linesIterator.toList
    // `cursor` is the scroll position: the panel ends at the line it is in, so a cursor at the end shows the newest.
    val lastShown = buffer.take(cursor.max(0)).count(_ == '\n').min(lines.size - 1).max(0)
    def tail(rows: Int) =
      val shown = lines.take(lastShown + 1)
      shown.zipWithIndex.drop(math.max(0, shown.size - math.max(1, rows)))
    val shaped = SurfaceLayoutKind.classify(rect) match
      case SurfaceLayoutKind.Horizontal | SurfaceLayoutKind.Square =>
        tail(rect.height - 2).map(_._1)
      case SurfaceLayoutKind.Vertical =>
        tail(rect.height - 2).map { case (line, index) => s"${index + 1}: $line" }
      case SurfaceLayoutKind.Compact =>
        List(s"${lines.length} lines", s"line ${lastShown + 1}")

    ResolvedSurfaceContent(
      SurfaceContentResolver.titleFor(mode, panelName(PanelId.ProjectOutput)),
      rows = shaped.map(OverlayRow(_))
    )

  /** One rendered outline row paired with the index into `symbols` it represents, when the row is addressable at all --
    * `None` for the `Horizontal`/`Compact` summary rows, which have never been mouse-selectable
    * (`PinnedPanelMouseHitTesting.pinnedOutlineMouseHitAt` only ever resolves a hit for `Vertical`/`Square`). Shared by
    * `resolveOutline` (which only needs `row`) and `OutlineSurfaceComposition` (issue #819, slice 4), which also needs
    * `symbolIndex` to build a row's hit region, so both build the exact same row text from one place.
    */
  final private[layout] case class OutlineRowView(row: OverlayRow, symbolIndex: Option[Int])

  /** `row` with `symbol`'s section count set right-aligned beside it; its plain text stays the title. */
  private def withWordCount(row: OverlayRow, symbol: Symbol): OverlayRow =
    symbol.words.fold(row)(words =>
      row.copy(
        layout = OverlayRowLayout.Split,
        segments = List(
          OverlaySegment(row.plainText, selected = row.selected),
          OverlaySegment(WordCountLabel.formatted(words), selected = row.selected)
        )
      )
    )

  /** A book outline's source row (#3225): its name and words, muted, and never addressable. */
  private def sourceRow(symbol: Symbol): OutlineRowView =
    val name   = OverlaySegment(symbol.name, tone = OverlayTone.Muted)
    val words  = symbol.words.map(count => OverlaySegment(WordCountLabel.formatted(count), tone = OverlayTone.Muted))
    val layout = if words.isDefined then OverlayRowLayout.Split else OverlayRowLayout.Plain
    OutlineRowView(OverlayRow(symbol.name, segments = name :: words.toList, layout = layout), None)

  private[layout] def outlineRowViews(
    rect: LayoutRect,
    symbols: List[Symbol],
    activeLocation: Option[Location],
    scroll: ListScroll = ListScroll()
  ): List[OutlineRowView] =
    val headed = symbols.filterNot(_.kind == SymbolKind.Source)
    SurfaceLayoutKind.classify(rect) match
      case SurfaceLayoutKind.Horizontal =>
        val visibleSymbols = headed.take(4)
        val activeVisible  = visibleSymbols.exists(symbol => activeLocation.contains(symbol.location))
        List(
          visibleSymbols
            .map(symbol => if activeLocation.contains(symbol.location) then s"[${symbol.name}]" else symbol.name)
            .mkString(" | ")
        ).filter(_.nonEmpty).map(text => OutlineRowView(OverlayRow(text, selected = activeVisible), None)) match
          case Nil  => List(OutlineRowView(emptyStateRow("No headings in this document"), None))
          case rows => rows
      case SurfaceLayoutKind.Vertical | SurfaceLayoutKind.Square if symbols.isEmpty =>
        List(OutlineRowView(emptyStateRow("No headings in this document"), None))
      case SurfaceLayoutKind.Vertical =>
        val shallowest = OutlineIndent.shallowestLevel(symbols)
        windowed(symbols, ListPanelScrolling.itemRows(rect), activeLocation, scroll)(_.location).map {
          case (symbol, _) if symbol.kind == SymbolKind.Source => sourceRow(symbol)
          case (symbol, index) =>
            val active = activeLocation.contains(symbol.location)
            val prefix = if active then "> " else ""
            val text =
              if symbol.kind == SymbolKind.Heading then OutlineIndent.indented(symbol, shallowest)
              else s"${symbol.kind} ${symbol.name}"
            OutlineRowView(withWordCount(OverlayRow(s"$prefix$text", selected = active), symbol), Some(index))
        }
      case SurfaceLayoutKind.Square =>
        val shallowest = OutlineIndent.shallowestLevel(symbols)
        windowed(symbols, ListPanelScrolling.itemRows(rect), activeLocation, scroll)(_.location).map {
          case (symbol, _) if symbol.kind == SymbolKind.Source => sourceRow(symbol)
          case (symbol, index) =>
            val active = activeLocation.contains(symbol.location)
            val prefix = if active then "> " else ""
            val row    = OverlayRow(s"$prefix${OutlineIndent.indented(symbol, shallowest)}", selected = active)
            OutlineRowView(withWordCount(row, symbol), Some(index))
        }
      case SurfaceLayoutKind.Compact =>
        val current = activeLocation.flatMap(location => headed.find(_.location == location)).map(_.name)
        current match
          case Some(name) =>
            List(
              OutlineRowView(OverlayRow(s"${headed.length} symbols", selected = true), None),
              OutlineRowView(OverlayRow(name), None)
            )
          case None =>
            List(OutlineRowView(OverlayRow(s"${headed.length} symbols"), None))

  def resolveOutline(
    rect: LayoutRect,
    mode: SurfaceRenderMode,
    symbols: List[Symbol],
    activeLocation: Option[Location],
    scroll: ListScroll = ListScroll()
  ): ResolvedSurfaceContent =
    ResolvedSurfaceContent(
      SurfaceContentResolver.titleFor(mode, panelName(PanelId.Outline)),
      rows = outlineRowViews(rect, symbols, activeLocation, scroll).map(_.row)
    )

  /** One rendered comments row paired with the index into `symbols` it represents, when the row is addressable at all
    * -- `None` for the `Horizontal`/`Compact` summary rows, which have never been mouse-selectable
    * (`PinnedPanelMouseHitTesting.pinnedCommentsMouseHitAt` only ever resolves a hit for `Vertical`/`Square`). Shared
    * by `resolveComments` (which only needs `row`) and `CommentsSurfaceComposition` (issue #819, slice 5), which also
    * needs `symbolIndex` to build a row's hit region, so both build the exact same row text from one place.
    */
  final private[layout] case class CommentsRowView(row: OverlayRow, symbolIndex: Option[Int])

  private[layout] def commentsRowViews(
    rect: LayoutRect,
    symbols: List[Symbol],
    activeLocation: Option[Location],
    scroll: ListScroll = ListScroll()
  ): List[CommentsRowView] =
    SurfaceLayoutKind.classify(rect) match
      case SurfaceLayoutKind.Horizontal =>
        val visibleSymbols = symbols.take(4)
        val activeVisible  = visibleSymbols.exists(symbol => activeLocation.contains(symbol.location))
        List(
          visibleSymbols
            .map(symbol => if activeLocation.contains(symbol.location) then s"[${symbol.name}]" else symbol.name)
            .mkString(" | ")
        ).filter(_.nonEmpty).map(text => CommentsRowView(OverlayRow(text, selected = activeVisible), None)) match
          case Nil  => List(CommentsRowView(emptyStateRow("No comments in this document"), None))
          case rows => rows
      case SurfaceLayoutKind.Vertical | SurfaceLayoutKind.Square if symbols.isEmpty =>
        List(CommentsRowView(emptyStateRow("No comments in this document"), None))
      case SurfaceLayoutKind.Vertical | SurfaceLayoutKind.Square =>
        windowed(symbols, ListPanelScrolling.itemRows(rect), activeLocation, scroll)(_.location).map {
          case (symbol, index) =>
            val active = activeLocation.contains(symbol.location)
            val prefix = if active then "> " else ""
            CommentsRowView(OverlayRow(s"$prefix${symbol.name}", selected = active), Some(index))
        }
      case SurfaceLayoutKind.Compact =>
        val current = activeLocation.flatMap(location => symbols.find(_.location == location)).map(_.name)
        current match
          case Some(name) =>
            List(
              CommentsRowView(OverlayRow(s"${symbols.length} comments", selected = true), None),
              CommentsRowView(OverlayRow(name), None)
            )
          case None =>
            List(CommentsRowView(OverlayRow(s"${symbols.length} comments"), None))

  def resolveComments(
    rect: LayoutRect,
    mode: SurfaceRenderMode,
    symbols: List[Symbol],
    activeLocation: Option[Location],
    scroll: ListScroll = ListScroll()
  ): ResolvedSurfaceContent =
    ResolvedSurfaceContent(
      SurfaceContentResolver.titleFor(mode, panelName(PanelId.Comments)),
      rows = commentsRowViews(rect, symbols, activeLocation, scroll).map(_.row)
    )

  /** One rendered diagnostics row paired with the index into `issues` it represents, when the row is addressable at all
    * -- `None` for `Horizontal`/`Compact`'s summary-only rows and `Square`'s leading count row, which have never been
    * mouse-selectable (`PinnedPanelMouseHitTesting.pinnedDiagnosticsMouseHitAt` only ever resolves a hit for `Vertical`
    * rows, or `Square` rows past the first). Shared by `resolveDiagnostics` (which only needs `row`) and
    * `DiagnosticsSurfaceComposition` (issue #819, slice 4), which also needs `issueIndex` to build a row's hit region,
    * so both build the exact same row text from one place.
    */
  final private[layout] case class DiagnosticsRowView(row: OverlayRow, issueIndex: Option[Int])

  private[layout] def diagnosticsRowViews(
    rect: LayoutRect,
    issues: List[com.serenity.ui.layout.Diagnostic],
    activeLocation: Option[Location],
    scroll: ListScroll = ListScroll()
  ): List[DiagnosticsRowView] =
    val errorCount   = issues.count(_.severity == com.serenity.ui.layout.DiagnosticSeverity.Error)
    val warningCount = issues.count(_.severity == com.serenity.ui.layout.DiagnosticSeverity.Warning)
    val infoCount = issues.count(issue =>
      issue.severity == com.serenity.ui.layout.DiagnosticSeverity.Info ||
        issue.severity == com.serenity.ui.layout.DiagnosticSeverity.Hint
    )
    SurfaceLayoutKind.classify(rect) match
      case SurfaceLayoutKind.Horizontal =>
        List(DiagnosticsRowView(OverlayRow(s"$errorCount error | $warningCount warning | $infoCount info"), None))
      case SurfaceLayoutKind.Vertical if issues.isEmpty =>
        List(DiagnosticsRowView(emptyStateRow("No problems in this document"), None))
      case SurfaceLayoutKind.Vertical =>
        windowed(issues, ListPanelScrolling.itemRows(rect), activeLocation, scroll)(_.location).map {
          case (issue, index) =>
            DiagnosticsRowView(
              OverlayRow(s"${issue.severity}: ${issue.message}", selected = activeLocation.contains(issue.location)),
              Some(index)
            )
        }
      case SurfaceLayoutKind.Square if issues.isEmpty =>
        List(DiagnosticsRowView(emptyStateRow("No problems in this document"), None))
      case SurfaceLayoutKind.Square =>
        DiagnosticsRowView(OverlayRow(s"$errorCount error, $warningCount warning"), None) ::
          windowed(issues, ListPanelScrolling.diagnosticsItemRows(rect), activeLocation, scroll)(_.location).map {
            case (issue, index) =>
              DiagnosticsRowView(
                OverlayRow(issue.message, selected = activeLocation.contains(issue.location)),
                Some(index)
              )
          }
      case SurfaceLayoutKind.Compact =>
        List(
          DiagnosticsRowView(OverlayRow(s"${issues.length} issues"), None),
          DiagnosticsRowView(OverlayRow(s"$errorCount error"), None)
        )

  def resolveDiagnostics(
    rect: LayoutRect,
    mode: SurfaceRenderMode,
    issues: List[com.serenity.ui.layout.Diagnostic],
    activeLocation: Option[Location],
    scroll: ListScroll = ListScroll()
  ): ResolvedSurfaceContent =
    ResolvedSurfaceContent(
      SurfaceContentResolver.titleFor(mode, panelName(PanelId.Diagnostics)),
      rows = diagnosticsRowViews(rect, issues, activeLocation, scroll).map(_.row)
    )

  /** The `rows` items of `items` (each with its index) that `scroll` shows with `active` highlighted. Only the shown
    * items are paired with an index; the highlight is looked up only while `scroll` follows it.
    */
  private def windowed[A](items: List[A], rows: Int, active: Option[Location], scroll: ListScroll)(
    location: A => Location
  ): List[(A, Int)] =
    val selected =
      active.filter(_ => scroll.followsSelection).map(target => items.indexWhere(location(_) == target)).filter(_ >= 0)
    val shown = scroll.window(items.size, selected, rows)
    items.iterator.slice(shown.start, shown.end).zip(Iterator.from(shown.start)).toList

  /** A muted, unselectable row standing in for a list with nothing in it. */
  private def emptyStateRow(message: String): OverlayRow =
    OverlayRow(message, segments = List(OverlaySegment(message, tone = OverlayTone.Muted)))

  /** A docked panel is titled as the command that opens it names it. */
  private def panelName(id: PanelId): String = PanelRegistry.registrationFor(id).label

  private def sectionHeadingRow(title: String): OverlayRow =
    OverlayRow(title, segments = List(OverlaySegment(title, tone = OverlayTone.Muted)))

  /** The toggleable keyboard-shortcuts reference (issue #1247). Deliberately not layout-kind-branched like
    * `resolveOutline`/`resolveDiagnostics` above -- there is no "current" entry to highlight or compact down to a
    * one-line summary, so every render mode gets the same group-then-entries listing, clipped to what `rect` fits.
    */
  def resolveShortcutsHelp(
    rect: LayoutRect,
    mode: SurfaceRenderMode,
    groups: List[ShortcutHelpGroup],
    scroll: ListScroll = ListScroll()
  ): ResolvedSurfaceContent =
    val shown = scroll.window(groups.map(_.rowCount).sum, None, ListPanelScrolling.itemRows(rect))
    val rows = groups
      .flatMap { group =>
        sectionHeadingRow(group.title) :: group.entries.map(entry => OverlayRow(s"${entry.label}: ${entry.keys}"))
      }
      .slice(shown.start, shown.end)
    ResolvedSurfaceContent(SurfaceContentResolver.titleFor(mode, "Keyboard Shortcuts"), rows = rows)

  /** The mode/tab corner widget's tab list (issue #1307). A dirty tab carries a persistent trailing marker rather than
    * the per-pane header's "- unsaved" text suffix -- this list already names the tab, so repeating the word would just
    * be noise; the highlighted row already marks which tab is focused.
    */
  def resolveTabList(
    rect: LayoutRect,
    mode: SurfaceRenderMode,
    entries: List[TabListEntry],
    activeBufferId: Option[BufferId]
  ): ResolvedSurfaceContent =
    val maxRows = math.max(1, rect.height - 2)
    val rows = entries.take(maxRows).map { entry =>
      val text = if entry.isDirty then s"${entry.title} ●" else entry.title
      OverlayRow(text, selected = activeBufferId.contains(entry.bufferId))
    }
    ResolvedSurfaceContent(SurfaceContentResolver.titleFor(mode, "Tabs"), rows = rows)

  /** The mode/tab corner widget's "recent in this mode" list (issue #1307), one row per path -- same full-path label
    * the startup page's own recent-files list already uses (`AppStartup.createStartPage`).
    */
  def resolveRecentFilesInMode(
    rect: LayoutRect,
    mode: SurfaceRenderMode,
    recentMode: com.serenity.config.AppMode,
    paths: List[java.nio.file.Path]
  ): ResolvedSurfaceContent =
    val maxRows = math.max(1, rect.height - 2)
    val rows =
      if paths.isEmpty then List(OverlayRow("No recent files in this mode yet"))
      else paths.take(maxRows).map(path => OverlayRow(path.toString))
    ResolvedSurfaceContent(SurfaceContentResolver.titleFor(mode, s"Recent in ${recentMode.toString} Mode"), rows = rows)
