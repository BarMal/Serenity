package com.serenity.ui.renderer

import com.serenity.config.AppConfigOps.*
import com.serenity.config.{HotkeyAction, HotkeyOverrides, label}
import com.serenity.document.DocumentNavigation
import com.serenity.state.models.*
import com.serenity.ui.layout.*

/** A floating surface's resolved paint plan. `composition` is the surface's *only* stored content representation (issue
  * #1683) -- there is no second, independently-settable `rows`/`header`/`footer`/`keyHintRow` that could disagree with
  * it and need a precedence rule to resolve, the way this type used to carry both (`TextOverlayRenderer` used to pick
  * `composition` over `rows` whenever it was set).
  *
  * The companion's `apply` still accepts `header`/`rows`/`footer`/`keyHintRow` for construction: a plain informational
  * surface with no bespoke `*SurfaceComposition` of its own is built from them, via [[RowsSurfaceComposition]], rather
  * than every caller having to build a `ResolvedSurfaceComposition` by hand.
  */
final case class TextOverlayView private (
    rect: LayoutRect,
    contentRect: Option[LayoutRect],
    borderCells: Int,
    alphaMultiplier: Float,
    title: Option[String],
    itemGapRows: Double,
    itemTargetRows: Int,
    verticalOffsetRows: Double,
    surfaceId: Option[SurfaceId],
    composition: Option[ResolvedSurfaceComposition],
    noticeLevel: Option[NoticeLevel]
):

  def resolvedContentRect: LayoutRect =
    contentRect.getOrElse(com.serenity.ui.layout.SurfaceFrameLayout(rect, borderCells).contentRect)

  /** The pixels painted, where they are not all of `rect`'s cells. */
  def framePx(metrics: CellMetrics): Option[PixelRect] =
    composition.flatMap(_.frame).map { frame =>
      def x(cells: Double): Int = math.round(cells * metrics.charWidth).toInt
      def y(rows: Double): Int  = math.round(rows * metrics.lineHeight).toInt
      PixelRect(x(frame.x), y(frame.y), x(frame.right) - x(frame.x), y(frame.bottom) - y(frame.y))
    }

  def contentRowSlots: List[SurfaceContentRowSlot] =
    composition.fold(List.empty[SurfaceContentRowSlot])(RowsSurfaceComposition.contentRowSlots)

  private[renderer] def showing(preedit: FieldPreedit, hiddenFilter: Boolean): TextOverlayView =
    copy(composition = composition.map(PreeditInFields.shownIn(_, preedit, hiddenFilter)))

object TextOverlayView:

  /** `composition`, when given, wins outright -- there is no dual-path precedence rule to apply, only a choice of which
    * single composition to store: a caller building an overlay for content with no bespoke `*SurfaceComposition` passes
    * `header`/`rows`/`footer`/`keyHintRow` instead, and this builds the generic one via [[RowsSurfaceComposition]].
    */
  def apply(
    rect: LayoutRect,
    contentRect: Option[LayoutRect] = None,
    borderCells: Int = 1,
    alphaMultiplier: Float = 1.0f,
    title: Option[String] = None,
    header: Option[OverlayRow] = None,
    rows: List[OverlayRow] = Nil,
    footer: Option[OverlayRow] = None,
    keyHintRow: Option[OverlayRow] = None,
    itemGapRows: Double = 0.0,
    itemTargetRows: Int = 1,
    verticalOffsetRows: Double = 0.0,
    surfaceId: Option[SurfaceId] = None,
    composition: Option[ResolvedSurfaceComposition] = None,
    noticeLevel: Option[NoticeLevel] = None
  ): TextOverlayView =
    val resolvedComposition = composition.orElse(
      Option.when(header.nonEmpty || rows.nonEmpty || footer.nonEmpty || keyHintRow.nonEmpty)(
        RowsSurfaceComposition.forResolved(
          ResolvedSurfaceContent(header = header, rows = rows, footer = footer, keyHintRow = keyHintRow),
          frameRect = rect,
          borderCells = borderCells,
          itemGapRows = itemGapRows,
          itemTargetRows = itemTargetRows,
          contentRectOverride = contentRect
        )
      )
    )
    new TextOverlayView(
      rect,
      contentRect,
      borderCells,
      alphaMultiplier,
      title,
      itemGapRows,
      itemTargetRows,
      verticalOffsetRows,
      surfaceId,
      resolvedComposition,
      noticeLevel
    )

final case class OverlayViews(
    aboveCursor: Option[TextOverlayView] = None,
    aboveCursorStack: List[TextOverlayView] = Nil,
    belowCursor: Option[TextOverlayView] = None,
    belowCursorStack: List[TextOverlayView] = Nil,
    cornerStack: List[TextOverlayView] = Nil,
    modal: List[TextOverlayView] = Nil,
    tabBar: Option[TextOverlayView] = None,
    menuBar: Option[TextOverlayView] = None
):
  def all: List[TextOverlayView] =
    modal ++ aboveCursorStack ++ belowCursorStack ++ belowCursor ++ cornerStack ++ tabBar ++ menuBar

  /** These without the floating panels `ids`. A dialog stays: it dims the page, so the page is not drawn without it. */
  def without(ids: Set[SurfaceId]): OverlayViews =
    def stays(view: TextOverlayView): Boolean = !view.surfaceId.exists(ids)
    if ids.isEmpty then this
    else
      copy(
        aboveCursor = aboveCursor.filter(stays),
        aboveCursorStack = aboveCursorStack.filter(stays),
        belowCursor = belowCursor.filter(stays),
        belowCursorStack = belowCursorStack.filter(stays),
        cornerStack = cornerStack.filter(stays)
      )

object OverlayViewModel:
  private val InactiveFloatingPanelAlphaMultiplier = 0.68f

  def fromState(state: AppState, layout: CalculatedLayout): OverlayViews =
    fromState(state, layout, None, new TabBarMeasures)

  /** Build overlay views from the frame scene so rendering shares the snapshot used by hit testing. */
  def fromState(
    state: AppState,
    scene: UiSceneSnapshot,
    tabBarMeasures: TabBarMeasures = new TabBarMeasures
  ): OverlayViews =
    fromState(state, scene.calculatedLayout, Some(scene), tabBarMeasures)

  private def fromState(
    state: AppState,
    layout: CalculatedLayout,
    scene: Option[UiSceneSnapshot],
    tabBarMeasures: TabBarMeasures
  ): OverlayViews =
    val aboveCursorStack = stackViews(aboveCursorSurfaceIds(state, layout), state, layout, scene)
    val aboveCursor      = aboveCursorStack.headOption

    val belowCursorStack = stackViews(layout.belowCursorOverlayStack.map(_._1), state, layout, scene)
    val belowCursor      = belowCursorStack.headOption
    val cornerStack      = stackViews(layout.cornerOverlayStack.map(_._1), state, layout, scene)
    val modal = scene.toList.flatMap(_.modal).flatMap {
      case node @ SceneNode(SceneNodeId.Surface(surfaceId), _, _, _, _, _) =>
        state.surfaceById(surfaceId) match
          case Some(surface) => buildView(surface, state, Some(node.frameRect), false, 0.0)
          case None          =>
            // A blocking ModalDialog (#814) -- not a UiSurface, but shares the SceneNodeId.Surface id scheme.
            state.runtime.modalStack.find(_.id == surfaceId).flatMap(buildModalView(_, state, node.frameRect))
      case _ => None
    }

    val tabBar = state.tabBarSurface.flatMap(surface =>
      buildView(surface, state, layout.tabBarRect, collapsed = false, verticalOffsetRows = 0.0, tabBarMeasures)
    )

    OverlayViews(
      aboveCursor = aboveCursor,
      aboveCursorStack = aboveCursorStack,
      belowCursor = belowCursor,
      belowCursorStack = belowCursorStack,
      cornerStack = cornerStack,
      modal = modal,
      tabBar = tabBar,
      menuBar = menuBarView(state, layout)
    )

  private def menuBarView(state: AppState, layout: CalculatedLayout): Option[TextOverlayView] =
    val bar     = state.runtime.menuBar
    val letters = bar.underlinedLetters(state.persisted.config)
    layout.menuBarRect.map(rect =>
      TextOverlayView(
        rect = rect,
        borderCells = 0,
        surfaceId = Some(UiSurface.MenuBarSurfaceId),
        composition = Some(
          if state.runtime.titleBar.drawn then TitleBarSurfaceComposition.forRow(TitleBarRow.of(state, letters), rect)
          else MenuBarSurfaceComposition.forTitles(bar.titles, bar.open, rect, letters)
        )
      )
    )

  private def overlayRect(
    surfaceId: SurfaceId,
    layout: CalculatedLayout,
    scene: Option[UiSceneSnapshot]
  ): Option[LayoutRect] =
    scene.flatMap(_.floatingRect(surfaceId)).orElse(EditorLayoutContract.overlayRectFor(surfaceId, layout))

  private def buildView(
    surface: com.serenity.state.models.UiSurface,
    state: AppState,
    layoutRect: Option[LayoutRect],
    collapsed: Boolean,
    verticalOffsetRows: Double,
    tabBarMeasures: TabBarMeasures = new TabBarMeasures
  ): Option[TextOverlayView] =
    surface.content match
      case content =>
        layoutRect
          .flatMap { rect =>
            contentView(content, state, rect, collapsed, state.persisted.focus == Focus.Surface(surface.id)).map {
              resolved =>
                TextOverlayView(
                  rect = rect,
                  contentRect = Some(com.serenity.ui.layout.SurfaceFrameLayout.forContent(rect, content).contentRect),
                  borderCells = com.serenity.ui.layout.SurfaceFrameLayout.borderCellsFor(content),
                  alphaMultiplier = alphaMultiplierFor(surface, state),
                  title = resolved.title,
                  header = resolved.header,
                  rows = resolved.rows,
                  footer = resolved.footer,
                  keyHintRow = resolved.keyHintRow,
                  itemGapRows = itemGapRowsFor(content, state),
                  itemTargetRows = SurfaceFrameLayout.itemTargetRowsFor(content, state),
                  verticalOffsetRows = verticalOffsetRows,
                  surfaceId = Some(surface.id),
                  noticeLevel = noticeLevelOf(content),
                  // A collapsed (stacked-behind) surface renders `resolved`'s one-line summary (`collapsedContentView`),
                  // never the full composition -- composition painting always wins over `rows` when present, so it must
                  // not be set here while collapsed.
                  composition = if collapsed then None else compositionFor(content, rect, state, tabBarMeasures)
                )
            }
          }
          .map(view => if collapsed then view else withPreedit(view, content, state))

  private def buildModalView(dialog: ModalDialog, state: AppState, rect: LayoutRect): Option[TextOverlayView] =
    val content = SurfaceContent.ModalWorkflow(dialog.modal)
    contentView(content, state, rect)
      .map { resolved =>
        TextOverlayView(
          rect = rect,
          contentRect = Some(com.serenity.ui.layout.SurfaceFrameLayout.forContent(rect, content).contentRect),
          borderCells = com.serenity.ui.layout.SurfaceFrameLayout.borderCellsFor(content),
          alphaMultiplier = 1.0f,
          title = resolved.title,
          header = resolved.header,
          rows = resolved.rows,
          footer = resolved.footer,
          keyHintRow = resolved.keyHintRow,
          itemGapRows = itemGapRowsFor(content, state),
          itemTargetRows = SurfaceFrameLayout.itemTargetRowsFor(content, state),
          verticalOffsetRows = 0.0,
          surfaceId = Some(dialog.id),
          composition = compositionFor(content, rect, state)
        )
      }
      .map(withPreedit(_, content, state))

  private def withPreedit(view: TextOverlayView, content: SurfaceContent, state: AppState): TextOverlayView =
    val settingsFilter = content match
      case SurfaceContent.CommandPalette(runner) => runner.isSettingsSurface
      case _                                     => false
    state.focusedFieldPreedit
      .filter(preedit => view.surfaceId.contains(preedit.surfaceId))
      .fold(view)(view.showing(_, settingsFilter))

  /** A layout built by hand with only the legacy single `aboveCursorOverlayRect` names no stack: it shows the focused
    * above-cursor surface, else the first.
    */
  private def aboveCursorSurfaceIds(state: AppState, layout: CalculatedLayout): List[SurfaceId] =
    if layout.aboveCursorOverlayStack.nonEmpty then layout.aboveCursorOverlayStack.map(_._1)
    else
      val aboveCursorIds = state.floatingSurfaces.collect {
        case UiSurface(surfaceId, _, SurfacePresentation.Floating(_, SurfacePlacement.AboveCursor), _) => surfaceId
      }
      val focusedId = state.persisted.focus match
        case Focus.Surface(surfaceId) => aboveCursorIds.find(_ == surfaceId)
        case _                        => None
      layout.aboveCursorOverlayRect.toList.flatMap(_ => focusedId.orElse(aboveCursorIds.headOption))

  private def stackViews(
    surfaceIds: List[SurfaceId],
    state: AppState,
    layout: CalculatedLayout,
    scene: Option[UiSceneSnapshot]
  ): List[TextOverlayView] =
    surfaceIds.flatMap { surfaceId =>
      state
        .surfaceById(surfaceId)
        .flatMap(surface =>
          buildView(
            surface,
            state,
            overlayRect(surfaceId, layout, scene),
            collapsed = layout.collapsedFloatingSurfaceIds.contains(surfaceId),
            verticalOffsetRows = layout.floatingOverlayOffsetRows.getOrElse(surfaceId, 0.0)
          )
        )
    }

  private def contentView(
    content: com.serenity.state.models.SurfaceContent,
    state: AppState,
    rect: LayoutRect,
    collapsed: Boolean = false,
    focused: Boolean = false
  ): Option[ResolvedSurfaceContent] =
    val resolved =
      if collapsed then collapsedContentView(content)
      else
        content match
          // Painted entirely via `ContextMenuSurfaceComposition`/`CommandRunnerSurfaceComposition`/
          // `ContextualToolbarSurfaceComposition`/`CommentLensSurfaceComposition`/`OutlineSurfaceComposition`/
          // `DiagnosticsSurfaceComposition`/`DirectoryTreeSurfaceComposition`/`CommentsSurfaceComposition` (issue
          // #819, slices 2-5; issue #1683) -- `TextOverlayRenderer` ignores `rows` whenever `composition` is set
          // below, which it always is for these, so resolving real rows here would be dead computation on this
          // specific call site. Scoped to just this call site, not `SurfaceContentResolver.resolve`'s own dispatch:
          // `EditorLayoutContract` (`floatingGeometry`) calls that dispatcher independently and genuinely still needs
          // the real, item-count accurate rows/header/footer it produces -- see its own doc comment.
          case SurfaceContent.ContextMenu(_) | SurfaceContent.CommandPalette(_) | SurfaceContent.CommandRunnerPeek(_) |
              SurfaceContent.ContextualToolbar(_) | SurfaceContent.CommentLens(_) | SurfaceContent.Outline(_, _, _, _) |
              SurfaceContent.Diagnostics(_, _, _) | SurfaceContent.DirectoryTree(_, _, _) |
              SurfaceContent.Comments(_, _, _) =>
            ResolvedSurfaceContent()
          case _ =>
            SurfaceContentResolver.resolve(
              content,
              rect,
              SurfaceRenderMode.Floating,
              itemGapRowsFor(content, state),
              SurfaceFrameLayout.itemTargetRowsFor(content, state),
              showKeyHintsFor(content, state),
              noticeDisplayFor(state, focused)
            )
    Option.when(
      resolved.header.nonEmpty || resolved.rows.nonEmpty || resolved.footer.nonEmpty ||
        resolved.keyHintRow.nonEmpty || isComposedContent(content)
    )(resolved)

  private def noticeLevelOf(content: SurfaceContent): Option[NoticeLevel] =
    content match
      case SurfaceContent.Notice(notice, _) => Some(notice.level)
      case _                                => None

  private def noticeDisplayFor(state: AppState, focused: Boolean): NoticeContent.NoticeDisplay =
    NoticeContent.NoticeDisplay(
      focused,
      state.persisted.config.inputConfig.hotkeyConfig
        .bindingsFor(HotkeyAction.FocusNotice)
        .headOption
        .map(_.label(HotkeyOverrides.runningOs)),
      state.noticeStrip.fold(0)(_.queued)
    )

  private def showKeyHintsFor(content: com.serenity.state.models.SurfaceContent, state: AppState): Boolean =
    content match
      case SurfaceContent.CommandPalette(_) => state.persisted.config.surfaceConfig.commandRunnerShowKeyHints
      case _                                => false

  private def isComposedContent(content: SurfaceContent): Boolean =
    content match
      case SurfaceContent.ModalWorkflow(_)       => true
      case SurfaceContent.ContextMenu(_)         => true
      case SurfaceContent.CommandPalette(_)      => true
      case SurfaceContent.CommandRunnerPeek(_)   => true
      case SurfaceContent.TabBar(_, _)           => true
      case SurfaceContent.ContextualToolbar(_)   => true
      case SurfaceContent.CommentLens(_)         => true
      case SurfaceContent.Outline(_, _, _, _)    => true
      case SurfaceContent.Diagnostics(_, _, _)   => true
      case SurfaceContent.DirectoryTree(_, _, _) => true
      case SurfaceContent.Comments(_, _, _)      => true
      // Its body is set by `RendererFloatingPanels` on the editor's own pipeline, so it resolves to a frame alone.
      case SurfaceContent.VersionPreview(_, _, _) => true
      case _                                      => false

  private def collapsedContentView(content: com.serenity.state.models.SurfaceContent): ResolvedSurfaceContent =
    content match
      case SurfaceContent.CommandPalette(runner) =>
        val label = runner.selectedItem match
          case Some(group: com.serenity.command.CommandSurfaceItem.GroupItem) => group.label
          case Some(item)                                                     => item.searchText
          case None                                                           => "commands"
        ResolvedSurfaceContent(rows = List(OverlayRow(label)))
      case other =>
        SurfaceContentResolver.resolve(other, LayoutRect(0, 0, 80, 3), SurfaceRenderMode.Floating)

  private def itemGapRowsFor(content: com.serenity.state.models.SurfaceContent, state: AppState): Double =
    content match
      case com.serenity.state.models.SurfaceContent.CommandPalette(_) |
          com.serenity.state.models.SurfaceContent.CommandRunnerPeek(_) |
          com.serenity.state.models.SurfaceContent.ContextMenu(_) =>
        state.persisted.config.effectiveCommandRunnerItemGapRows
      case com.serenity.state.models.SurfaceContent.ContextualToolbar(_) =>
        state.effectiveUiElementGap
      case _ => 0

  private def compositionFor(
    content: SurfaceContent,
    rect: LayoutRect,
    state: AppState,
    tabBarMeasures: TabBarMeasures = new TabBarMeasures
  ): Option[ResolvedSurfaceComposition] =
    content match
      case SurfaceContent.ModalWorkflow(modal) =>
        ModalSurfaceComposition.forState(modal, rect, state)
      case SurfaceContent.ContextMenu(menu) =>
        Some(ContextMenuSurfaceComposition.forState(menu, rect, state))
      case SurfaceContent.CommandPalette(runner) =>
        Some(
          CommandRunnerSurfaceComposition.forRunner(
            runner,
            rect,
            itemGapRowsFor(content, state),
            SurfaceFrameLayout.itemTargetRowsFor(content, state),
            showKeyHintsFor(content, state),
            headerGap = SurfaceFrameLayout.headerGapFor(state.runtime.capabilities.isCellGrid)
          )
        )
      case SurfaceContent.CommandRunnerPeek(runner) =>
        // Same composition machinery as `CommandPalette` (see `SurfaceContent.CommandRunnerPeek`'s own doc comment on
        // why this is a distinct case rather than the same one reused).
        Some(
          CommandRunnerSurfaceComposition.forRunner(
            runner,
            rect,
            itemGapRowsFor(content, state),
            SurfaceFrameLayout.itemTargetRowsFor(content, state),
            showKeyHintsFor(content, state)
          )
        )
      case SurfaceContent.TabBar(entries, activeBufferId) =>
        val key = TabStripKey(
          entries,
          activeBufferId,
          rect,
          state.persisted.config,
          state.runtime.capabilities.isCellGrid,
          state.runtime.pointerGesture.hoveredTab
        )
        Some(
          tabBarMeasures.strip(key)(
            TabBarSurfaceComposition.forTabBar(
              entries,
              activeBufferId,
              rect,
              TabBarLayoutSettings.of(state, measures = tabBarMeasures)
            )
          )
        )
      case SurfaceContent.ContextualToolbar(toolbarState) =>
        Some(ContextualToolbarSurfaceComposition.forToolbar(toolbarState, state, rect))
      case SurfaceContent.CommentLens(lens) =>
        Some(CommentLensSurfaceComposition.forLens(lens, rect))
      case SurfaceContent.DirectoryTree(tree, selectedPath, scroll) =>
        Some(DirectoryTreeSurfaceComposition.forTree(tree, selectedPath, scroll, rect))
      case SurfaceContent.Outline(symbols, activeLocation, scroll, _) =>
        Some(
          OutlineSurfaceComposition.forOutline(
            symbols,
            activeSymbolLocation(symbols, activeLocation, state),
            rect,
            scroll
          )
        )
      case SurfaceContent.Comments(symbols, activeLocation, scroll) =>
        Some(
          CommentsSurfaceComposition
            .forComments(symbols, activeSymbolLocation(symbols, activeLocation, state), rect, scroll)
        )
      case SurfaceContent.Diagnostics(issues, activeLocation, scroll) =>
        Some(DiagnosticsSurfaceComposition.forDiagnostics(issues, activeLocation, rect, scroll))
      case _ => None

  /** Mirrors `PinnedPanelViewModel`'s own private helper of the same name: `Outline`/`Comments` content carries its own
    * `activeLocation`, but falls back to whatever symbol the live cursor position is currently inside, so a floating
    * peek highlights the same row a docked panel would.
    */
  private def activeSymbolLocation(
    symbols: List[Symbol],
    fallback: Option[Location],
    state: AppState
  ): Option[Location] =
    fallback.orElse(
      state.activeCursorPosition.flatMap(cursor => DocumentNavigation.currentSymbol(symbols, cursor)).map(_.location)
    )

  private def alphaMultiplierFor(surface: com.serenity.state.models.UiSurface, state: AppState): Float =
    val focusMultiplier =
      state.persisted.focus match
        case Focus.Surface(focusedId) if focusedId != surface.id && isCommandRunnerSurface(surface.content) =>
          InactiveFloatingPanelAlphaMultiplier
        case _ => 1.0f
    focusMultiplier

  private def isCommandRunnerSurface(content: com.serenity.state.models.SurfaceContent): Boolean =
    content match
      case SurfaceContent.CommandPalette(_) => true
      case _                                => false
