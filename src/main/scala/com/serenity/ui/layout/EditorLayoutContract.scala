package com.serenity.ui.layout

import com.serenity.config.AppConfigOps.*
import com.serenity.config.InterfaceDensityMetrics
import com.serenity.markdown.MarkdownPreviewCache
import com.serenity.state.models.*
import com.serenity.ui.layout.LayoutContractChecks.*

/** Named layout ownership violation for editor and surface rectangles. */
final case class LayoutContractViolation(
    ownerName: String,
    childName: String,
    ownerRect: LayoutRect,
    childRect: LayoutRect
)

/** Reusable snapshot of the editor layout ownership contract for renderers and tests. */
final case class EditorLayoutContract(
    viewportRect: LayoutRect,
    contentAreaRect: LayoutRect,
    tabBarRect: Option[LayoutRect],
    workspace: EditorWorkspaceLayout,
    activePaneId: Option[PaneId],
    minimumFloatingOverlayGapRows: Int,
    pinnedPanelRects: Map[PanelPosition, LayoutRect],
    pinnedSurfaceRects: Map[SurfaceId, LayoutRect],
    pinnedSurfaceTitleRects: Map[SurfaceId, LayoutRect],
    pinnedSurfaceContentRects: Map[SurfaceId, LayoutRect],
    pinnedSurfaceRowSlots: Map[SurfaceId, List[SurfaceContentRowSlot]],
    expandedSurfaceRects: Map[SurfaceId, LayoutRect],
    expandedSurfaceTitleRects: Map[SurfaceId, LayoutRect],
    expandedSurfaceContentRects: Map[SurfaceId, LayoutRect],
    expandedSurfaceRowSlots: Map[SurfaceId, List[SurfaceContentRowSlot]],
    aboveCursorOverlayRects: List[(SurfaceId, LayoutRect)],
    belowCursorOverlayRects: List[(SurfaceId, LayoutRect)],
    floatingOverlayRects: List[(SurfaceId, LayoutRect)],
    floatingOverlayContentRects: List[(SurfaceId, LayoutRect)],
    floatingOverlayHeaderRects: Map[SurfaceId, LayoutRect],
    floatingOverlayRowSlots: Map[SurfaceId, List[SurfaceContentRowSlot]],
    // Rows a question on the notice strip takes at the bottom edge; the status line sits above them, not on the edge.
    noticeBottomRows: Int = 0,
    chromeInset: Int = 0,
    menuBarRect: Option[LayoutRect] = None
):

  def paneLayout(paneId: PaneId): Option[EditorPaneLayout] =
    workspace.paneLayouts.get(paneId)

  def paneHeaderRect(paneId: PaneId): Option[LayoutRect] =
    paneLayout(paneId).map(_.headerRect)

  def paneTitleRect(paneId: PaneId): Option[LayoutRect] =
    paneLayout(paneId).map(_.titleRect)

  def activePaneLayout: Option[EditorPaneLayout] =
    activePaneId.flatMap(paneLayout)

  def activePaneHeaderRect: Option[LayoutRect] =
    activePaneLayout.map(_.headerRect)

  def activePaneTitleRect: Option[LayoutRect] =
    activePaneLayout.map(_.titleRect)

  def gutterRect: Option[LayoutRect] =
    workspace.gutterRect

  /** The panes in id order, so what is built from every pane's rects does not depend on map iteration. */
  def panesInOrder: List[(PaneId, EditorPaneLayout)] = workspace.paneLayouts.toList.sortBy(_._1.value)

  def sideSpacerRects: List[LayoutRect] =
    panesInOrder.flatMap((_, pane) => List(pane.leftSpacerRect, pane.rightSpacerRect))

  def lineNumberRects: List[LayoutRect] =
    panesInOrder.flatMap((_, pane) => pane.lineNumberRect.toList ++ pane.rightLineNumberRect.toList)

  def panelRect(surfaceId: SurfaceId): Option[LayoutRect] =
    expandedSurfaceRects.get(surfaceId).orElse(pinnedSurfaceRects.get(surfaceId))

  def panelTitleRect(surfaceId: SurfaceId): Option[LayoutRect] =
    expandedSurfaceTitleRects.get(surfaceId).orElse(pinnedSurfaceTitleRects.get(surfaceId))

  def panelContentRect(surfaceId: SurfaceId): Option[LayoutRect] =
    expandedSurfaceContentRects.get(surfaceId).orElse(pinnedSurfaceContentRects.get(surfaceId))

  def panelRowSlots(surfaceId: SurfaceId): List[SurfaceContentRowSlot] =
    expandedSurfaceRowSlots.get(surfaceId).orElse(pinnedSurfaceRowSlots.get(surfaceId)).getOrElse(Nil)

  def overlayRect(surfaceId: SurfaceId): Option[LayoutRect] =
    floatingOverlayRects.collectFirst { case (`surfaceId`, rect) => rect }

  def overlayContentRect(surfaceId: SurfaceId): Option[LayoutRect] =
    floatingOverlayContentRects.collectFirst { case (`surfaceId`, rect) => rect }

  def overlayHeaderRect(surfaceId: SurfaceId): Option[LayoutRect] =
    floatingOverlayHeaderRects.get(surfaceId)

  def overlayRowSlots(surfaceId: SurfaceId): List[SurfaceContentRowSlot] =
    floatingOverlayRowSlots.getOrElse(surfaceId, Nil)

  /** Return all currently detectable contract violations. */
  def violations: List[LayoutContractViolation] =
    workspaceViolations ++
      paneViolations ++
      pinnedPanelViolations ++
      pinnedSurfaceViolations ++
      expandedSurfaceViolations ++
      pinnedSurfaceRowSlotViolations ++
      expandedSurfaceRowSlotViolations ++
      floatingOverlayViolations ++
      floatingOverlayHeaderViolations ++
      floatingOverlayRowSlotViolations ++
      floatingOverlayStackViolations ++
      gutterViolations

  private def workspaceViolations: List[LayoutContractViolation] =
    containedBy(
      "content area",
      contentAreaRect,
      List(
        "editor panel" -> Some(workspace.editorPanelRect)
      )
    )

  private def paneViolations: List[LayoutContractViolation] =
    workspace.paneLayouts.toList.flatMap {
      case (paneId, pane) =>
        val paneName    = if activePaneId.contains(paneId) then "active pane" else s"pane ${paneId.value}"
        val contentName = if activePaneId.contains(paneId) then "active content" else s"pane ${paneId.value} content"
        val topSpacerName =
          if activePaneId.contains(paneId) then "active top spacer" else s"pane ${paneId.value} top spacer"
        val bottomSpacerName =
          if activePaneId.contains(paneId) then "active bottom spacer" else s"pane ${paneId.value} bottom spacer"
        val leftSpacerName  = s"$paneName left spacer"
        val rightSpacerName = s"$paneName right spacer"
        val leftRailName    = s"$paneName line numbers"
        val rightRailName   = s"$paneName right line numbers"
        val headerName      = if activePaneId.contains(paneId) then "active header" else s"pane ${paneId.value} header"
        containedBy(
          "editor panel",
          workspace.editorPanelRect,
          List(paneName -> Some(pane.paneRect))
        ) ++
          containedBy(
            paneName,
            pane.paneRect,
            List(
              contentName      -> Some(pane.contentRect),
              topSpacerName    -> Some(pane.topSpacerRect),
              bottomSpacerName -> Some(pane.bottomSpacerRect),
              leftSpacerName   -> Some(pane.leftSpacerRect),
              rightSpacerName  -> Some(pane.rightSpacerRect)
            ) ++ List(
              leftRailName  -> pane.lineNumberRect,
              rightRailName -> pane.rightLineNumberRect
            )
          ) ++
          containedBy(
            "content area",
            contentAreaRect,
            List(headerName -> Some(pane.headerRect))
          )
    }

  private def pinnedPanelViolations: List[LayoutContractViolation] =
    containedBy(
      "content area",
      contentAreaRect,
      pinnedPanelRects.toList.map((position, rect) => s"pinned panel $position" -> Some(rect))
    )

  private def pinnedSurfaceViolations: List[LayoutContractViolation] =
    containedBy(
      "content area",
      contentAreaRect,
      pinnedSurfaceRects.toList.map((surfaceId, rect) => s"pinned surface ${surfaceId.value} frame" -> Some(rect))
    ) ++
      pinnedSurfaceRects.toList.flatMap {
        case (surfaceId, frameRect) =>
          containedBy(
            s"pinned surface ${surfaceId.value} frame",
            frameRect,
            List(
              s"pinned surface ${surfaceId.value} title"   -> pinnedSurfaceTitleRects.get(surfaceId),
              s"pinned surface ${surfaceId.value} content" -> pinnedSurfaceContentRects.get(surfaceId)
            )
          ) ++
            titleContentOverlapViolations(
              s"pinned surface ${surfaceId.value}",
              pinnedSurfaceTitleRects.get(surfaceId),
              pinnedSurfaceContentRects.get(surfaceId)
            )
      }

  private def expandedSurfaceViolations: List[LayoutContractViolation] =
    containedBy(
      "content area",
      contentAreaRect,
      expandedSurfaceRects.toList.map((surfaceId, rect) => s"expanded surface ${surfaceId.value} frame" -> Some(rect))
    ) ++
      expandedSurfaceRects.toList.flatMap {
        case (surfaceId, frameRect) =>
          containedBy(
            s"expanded surface ${surfaceId.value} frame",
            frameRect,
            List(
              s"expanded surface ${surfaceId.value} title"   -> expandedSurfaceTitleRects.get(surfaceId),
              s"expanded surface ${surfaceId.value} content" -> expandedSurfaceContentRects.get(surfaceId)
            )
          ) ++
            titleContentOverlapViolations(
              s"expanded surface ${surfaceId.value}",
              expandedSurfaceTitleRects.get(surfaceId),
              expandedSurfaceContentRects.get(surfaceId)
            )
      }

  private def floatingOverlayViolations: List[LayoutContractViolation] =
    activePaneId
      .flatMap(workspace.paneLayouts.get)
      .map(_.contentRect)
      .toList
      .flatMap { activeContent =>
        containedBy(
          "active content",
          activeContent,
          floatingOverlayRects.map((surfaceId, rect) => s"floating overlay ${surfaceId.value} frame" -> Some(rect)) ++
            floatingOverlayContentRects
              .map((surfaceId, rect) => s"floating overlay ${surfaceId.value} content" -> Some(rect))
        )
      }

  private def pinnedSurfaceRowSlotViolations: List[LayoutContractViolation] =
    rowSlotViolations("pinned surface", pinnedSurfaceContentRects, pinnedSurfaceRowSlots)

  private def expandedSurfaceRowSlotViolations: List[LayoutContractViolation] =
    rowSlotViolations("expanded surface", expandedSurfaceContentRects, expandedSurfaceRowSlots)

  private def floatingOverlayRowSlotViolations: List[LayoutContractViolation] =
    rowSlotViolations("floating overlay", floatingOverlayContentRects.toMap, floatingOverlayRowSlots)

  private def floatingOverlayHeaderViolations: List[LayoutContractViolation] =
    floatingOverlayHeaderRects.toList.flatMap {
      case (surfaceId, headerRect) =>
        floatingOverlayContentRects.collectFirst { case (`surfaceId`, contentRect) => contentRect }.toList.flatMap {
          contentRect =>
            Option.when(!contentRect.containsRect(headerRect))(
              LayoutContractViolation(
                s"floating overlay ${surfaceId.value} content",
                s"floating overlay ${surfaceId.value} header",
                contentRect,
                headerRect
              )
            )
        }
    }

  /** The above-cursor stack runs nearest-the-cursor first, so reversed it reads top-down like the below-cursor one. */
  private def floatingOverlayStackViolations: List[LayoutContractViolation] =
    topDownStackViolations(belowCursorOverlayRects) ++ topDownStackViolations(aboveCursorOverlayRects.reverse)

  private def topDownStackViolations(stack: List[(SurfaceId, LayoutRect)]): List[LayoutContractViolation] =
    stack.sliding(2).toList.flatMap {
      case List((firstId, firstRect), (secondId, secondRect)) =>
        if secondRect.y < firstRect.bottom then
          List(
            LayoutContractViolation(
              s"floating overlay ${firstId.value} frame",
              s"floating overlay ${secondId.value} frame",
              firstRect,
              secondRect
            )
          )
        else if secondRect.y < firstRect.bottom + minimumFloatingOverlayGapRows then
          List(
            LayoutContractViolation(
              s"floating overlay gap after ${firstId.value}",
              s"floating overlay ${secondId.value} frame",
              LayoutRect(firstRect.x, firstRect.bottom, firstRect.width, minimumFloatingOverlayGapRows),
              secondRect
            )
          )
        else Nil
      case _ => Nil
    }

  private def gutterViolations: List[LayoutContractViolation] =
    workspace.gutterRect.toList
      .filterNot { gutter =>
        gutter.x == viewportRect.x + chromeInset &&
        gutter.width == viewportRect.width - 2 * chromeInset &&
        gutter.bottom == viewportRect.bottom - noticeBottomRows - chromeInset &&
        viewportRect.containsRect(gutter)
      }
      .map(gutter => LayoutContractViolation("viewport", "gutter", viewportRect, gutter))

object EditorLayoutContract:

  final private case class SurfaceGeometry(
      titleRect: LayoutRect,
      contentRect: LayoutRect,
      rowSlots: List[SurfaceContentRowSlot],
      headerRect: Option[LayoutRect]
  )

  /** A docked surface's rendered rect -- the expanded/maximized one if it's currently expanded (issue #817:
    * `Layout.maximizedWorkspaceNodeId`, not a separate presentation), its own docked rect otherwise. `None` for a
    * surface that isn't docked.
    */
  def panelRectFor(surface: UiSurface, state: AppState, calculatedLayout: CalculatedLayout): Option[LayoutRect] =
    surface.presentation match
      case SurfacePresentation.Docked =>
        if state.expandedPanelSurface.exists(_.id == surface.id) then calculatedLayout.expandedPanelRect
        else
          calculatedLayout.pinnedSurfaceRects
            .get(surface.id)
            .orElse(
              state.persisted.layout.workspaceTree
                .flatMap(_.positionForSurface(surface.id))
                .flatMap(
                  calculatedLayout.pinnedPanelRects.get
                )
            )
      case _ =>
        None

  def overlayRectFor(surfaceId: SurfaceId, calculatedLayout: CalculatedLayout): Option[LayoutRect] =
    (calculatedLayout.cornerOverlayStack ++ calculatedLayout.aboveCursorOverlayStack)
      .find(_._1 == surfaceId)
      .map(_._2)
      .orElse(calculatedLayout.belowCursorOverlayStack.find(_._1 == surfaceId).map(_._2))
      .orElse {
        Option
          .when(
            calculatedLayout.aboveCursorOverlayStack.isEmpty && calculatedLayout.belowCursorOverlayStack.isEmpty
          )(
            calculatedLayout.aboveCursorOverlayRect.orElse(calculatedLayout.belowCursorOverlayRect)
          )
          .flatten
      }

  /** Build the reusable editor layout contract from an already calculated layout. */
  def from(
    state: AppState,
    viewportSize: ViewportSize,
    calculatedLayout: CalculatedLayout,
    previewCache: MarkdownPreviewCache = MarkdownPreviewCache()
  ): EditorLayoutContract =
    val viewportRect = LayoutRect(0, 0, viewportSize.width, viewportSize.height)
    val contentAreaRect = calculatedLayout.gutterRect match
      case Some(gutter) => LayoutRect(0, 0, viewportSize.width, gutter.y)
      case None         => viewportRect
    val workspace = LayoutEngine.calculateEditorWorkspaceLayout(state, calculatedLayout)
    val minimumFloatingOverlayGapRows = math.max(
      InterfaceDensityMetrics.forDensity(state.persisted.config.interfaceDensity).overlayGapRows,
      math.ceil(math.max(0.0, state.effectiveUiElementGap)).toInt
    )
    val panelGeometryById = state.pinnedSurfaces.flatMap { surface =>
      panelRectFor(surface, state, calculatedLayout).map(rect =>
        surface.id -> pinnedGeometry(surface, rect, state, previewCache)
      )
    }.toMap
    val maximizedSurfaceIds = state.expandedPanelSurface.toSet.map(_.id)
    val pinnedSurfaceIds    = calculatedLayout.pinnedSurfaceRects.keySet -- maximizedSurfaceIds
    val pinnedSurfaceTitleRects = pinnedSurfaceIds.toList
      .flatMap(surfaceId => panelGeometryById.get(surfaceId).map(geometry => surfaceId -> geometry.titleRect))
      .toMap
    val pinnedSurfaceContentRects = pinnedSurfaceIds.toList
      .flatMap(surfaceId => panelGeometryById.get(surfaceId).map(geometry => surfaceId -> geometry.contentRect))
      .toMap
    val pinnedSurfaceRowSlots = pinnedSurfaceIds.toList
      .flatMap(surfaceId => panelGeometryById.get(surfaceId).map(geometry => surfaceId -> geometry.rowSlots))
      .toMap
    val expandedSurfaceRects = state.expandedPanelSurface.toList.flatMap { surface =>
      calculatedLayout.expandedPanelRect.map(rect => surface.id -> rect)
    }.toMap
    val expandedSurfaceIds = expandedSurfaceRects.keySet.toList
    val expandedSurfaceTitleRects = expandedSurfaceIds
      .flatMap(surfaceId => panelGeometryById.get(surfaceId).map(geometry => surfaceId -> geometry.titleRect))
      .toMap
    val expandedSurfaceContentRects = expandedSurfaceIds
      .flatMap(surfaceId => panelGeometryById.get(surfaceId).map(geometry => surfaceId -> geometry.contentRect))
      .toMap
    val expandedSurfaceRowSlots = expandedSurfaceIds
      .flatMap(surfaceId => panelGeometryById.get(surfaceId).map(geometry => surfaceId -> geometry.rowSlots))
      .toMap
    val aboveCursorOverlayRects = calculatedLayout.aboveCursorOverlayStack
    val belowCursorOverlayRects = calculatedLayout.belowCursorOverlayStack
    val menuIds                 = ContextMenuChain.of(state).map(_._1.id).toSet
    val menuRects               = calculatedLayout.cornerOverlayStack.filter((id, _) => menuIds.contains(id))
    val floatingOverlayRects    = aboveCursorOverlayRects ++ belowCursorOverlayRects ++ menuRects
    val floatingGeometryById = floatingOverlayRects.flatMap {
      case (surfaceId, frameRect) =>
        state
          .surfaceById(surfaceId)
          .flatMap(surface => floatingGeometry(surface, frameRect, state, calculatedLayout))
          .map(surfaceId -> _)
    }.toMap
    val floatingOverlayContentRects = floatingOverlayRects.flatMap {
      case (surfaceId, _) =>
        floatingGeometryById.get(surfaceId).map(geometry => surfaceId -> geometry.contentRect)
    }
    val floatingOverlayHeaderRects = floatingGeometryById.flatMap {
      case (surfaceId, geometry) => geometry.headerRect.map(surfaceId -> _)
    }
    val floatingOverlayRowSlots = floatingGeometryById
      .map((surfaceId, geometry) => surfaceId -> geometry.rowSlots)
      .toMap
    EditorLayoutContract(
      viewportRect = viewportRect,
      contentAreaRect = contentAreaRect,
      tabBarRect = calculatedLayout.tabBarRect,
      menuBarRect = calculatedLayout.menuBarRect,
      workspace = workspace,
      activePaneId = state.persisted.layout.activeEditorPaneId,
      minimumFloatingOverlayGapRows = minimumFloatingOverlayGapRows,
      pinnedPanelRects = calculatedLayout.pinnedPanelRects,
      pinnedSurfaceRects = calculatedLayout.pinnedSurfaceRects,
      pinnedSurfaceTitleRects = pinnedSurfaceTitleRects,
      pinnedSurfaceContentRects = pinnedSurfaceContentRects,
      pinnedSurfaceRowSlots = pinnedSurfaceRowSlots,
      expandedSurfaceRects = expandedSurfaceRects,
      expandedSurfaceTitleRects = expandedSurfaceTitleRects,
      expandedSurfaceContentRects = expandedSurfaceContentRects,
      expandedSurfaceRowSlots = expandedSurfaceRowSlots,
      aboveCursorOverlayRects = aboveCursorOverlayRects,
      belowCursorOverlayRects = belowCursorOverlayRects,
      floatingOverlayRects = floatingOverlayRects,
      floatingOverlayContentRects = floatingOverlayContentRects,
      floatingOverlayHeaderRects = floatingOverlayHeaderRects,
      floatingOverlayRowSlots = floatingOverlayRowSlots,
      noticeBottomRows = NoticeStripLayout.pushedRows(state, viewportSize, ChromeFrame.inset(state)).bottom,
      chromeInset = ChromeFrame.inset(state)
    )

  private def pinnedGeometry(
    surface: UiSurface,
    frameRect: LayoutRect,
    state: AppState,
    previewCache: MarkdownPreviewCache
  ): SurfaceGeometry =
    val resolved = surface.content match
      case SurfaceContent.MarkdownPreview(bufferId, title) =>
        val content = state.persisted.buffers.get(bufferId).map(_.document.content)
        SurfaceContentResolver.resolveBufferMarkdownPreview(
          title,
          content,
          frameRect,
          SurfaceRenderMode.Pinned,
          previewCache
        )
      case SurfaceContent.Outline(symbols, activeLocation, scroll, _) =>
        val resolvedOutline = SurfaceContent.Outline(
          symbols,
          activeLocation.orElse(
            state.activeCursorPosition.flatMap(cursor =>
              com.serenity.document.DocumentNavigation.currentSymbol(symbols, cursor).map(_.location)
            )
          ),
          scroll
        )
        SurfaceContentResolver.resolve(resolvedOutline, frameRect, SurfaceRenderMode.Pinned)
      case SurfaceContent.Comments(symbols, activeLocation, scroll) =>
        val resolvedComments = SurfaceContent.Comments(
          symbols,
          activeLocation.orElse(
            state.activeCursorPosition.flatMap(cursor =>
              com.serenity.document.DocumentNavigation.currentSymbol(symbols, cursor).map(_.location)
            )
          ),
          scroll
        )
        SurfaceContentResolver.resolve(resolvedComments, frameRect, SurfaceRenderMode.Pinned)
      case content =>
        SurfaceContentResolver.resolve(content, frameRect, SurfaceRenderMode.Pinned)
    surfaceGeometry(surface.content, frameRect, resolved, itemGapRows = 0.0, itemTargetRows = 1, headerGap = false)

  private def floatingGeometry(
    surface: UiSurface,
    frameRect: LayoutRect,
    state: AppState,
    calculatedLayout: CalculatedLayout
  ): Option[SurfaceGeometry] =
    val collapsed = calculatedLayout.collapsedFloatingSurfaceIds.contains(surface.id)
    val resolved =
      if collapsed then collapsedFloatingContent(surface.content)
      else
        surface.content match
          case SurfaceContent.ContextualToolbar(toolbarState) =>
            SurfaceContentResolver.resolveContextualToolbar(
              toolbarState,
              state,
              frameRect,
              SurfaceRenderMode.Floating
            )
          case content =>
            SurfaceContentResolver.resolve(
              content,
              frameRect,
              SurfaceRenderMode.Floating,
              itemGapRowsFor(content, state),
              itemTargetRowsFor(content, state),
              showKeyHintsFor(content, state)
            )
    Option
      .when(
        resolved.header.nonEmpty || resolved.rows.nonEmpty || resolved.footer.nonEmpty || resolved.keyHintRow.nonEmpty
      )(
        surfaceGeometry(
          surface.content,
          frameRect,
          resolved,
          itemGapRowsFor(surface.content, state),
          itemTargetRowsFor(surface.content, state),
          headerGapFor(surface.content, state)
        )
      )
      .map(geometry =>
        surface.content match
          case SurfaceContent.ContextMenu(menu) if !collapsed =>
            geometry.copy(rowSlots = ContextMenuSurfaceComposition.rowSlots(menu, frameRect, state))
          case _ => geometry
      )

  private def headerGapFor(content: SurfaceContent, state: AppState): Boolean =
    content match
      case SurfaceContent.CommandPalette(_) => SurfaceFrameLayout.headerGapFor(state.runtime.capabilities.isCellGrid)
      case _                                => false

  private def showKeyHintsFor(content: SurfaceContent, state: AppState): Boolean =
    content match
      case SurfaceContent.CommandPalette(_) => state.persisted.config.surfaceConfig.commandRunnerShowKeyHints
      case _                                => false

  private def surfaceGeometry(
    content: SurfaceContent,
    frameRect: LayoutRect,
    resolved: ResolvedSurfaceContent,
    itemGapRows: Double,
    itemTargetRows: Int,
    headerGap: Boolean
  ): SurfaceGeometry =
    val contentRect = SurfaceFrameLayout.forContent(frameRect, content).contentRect
    SurfaceGeometry(
      titleRect = LayoutRect(contentRect.x, frameRect.y, contentRect.width, 1),
      contentRect = contentRect,
      rowSlots = SurfaceFrameLayout.contentRowSlotsFor(
        contentRect,
        resolved.rows.length,
        resolved.header.nonEmpty,
        resolved.footer.nonEmpty,
        itemGapRows,
        itemTargetRows,
        resolved.keyHintRow.nonEmpty,
        headerGap
      ),
      headerRect = Option.when(resolved.header.nonEmpty && contentRect.height > 0)(
        LayoutRect(contentRect.x, contentRect.y, contentRect.width, 1)
      )
    )

  private def collapsedFloatingContent(content: SurfaceContent): ResolvedSurfaceContent =
    content match
      case SurfaceContent.CommandPalette(runner) =>
        val label = runner.selectedItem match
          case Some(group: com.serenity.command.CommandSurfaceItem.GroupItem) => group.label
          case Some(item)                                                     => item.searchText
          case None                                                           => "commands"
        ResolvedSurfaceContent(rows = List(OverlayRow(label)))
      case other =>
        SurfaceContentResolver.resolve(other, LayoutRect(0, 0, 80, 3), SurfaceRenderMode.Floating)

  private def itemGapRowsFor(content: SurfaceContent, state: AppState): Double =
    content match
      case SurfaceContent.CommandPalette(_) | SurfaceContent.ContextMenu(_) =>
        state.persisted.config.effectiveCommandRunnerItemGapRows
      case SurfaceContent.ContextualToolbar(_) =>
        state.effectiveUiElementGap
      case _ => 0.0

  private def itemTargetRowsFor(content: SurfaceContent, state: AppState): Int =
    SurfaceFrameLayout.itemTargetRowsFor(content, state)
