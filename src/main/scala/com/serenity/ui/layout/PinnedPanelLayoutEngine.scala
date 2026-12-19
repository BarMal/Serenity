package com.serenity.ui.layout

import com.serenity.state.models.*

/** Geometry for panels pinned to a screen edge or docked into the workspace tree, plus drag-to-resize handling for
  * them. Split out of `LayoutEngine` (issue tracked by the 600-line architecture ratchet) -- this is the self-contained
  * "where do pinned/docked panels go, and how do they resize" concern; the surrounding editor/floating-surface layout
  * stays in `LayoutEngine` and calls back into here.
  */
object PinnedPanelLayoutEngine:

  private val PinnedPanelDragWorkspaceReach = 1

  /** How narrow an editor pane may get when a narrow terminal gives its minimum up to a dock (#2871). */
  private val NarrowWindowEditorFloor = 20

  final private[layout] case class PinnedPanelLayout(
      panelRects: Map[PanelPosition, LayoutRect],
      surfaceRects: Map[SurfaceId, LayoutRect]
  )

  final private case class PinnedAxisSizes(start: Int, end: Int)

  final case class PinnedPanelDragResize(position: PanelPosition, size: Int)

  private[layout] def calculateDockedPanelLayout(
    tree: WorkspaceTree,
    panels: List[UiSurface],
    workspaceRect: LayoutRect,
    minimumEditorWidth: PaneId => Int,
    minimumEditorHeight: Int,
    uiElementGap: Int,
    cellGridWindowWidth: Option[Int]
  ): PinnedPanelLayout =
    val nodeRects =
      calculateWorkspaceNodeRects(
        tree.root,
        workspaceRect,
        minimumEditorWidth,
        minimumEditorHeight,
        uiElementGap,
        cellGridWindowWidth
      )
    val surfaceRects = tree.dockedSurfaceIds.flatMap { surfaceId =>
      tree.nodeIdForSurface(surfaceId).flatMap(nodeRects.get).map(surfaceId -> _)
    }.toMap
    val panelRects = panels
      .flatMap { surface =>
        tree.positionForSurface(surface.id).flatMap(position => surfaceRects.get(surface.id).map(position -> _))
      }
      .groupMap(_._1)(_._2)
      .view
      // groupMap guarantees every value list is non-empty, so reduceOption always yields Some here;
      // flatMap over that Option keeps the reduce total instead of reaching for the partial `.reduce`.
      .flatMap { case (position, rects) => rects.reduceOption(unionRects).map(position -> _) }
      .toMap
    PinnedPanelLayout(panelRects, surfaceRects)

  private def calculateWorkspaceNodeRects(
    root: WorkspaceNode,
    workspaceRect: LayoutRect,
    minimumEditorWidth: PaneId => Int,
    minimumEditorHeight: Int,
    uiElementGap: Int,
    cellGridWindowWidth: Option[Int]
  ): Map[WorkspaceNodeId, LayoutRect] =
    def separatesDockFromEditor(first: WorkspaceNode, second: WorkspaceNode): Boolean =
      (first.paneIds.isEmpty && second.paneIds.nonEmpty) ||
        (second.paneIds.isEmpty && first.paneIds.nonEmpty)

    /** Gap cells a child owes on the axis being split, carried down to whichever child holds the editor.
      *
      * Each dock-vs-editor boundary costs a gap, and `LayoutEngine` subtracts every one of them from the editor
      * workspace after this pass. Adding the gap only to a subtree's *total* is not enough: within that subtree the
      * spare cell is unclaimed, so a dock asking for a large ratio takes it and the editor finishes a cell short for
      * every ancestor boundary. Carrying the debt to the leaf makes it part of the editor's own protected minimum,
      * where the clamp defends it.
      */
    def gapDebtFor(child: WorkspaceNode, split: WorkspaceNode.Split, inherited: Int, axisCharges: Boolean): Int =
      if child.paneIds.isEmpty then 0
      else if axisCharges && separatesDockFromEditor(split.first, split.second) then inherited + uiElementGap
      else inherited

    def minimumWidth(node: WorkspaceNode, gapDebt: Int, paneMinimum: PaneId => Int = minimumEditorWidth): Int =
      node match
        case leaf: WorkspaceNode.Leaf       => paneMinimum(leaf.paneId) + gapDebt
        case _: WorkspaceNode.DockedSurface => 1
        case split: WorkspaceNode.Split =>
          val charges = split.splitAxis == SplitAxis.Horizontal
          val first   = minimumWidth(split.first, gapDebtFor(split.first, split, gapDebt, charges), paneMinimum)
          val second  = minimumWidth(split.second, gapDebtFor(split.second, split, gapDebt, charges), paneMinimum)
          if charges then first + second else first.max(second)

    def minimumHeight(node: WorkspaceNode, gapDebt: Int): Int =
      node match
        case _: WorkspaceNode.Leaf          => minimumEditorHeight + gapDebt
        case _: WorkspaceNode.DockedSurface => 1
        case split: WorkspaceNode.Split =>
          val charges = split.splitAxis == SplitAxis.Vertical
          val first   = minimumHeight(split.first, gapDebtFor(split.first, split, gapDebt, charges))
          val second  = minimumHeight(split.second, gapDebtFor(split.second, split, gapDebt, charges))
          if charges then first + second else first.max(second)

    def childMinimums(split: WorkspaceNode.Split, widthDebt: Int, heightDebt: Int): (Int, Int) =
      split.splitAxis match
        case SplitAxis.Horizontal =>
          minimumWidth(split.first, gapDebtFor(split.first, split, widthDebt, axisCharges = true)) ->
            minimumWidth(split.second, gapDebtFor(split.second, split, widthDebt, axisCharges = true))
        case SplitAxis.Vertical =>
          minimumHeight(split.first, gapDebtFor(split.first, split, heightDebt, axisCharges = true)) ->
            minimumHeight(split.second, gapDebtFor(split.second, split, heightDebt, axisCharges = true))

    /** In a terminal, a pane's minimum never claims more of the window than it leaves (#2871): in a window narrower
      * than twice that minimum the split wins instead, down to [[NarrowWindowEditorFloor]] cells. Each pane is judged on
      * its own minimum against the whole window -- not the editor side's sum, nor a split already narrowed by a dock on
      * the other edge -- so a window at least twice any one pane's minimum keeps every pane's full minimum, as
      * `MinimumPaneWidthSpec` pins. The GUI always keeps the full minimum, as `PinnedPanelLayoutSpec` pins.
      */
    def yieldingToDock(split: WorkspaceNode.Split, minimums: (Int, Int), widthDebt: Int): (Int, Int) =
      def yielded(editorSide: WorkspaceNode, windowWidth: Int): Int =
        def yieldedPane(paneId: PaneId): Int =
          val own = minimumEditorWidth(paneId)
          own.min(NarrowWindowEditorFloor).max(own.min(windowWidth - own))
        minimumWidth(editorSide, gapDebtFor(editorSide, split, widthDebt, axisCharges = true), yieldedPane)
      cellGridWindowWidth match
        case Some(windowWidth)
            if split.splitAxis == SplitAxis.Horizontal && separatesDockFromEditor(split.first, split.second) =>
          if split.first.paneIds.nonEmpty then (yielded(split.first, windowWidth), minimums._2)
          else (minimums._1, yielded(split.second, windowWidth))
        case _ => minimums

    def recurse(
      node: WorkspaceNode,
      rect: LayoutRect,
      widthDebt: Int,
      heightDebt: Int
    ): Map[WorkspaceNodeId, LayoutRect] =
      node match
        case leaf: WorkspaceNode.Leaf =>
          Map(leaf.id -> rect)
        case docked: WorkspaceNode.DockedSurface =>
          Map(docked.id -> rect)
        case split: WorkspaceNode.Split =>
          val horizontal                    = split.splitAxis == SplitAxis.Horizontal
          val total                         = if horizontal then rect.width else rect.height
          val requestedExtent               = splitWorkspaceExtent(total, split.ratio)
          val (minimumFirst, minimumSecond) =
            yieldingToDock(split, childMinimums(split, widthDebt, heightDebt), widthDebt)
          val extent                        = clampWorkspaceExtent(total, requestedExtent, minimumFirst, minimumSecond)
          val (firstRect, secondRect) =
            split.splitAxis match
              case SplitAxis.Horizontal =>
                (
                  rect.copy(width = extent),
                  LayoutRect(rect.x + extent, rect.y, rect.width - extent, rect.height)
                )
              case SplitAxis.Vertical =>
                (
                  rect.copy(height = extent),
                  LayoutRect(rect.x, rect.y + extent, rect.width, rect.height - extent)
                )
          def childDebts(child: WorkspaceNode): (Int, Int) =
            (
              gapDebtFor(child, split, widthDebt, axisCharges = horizontal),
              gapDebtFor(child, split, heightDebt, axisCharges = !horizontal)
            )
          val (firstWidthDebt, firstHeightDebt)   = childDebts(split.first)
          val (secondWidthDebt, secondHeightDebt) = childDebts(split.second)
          Map(split.id -> rect) ++
            recurse(split.first, firstRect, firstWidthDebt, firstHeightDebt) ++
            recurse(split.second, secondRect, secondWidthDebt, secondHeightDebt)
    recurse(root, workspaceRect, widthDebt = 0, heightDebt = 0)

  private def splitWorkspaceExtent(total: Int, ratio: Double): Int =
    if total <= 1 then total
    else math.max(1, math.min(total - 1, (total * ratio).toInt))

  private def clampWorkspaceExtent(
    total: Int,
    requested: Int,
    minimumFirst: Int,
    minimumSecond: Int
  ): Int =
    if total <= 1 then total
    else
      val canRespectMinimums = minimumFirst + minimumSecond <= total
      val lower              = if canRespectMinimums then minimumFirst else 1
      val upper              = if canRespectMinimums then total - minimumSecond else total - 1
      requested.max(lower).min(upper)

  private def unionRects(first: LayoutRect, second: LayoutRect): LayoutRect =
    val x      = first.x.min(second.x)
    val y      = first.y.min(second.y)
    val right  = first.right.max(second.right)
    val bottom = first.bottom.max(second.bottom)
    LayoutRect(x, y, right - x, bottom - y)

  def pinnedPanelResizeFromDrag(
    state: AppState,
    viewportSize: ViewportSize,
    cellX: Int,
    cellY: Int
  ): Option[PinnedPanelDragResize] =
    val layout        = LayoutEngine.calculateLayoutWithUI(state, viewportSize)
    val frame         = ChromeFrame.of(state, viewportSize)
    val bounds        = frame.panelBounds
    val contentHeight = bounds.height + frame.tabBarHeight
    val uiElementGap  = math.ceil(math.max(0.0, state.effectiveUiElementGap)).toInt
    // The panel's already-rendered extent at this edge -- the workspace tree's own ratio (issue #817) is the sole
    // size record for a docked panel, so this reads the geometry that ratio just produced rather than any size still
    // carried on a surface.
    val panelSizes = layout.pinnedPanelRects.map {
      case (position, rect) =>
        val extent = position match
          case PanelPosition.Left | PanelPosition.Right => rect.width
          case PanelPosition.Top | PanelPosition.Bottom => rect.height
        position -> extent
    }

    resizeFromDragRegion(layout, cellX, cellY).flatMap { position =>
      val requestedSize =
        position match
          case PanelPosition.Left   => cellX + 1 - bounds.x
          case PanelPosition.Right  => bounds.right - cellX
          case PanelPosition.Top    => cellY + 1 - frame.topMargin
          case PanelPosition.Bottom => bounds.bottom - cellY

      clampedPinnedPanelSize(position, requestedSize, panelSizes, bounds.width, contentHeight, uiElementGap)
        .map(PinnedPanelDragResize(position, _))
    }

  /** The docked panel whose inner edge -- the one cell against the workspace that a drag there resizes -- is at
    * (`cellX`, `cellY`). A drag resizes from anywhere in [[resizeFromDragRegion]], but only this band reads as a
    * handle, so only it earns a resize pointer.
    */
  def pinnedPanelEdgeAt(layout: CalculatedLayout, cellX: Int, cellY: Int): Option[PanelPosition] =
    resizeFromDragRegion(layout, cellX, cellY).filter { position =>
      layout.pinnedPanelRects.get(position).exists { rect =>
        position match
          case PanelPosition.Left   => cellX >= rect.right - 1
          case PanelPosition.Right  => cellX <= rect.x
          case PanelPosition.Top    => cellY >= rect.bottom - 1
          case PanelPosition.Bottom => cellY <= rect.y
      }
    }

  private def resizeFromDragRegion(
    layout: CalculatedLayout,
    cellX: Int,
    cellY: Int
  ): Option[PanelPosition] =
    layout.pinnedPanelRects.collectFirst {
      case (PanelPosition.Left, rect)
          if LayoutRect(
            rect.x,
            rect.y,
            (layout.editorPanelRect.x - rect.x + PinnedPanelDragWorkspaceReach).max(rect.width),
            rect.height
          ).contains(cellX, cellY) =>
        PanelPosition.Left
      case (PanelPosition.Right, rect)
          if LayoutRect(
            (layout.editorPanelRect.right - PinnedPanelDragWorkspaceReach).min(rect.x),
            rect.y,
            (rect.right - (layout.editorPanelRect.right - PinnedPanelDragWorkspaceReach)).max(rect.width),
            rect.height
          ).contains(cellX, cellY) =>
        PanelPosition.Right
      case (PanelPosition.Top, rect)
          if LayoutRect(
            rect.x,
            rect.y,
            rect.width,
            (layout.editorPanelRect.y - rect.y + PinnedPanelDragWorkspaceReach).max(rect.height)
          ).contains(cellX, cellY) =>
        PanelPosition.Top
      case (PanelPosition.Bottom, rect)
          if LayoutRect(
            rect.x,
            (layout.editorPanelRect.bottom - PinnedPanelDragWorkspaceReach).min(rect.y),
            rect.width,
            (rect.bottom - (layout.editorPanelRect.bottom - PinnedPanelDragWorkspaceReach)).max(rect.height)
          ).contains(cellX, cellY) =>
        PanelPosition.Bottom
    }

  private def clampedPinnedPanelSize(
    position: PanelPosition,
    requestedSize: Int,
    panelSizes: Map[PanelPosition, Int],
    terminalWidth: Int,
    contentHeight: Int,
    uiElementGap: Int
  ): Option[Int] =
    position match
      case PanelPosition.Left =>
        panelSizes.get(PanelPosition.Left).map { _ =>
          calculatePinnedAxisSizes(
            Some(requestedSize),
            panelSizes.get(PanelPosition.Right),
            terminalWidth,
            uiElementGap
          ).start
        }
      case PanelPosition.Right =>
        panelSizes.get(PanelPosition.Right).map { _ =>
          calculatePinnedAxisSizes(
            panelSizes.get(PanelPosition.Left),
            Some(requestedSize),
            terminalWidth,
            uiElementGap
          ).end
        }
      case PanelPosition.Top =>
        panelSizes.get(PanelPosition.Top).map { _ =>
          calculatePinnedAxisSizes(
            Some(requestedSize),
            panelSizes.get(PanelPosition.Bottom),
            contentHeight,
            uiElementGap
          ).start
        }
      case PanelPosition.Bottom =>
        panelSizes.get(PanelPosition.Bottom).map { _ =>
          calculatePinnedAxisSizes(
            panelSizes.get(PanelPosition.Top),
            Some(requestedSize),
            contentHeight,
            uiElementGap
          ).end
        }

  private def calculatePinnedAxisSizes(
    startSize: Option[Int],
    endSize: Option[Int],
    total: Int,
    uiElementGap: Int
  ): PinnedAxisSizes =
    val requestedStart = math.max(0, startSize.getOrElse(0))
    val requestedEnd   = math.max(0, endSize.getOrElse(0))
    val hasStart       = requestedStart > 0
    val hasEnd         = requestedEnd > 0
    val reservedGap =
      (if hasStart then uiElementGap else 0) +
        (if hasEnd then uiElementGap else 0)
    val panelBudget = math.max(0, total - reservedGap - 1)
    val endMinimum  = if hasEnd && panelBudget > 1 then 1 else 0
    val startBudget = math.max(0, panelBudget - endMinimum)
    val start       = if hasStart then math.min(requestedStart, startBudget) else 0
    val endBudget   = math.max(0, panelBudget - start)
    val end         = if hasEnd then math.min(requestedEnd, endBudget) else 0

    PinnedAxisSizes(start, end)
