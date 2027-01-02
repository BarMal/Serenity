package com.serenity.ui.layout

import com.serenity.config.CornerPosition
import com.serenity.state.models.*

/** Stacking multiple floating surfaces together: the above- and below-cursor overlay stacks, the vertical offsets that
  * keep a stack's fractional gap rows visually consistent, and the screen-corner overlay stack (issue #1310, mode 3).
  * Split out of `LayoutEngine` (600-line architecture ratchet); single-surface rect/size/anchor resolution lives in
  * [[FloatingSurfaceLayout]], which this calls back into.
  */
object OverlayStackLayout:

  final private[layout] case class CursorStackLayout(
      stack: List[(SurfaceId, LayoutRect)],
      collapsedSurfaceIds: Set[SurfaceId]
  )

  private[layout] def orderedBelowCursorSurfaces(state: AppState): List[UiSurface] =
    val maybeToolbar = state.contextualToolbarSurface.filter(isBelowCursorSurface).toList
    val maybeRunner  = state.commandRunnerSurface.orElse(state.commandPickerSurface).filter(isBelowCursorSurface).toList
    if maybeToolbar.nonEmpty && maybeRunner.nonEmpty then maybeToolbar ++ maybeRunner
    else
      val belowSurfaces = state.floatingSurfaces.filter {
        _.presentation match
          case SurfacePresentation.Floating(_, SurfacePlacement.BelowCursor) => true
          case _                                                             => false
      }
      state.persisted.focus match
        case Focus.Surface(surfaceId) =>
          belowSurfaces.find(_.id == surfaceId) match
            case Some(focused) => List(focused)
            case None          => belowSurfaces.headOption.toList
        case _ =>
          if belowSurfaces.nonEmpty then belowSurfaces.headOption.toList
          else
            state.floatingStatusLineSurface.filter {
              _.presentation match
                case SurfacePresentation.Floating(_, SurfacePlacement.BelowCursor) => true
                case _                                                             => false
            }.toList

  /** Nearest the cursor first. */
  private[layout] def orderedAboveCursorSurfaces(state: AppState): List[UiSurface] =
    state.floatingSurfaces.filter(isAboveCursorSurface).sortBy(aboveCursorRank)

  /** The lens annotates the text under the cursor and sits against it; a peek explains the symbol there and sits just
    * above; anything else (the command runner's cursor peek) floats beyond both.
    */
  private def aboveCursorRank(surface: UiSurface): Int =
    surface.content match
      case SurfaceContent.CommentLens(_) => 0
      case _ if surface.isFloatingPeek   => 1
      case _                             => 2

  private def isAboveCursorSurface(surface: UiSurface): Boolean =
    surface.presentation match
      case SurfacePresentation.Floating(_, SurfacePlacement.AboveCursor) => true
      case _                                                             => false

  private def isBelowCursorSurface(surface: UiSurface): Boolean =
    surface.presentation match
      case SurfacePresentation.Floating(_, SurfacePlacement.BelowCursor) => true
      case _                                                             => false

  private[layout] def calculateBelowCursorOverlayStack(
    surfaces: List[UiSurface],
    state: AppState,
    panes: LaidOutPanes
  ): CursorStackLayout =
    if surfaces.isEmpty then CursorStackLayout(Nil, Set.empty)
    else if surfaces.length == 1 then
      CursorStackLayout(
        surfaces.flatMap(surface =>
          FloatingSurfaceLayout.calculateFloatingSurfaceRect(surface, state, panes).map(surface.id -> _)
        ),
        Set.empty
      )
    else
      // The command-runner two-surface stack case (main palette + its settings-group submenu) is gone -- a settings
      // group now renders on the one `CommandPalette` surface instead of a second floating one (issue #1059), so
      // every below-cursor multi-surface case now goes through the same generic stacking.
      stackBelowCursorSurfaces(surfaces, state, panes)

  /** Stacks `surfaces` (nearest the cursor first) upward from the cursor, each above the previous. A lone surface keeps
    * its own placement. When the stack does not fit above the cursor, unfocused surfaces collapse to a one-line summary
    * from the far end inward; if it still does not fit, it is clamped down from the top of the pane, each surface
    * shrinking to the room left -- the below-cursor stack's overflow rule, mirrored.
    */
  private[layout] def calculateAboveCursorOverlayStack(
    surfaces: List[UiSurface],
    state: AppState,
    panes: LaidOutPanes
  ): CursorStackLayout =
    val preferredRects = surfaces.flatMap(surface =>
      FloatingSurfaceLayout.calculateFloatingSurfaceRect(surface, state, panes).map(surface -> _)
    )
    val nearestAnchor = surfaces.headOption.flatMap(surface =>
      FloatingSurfaceLayout.calculateFloatingAnchorFrame(surface, state, panes).map(surface -> _)
    )
    (preferredRects, nearestAnchor) match
      case (List((surface, rect)), _) => CursorStackLayout(List(surface.id -> rect), Set.empty)
      case (_ :: _ :: _, Some((nearest, anchorFrame))) =>
        val cursorGapRows =
          FloatingSurfaceLayout.wholeRowOrigin(FloatingSurfaceLayout.floatingCursorGapRows(state, nearest.content))
        val stackGapRows = FloatingSurfaceLayout.wholeRowOrigin(FloatingSurfaceLayout.floatingStackGapRows(state))
        val stackBottom  = anchorFrame.screenPosition.y - cursorGapRows
        val room         = stackBottom - anchorFrame.contentRect.y
        val collapsed    = collapsedToFit(preferredRects, room, stackGapRows, state)
        val fitted = preferredRects.map { (surface, rect) =>
          val height = if collapsed.contains(surface.id) then collapsedHeight(surface) else rect.height
          surface -> rect.copy(height = height)
        }
        val placed =
          if stackHeight(fitted, stackGapRows) <= room then placeUpward(fitted, stackBottom, stackGapRows)
          else placeDownFromTop(fitted, anchorFrame.contentRect, stackGapRows)
        CursorStackLayout(placed, collapsed.filter(id => placed.exists(_._1 == id)))
      case _ => CursorStackLayout(Nil, Set.empty)

  private def collapsedToFit(
    rects: List[(UiSurface, LayoutRect)],
    room: Int,
    stackGapRows: Int,
    state: AppState
  ): Set[SurfaceId] =
    val focusedId = state.persisted.focus match
      case Focus.Surface(surfaceId) => Some(surfaceId)
      case _                        => None
    val collapsible =
      rects.reverse.filter((surface, rect) => !focusedId.contains(surface.id) && rect.height > collapsedHeight(surface))
    collapsible
      .foldLeft((Set.empty[SurfaceId], stackHeight(rects, stackGapRows))) {
        case ((ids, height), (surface, rect)) =>
          if height <= room then (ids, height) else (ids + surface.id, height - rect.height + collapsedHeight(surface))
      }
      ._1

  /** One summary row inside the surface's own frame -- what `OverlayViewModel` paints for a collapsed surface. */
  private def collapsedHeight(surface: UiSurface): Int =
    1 + 2 * SurfaceFrameLayout.borderCellsFor(surface.content)

  private def stackHeight(rects: List[(UiSurface, LayoutRect)], stackGapRows: Int): Int =
    rects.map(_._2.height).sum + stackGapRows * (rects.length - 1).max(0)

  private def placeUpward(
    rects: List[(UiSurface, LayoutRect)],
    stackBottom: Int,
    stackGapRows: Int
  ): List[(SurfaceId, LayoutRect)] =
    rects
      .foldLeft((stackBottom, List.empty[(SurfaceId, LayoutRect)])) {
        case ((bottom, acc), (surface, rect)) =>
          val y = bottom - rect.height
          (y - stackGapRows, acc :+ (surface.id -> rect.copy(y = y)))
      }
      ._2

  private def placeDownFromTop(
    rects: List[(UiSurface, LayoutRect)],
    contentRect: LayoutRect,
    stackGapRows: Int
  ): List[(SurfaceId, LayoutRect)] =
    rects.reverse
      .foldLeft((contentRect.y, List.empty[(SurfaceId, LayoutRect)])) {
        case ((top, acc), (surface, rect)) =>
          val height = math.min(rect.height, math.max(0, contentRect.bottom - top))
          (top + height + stackGapRows, (surface.id -> rect.copy(y = top, height = height)) :: acc)
      }
      ._2
      .filter(_._2.height > 0)

  private[layout] def floatingOverlayOffsets(
    aboveSurfaces: List[UiSurface],
    aboveRects: List[(SurfaceId, LayoutRect)],
    belowSurfaces: List[UiSurface],
    belowRects: List[(SurfaceId, LayoutRect)],
    state: AppState,
    panes: LaidOutPanes
  ): Map[SurfaceId, Double] =
    val aboveById       = aboveSurfaces.map(surface => surface.id -> surface).toMap
    val stackedAboveIds = aboveSurfaces.map(_.id)
    val aboveStackRemainder = FloatingSurfaceLayout.floatingStackGapRows(state) -
      FloatingSurfaceLayout.wholeRowOrigin(FloatingSurfaceLayout.floatingStackGapRows(state))
    val aboveOffsets = aboveRects.flatMap { (surfaceId, rect) =>
      aboveById.get(surfaceId).flatMap { surface =>
        val gap        = FloatingSurfaceLayout.floatingCursorGapRows(state, surface.content)
        val stackIndex = stackedAboveIds.indexOf(surfaceId).max(0)
        FloatingSurfaceLayout.calculateFloatingAnchorFrame(surface, state, panes).map { anchorFrame =>
          surfaceId -> clampedFloatingOffset(
            rect,
            anchorFrame.contentRect,
            FloatingSurfaceLayout.wholeRowOrigin(gap).toDouble - gap - stackIndex * aboveStackRemainder
          )
        }
      }
    }
    val firstBelowDirection = for
      surface   <- belowSurfaces.headOption
      (_, rect) <- belowRects.headOption
      anchorY <- FloatingSurfaceLayout
        .calculateFloatingAnchorFrame(surface, state, panes)
        .map(_.screenPosition.y)
    yield if rect.y <= anchorY then -1.0 else 1.0
    val cursorRemainder = belowSurfaces.headOption
      .map(surface =>
        val gap = FloatingSurfaceLayout.floatingCursorGapRows(state, surface.content)
        gap - FloatingSurfaceLayout.wholeRowOrigin(gap)
      )
      .getOrElse(0.0)
    val stackGap        = FloatingSurfaceLayout.floatingStackGapRows(state)
    val stackRemainder  = stackGap - FloatingSurfaceLayout.wholeRowOrigin(stackGap)
    val direction       = firstBelowDirection.getOrElse(1.0)
    val belowSurfaceIds = belowSurfaces.map(_.id).toSet
    val belowContentRect = belowSurfaces.headOption
      .flatMap(surface => FloatingSurfaceLayout.calculateFloatingAnchorFrame(surface, state, panes))
      .map(_.contentRect)
    val belowOffsets = belowRects.zipWithIndex.collect {
      case ((surfaceId, rect), index) if belowSurfaceIds.contains(surfaceId) =>
        val desiredOffset = direction * (cursorRemainder + index * stackRemainder)
        surfaceId -> belowContentRect
          .map(contentRect => clampedFloatingOffset(rect, contentRect, desiredOffset))
          .getOrElse(desiredOffset)
    }
    (aboveOffsets ++ belowOffsets).toMap

  private def clampedFloatingOffset(rect: LayoutRect, contentRect: LayoutRect, desiredOffset: Double): Double =
    math.max(contentRect.y - rect.y, math.min(desiredOffset, contentRect.bottom - rect.bottom))

  private def stackBelowCursorSurfaces(
    surfaces: List[UiSurface],
    state: AppState,
    panes: LaidOutPanes
  ): CursorStackLayout =
    val preferredRects =
      surfaces.flatMap(surface =>
        FloatingSurfaceLayout.calculateFloatingSurfaceRect(surface, state, panes).map(surface -> _)
      )
    val anchorFrameOpt =
      surfaces.headOption.flatMap(surface => FloatingSurfaceLayout.calculateFloatingAnchorFrame(surface, state, panes))
    val baseRects = anchorFrameOpt.fold(preferredRects)(frame => fitPaletteBelow(preferredRects, frame, state))
    anchorFrameOpt match
      case None =>
        CursorStackLayout(Nil, Set.empty)
      case Some(_) if baseRects.isEmpty =>
        CursorStackLayout(Nil, Set.empty)
      case Some(anchorFrame) =>
        val gapRows = surfaces.headOption
          .map(surface =>
            FloatingSurfaceLayout.wholeRowOrigin(FloatingSurfaceLayout.floatingCursorGapRows(state, surface.content))
          )
          .getOrElse(0)
        val stackGapRows    = FloatingSurfaceLayout.wholeRowOrigin(FloatingSurfaceLayout.floatingStackGapRows(state))
        val availableBottom = anchorFrame.contentRect.bottom
        val totalHeight     = baseRects.map(_._2.height).sum + (stackGapRows * (baseRects.length - 1).max(0))
        val preferredBelowY = anchorFrame.screenPosition.y + 1 + gapRows
        val preferredAboveY = anchorFrame.screenPosition.y - gapRows - totalHeight
        val stackY =
          if preferredBelowY + totalHeight <= availableBottom then preferredBelowY
          else if preferredAboveY >= anchorFrame.contentRect.y then preferredAboveY
          else
            math.max(
              anchorFrame.contentRect.y,
              math.min(preferredBelowY, availableBottom - math.min(totalHeight, anchorFrame.contentRect.height))
            )
        val (_, stacked) = baseRects.foldLeft((stackY, List.empty[(SurfaceId, LayoutRect)])) {
          case ((currentY, acc), (surface, rect)) =>
            val heightBudget   = math.max(0, availableBottom - currentY)
            val adjustedHeight = math.min(rect.height, heightBudget)
            val adjustedY      = if adjustedHeight == 0 then availableBottom else currentY
            (
              adjustedY + adjustedHeight + stackGapRows,
              acc :+ (surface.id -> rect.copy(y = adjustedY, height = adjustedHeight))
            )
        }
        CursorStackLayout(stacked.filter(_._2.height > 0), Set.empty)

  /** The palette sized itself to the room below the caret on its own (#1045); in a stack it shares that room, so it
    * gives its extra rows back first -- down to its density minimum -- before the whole stack would flip above.
    */
  private def fitPaletteBelow(
    rects: List[(UiSurface, LayoutRect)],
    anchorFrame: FloatingSurfaceLayout.FloatingAnchorFrame,
    state: AppState
  ): List[(UiSurface, LayoutRect)] =
    val gapRows = rects.headOption
      .map(entry =>
        FloatingSurfaceLayout.wholeRowOrigin(FloatingSurfaceLayout.floatingCursorGapRows(state, entry._1.content))
      )
      .getOrElse(0)
    val stackGapRows = FloatingSurfaceLayout.wholeRowOrigin(FloatingSurfaceLayout.floatingStackGapRows(state))
    val totalHeight  = rects.map(_._2.height).sum + (stackGapRows * (rects.length - 1).max(0))
    val overflow     = anchorFrame.screenPosition.y + 1 + gapRows + totalHeight - anchorFrame.contentRect.bottom
    if overflow <= 0 then rects
    else
      rects.map { (surface, rect) =>
        surface.content match
          case SurfaceContent.CommandPalette(_) =>
            val shrinkable = math.max(0, rect.height - FloatingSurfaceLayout.commandSurfaceMinimumHeight(state))
            surface -> rect.copy(height = rect.height - math.min(overflow, shrinkable))
          case _ => surface -> rect
      }

  /** One panel's slot in a corner stack (issue #1310, mode 3): an id plus preferred size, ordered from the screen edge
    * outward -- deliberately its own type rather than reusing `FloatingSurfaceLayout.FrozenPeekSlot`, since a corner
    * stack has no cursor anchor and a different overflow policy (collapse the tail, not clip each row).
    */
  final case class CornerPanelSlot(id: SurfaceId, preferredWidth: Int, preferredHeight: Int)

  final case class CornerOverlayLayout(stack: List[(SurfaceId, LayoutRect)], collapsedSurfaceIds: Set[SurfaceId])

  /** Every surface placed in a screen corner -- notices (#1717) -- stacked inside `area` with a cell of margin, newest
    * nearest the corner. A surface the corner has no room left for is not placed, so not painted.
    */
  private[layout] def calculateCornerOverlays(state: AppState, area: LayoutRect): List[(SurfaceId, LayoutRect)] =
    val inset   = LayoutRect(area.x + 1, area.y + 1, math.max(0, area.width - 2), math.max(0, area.height - 2))
    val gapRows = FloatingSurfaceLayout.wholeRowOrigin(FloatingSurfaceLayout.floatingStackGapRows(state))
    val cornered = state.floatingSurfaces.reverse.collect {
      case surface @ UiSurface(_, _, SurfacePresentation.Floating(_, SurfacePlacement.Corner(position)), _) =>
        position -> surface
    }
    CornerPosition.values.toList.flatMap { position =>
      val slots = cornered.collect {
        case (`position`, surface) =>
          val width = FloatingSurfaceSizing.width(surface.content, state, inset)
          CornerPanelSlot(surface.id, width, FloatingSurfaceSizing.height(surface.content, width, inset.height, state))
      }
      calculateCornerOverlayStack(position, slots, inset, gapRows).stack
    }

  /** The whole top row, for each surface that takes it: not inset like a corner, since it covers the row. */
  private[layout] def calculateTopEdgeOverlays(state: AppState, viewport: ViewportSize): List[(SurfaceId, LayoutRect)] =
    state.floatingSurfaces.collect {
      case UiSurface(id, _, SurfacePresentation.Floating(_, SurfacePlacement.TopEdge), _) =>
        id -> LayoutRect(0, 0, viewport.width, 1)
    }

  /** Each menu opened under a menu bar title, as wide as it asks to be and no taller than the window below the bar. */
  private[layout] def calculateUnderTitleOverlays(
    state: AppState,
    viewport: ViewportSize,
    frame: ChromeFrame
  ): List[(SurfaceId, LayoutRect)] =
    val top = frame.menuBarRect.fold(0)(_.bottom)
    state.floatingSurfaces.collect {
      case UiSurface(id, content, SurfacePresentation.Floating(_, SurfacePlacement.UnderTitle(column)), _) =>
        val window = LayoutRect(0, top, viewport.width, math.max(1, viewport.height - top))
        val width  = math.max(1, FloatingSurfaceSizing.width(content, state, window))
        val height = math.max(1, FloatingSurfaceSizing.height(content, width, window.height, state))
        val x      = math.max(0, math.min(column, viewport.width - width))
        id -> LayoutRect(x, top, width, math.min(height, window.height))
    }

  private val PointerMenuWindowShare = 0.6

  /** Each menu opened with the pointer: its corner there, turned left or up where the window ends first, and no taller
    * than a share of the window.
    */
  private[layout] def calculateAtPointerOverlays(
    state: AppState,
    viewport: ViewportSize
  ): List[(SurfaceId, LayoutRect)] =
    val window = LayoutRect(0, 0, viewport.width, viewport.height)
    val limit  = math.max(1, math.floor(window.height * PointerMenuWindowShare).toInt)
    state.floatingSurfaces.collect {
      case UiSurface(id, content, SurfacePresentation.Floating(_, SurfacePlacement.AtPointer(column, row)), _) =>
        val width  = math.max(1, FloatingSurfaceSizing.width(content, state, window))
        val height = math.max(1, math.min(FloatingSurfaceSizing.height(content, width, limit, state), limit))
        id -> LayoutRect(turned(column, width, window.width), turned(row, height, window.height), width, height)
    }

  // From `at` on where that fits, else ending at it, else as near as the window allows.
  private def turned(at: Int, length: Int, room: Int): Int =
    if at + length <= room then math.max(0, at)
    else if at - length >= 0 then math.min(at, room) - length
    else math.max(0, room - length)

  /** Each open submenu beside the row that opened it, in the order the chain opened them, so every parent is placed
    * before its child: to the parent's right, or to its left where the window ends first, its first row level with that
    * row, and moved up where it would leave the window. `placed` holds the rects already given to other surfaces.
    */
  private[layout] def calculateBesideRowOverlays(
    state: AppState,
    viewport: ViewportSize,
    placed: List[(SurfaceId, LayoutRect)]
  ): List[(SurfaceId, LayoutRect)] =
    val chain = ContextMenuChain.of(state)
    chain
      .zip(chain.drop(1))
      .foldLeft((placed.toMap, List.empty[(SurfaceId, LayoutRect)])) {
        case ((known, beside), ((parent, parentMenu), (surface, menu))) =>
          surface.presentation match
            case SurfacePresentation.Floating(_, SurfacePlacement.BesideRow(row)) =>
              val rect = for
                parentRect <- known.get(parent.id)
                rowTop     <- itemTop(parentMenu, parentRect, row, state)
              yield besideRow(surface.content, menu, parentRect, rowTop, viewport, state)
              rect.fold((known, beside))(r => (known + (surface.id -> r), beside :+ (surface.id -> r)))
            case _ => (known, beside)
      }
      ._2

  private def besideRow(
    content: SurfaceContent,
    menu: ContextMenu,
    parent: LayoutRect,
    rowTop: Double,
    viewport: ViewportSize,
    state: AppState
  ): LayoutRect =
    val window = LayoutRect(0, 0, viewport.width, viewport.height)
    val width  = math.max(1, FloatingSurfaceSizing.width(content, state, window))
    val height =
      math.min(math.max(1, FloatingSurfaceSizing.height(content, width, window.height, state)), window.height)
    val right          = parent.x + parent.width
    val x              = if right + width <= viewport.width then right else math.max(0, parent.x - width)
    val firstRowOffset = itemTop(menu, LayoutRect(0, 0, width, height), 0, state).getOrElse(0.0)
    val y              = math.max(0, math.min(math.round(rowTop - firstRowOffset).toInt, viewport.height - height))
    LayoutRect(x, y, width, height)

  private def itemTop(menu: ContextMenu, rect: LayoutRect, row: Int, state: AppState): Option[Double] =
    ContextMenuSurfaceComposition
      .forState(menu, rect, state)
      .paintBoxes
      .find(_.focusId.contains(ContextMenuSurfaceComposition.itemFocusId(row)))
      .map(_.rect.y)

  /** Lays out every panel assigned to one screen corner as a vertical list (issue #1310, mode 3), stacking from the
    * corner outward -- the first slot sits closest to the corner itself. Unlike `stackBelowCursorSurfaces`, which
    * shrinks each surface to fit, panels here either fit at their preferred height or collapse: once a slot's
    * cumulative height would exceed `contentRect.height`, that slot and every slot after it (in `slots` order) report
    * as `collapsedSurfaceIds` instead of a placed rect, for the caller to render as a "+N more" summary -- the same
    * idiom `SurfaceContentResolver.groupPreviewRows` already uses, applied to whole panels instead of rows.
    */
  def calculateCornerOverlayStack(
    position: CornerPosition,
    slots: List[CornerPanelSlot],
    contentRect: LayoutRect,
    gapRows: Int
  ): CornerOverlayLayout =
    if slots.isEmpty then CornerOverlayLayout(Nil, Set.empty)
    else
      val isBottom = position == CornerPosition.BottomLeft || position == CornerPosition.BottomRight
      val isRight  = position == CornerPosition.TopRight || position == CornerPosition.BottomRight

      val cumulativeHeights = slots.zipWithIndex
        .scanLeft(0) { case (used, (slot, index)) => used + slot.preferredHeight + (if index == 0 then 0 else gapRows) }
        .drop(1)
      val fitCount            = math.max(0, cumulativeHeights.lastIndexWhere(_ <= contentRect.height) + 1)
      val (visible, overflow) = slots.splitAt(fitCount)

      def xFor(width: Int): Int = if isRight then contentRect.right - width else contentRect.x

      val placed =
        if isBottom then
          visible
            .foldLeft((contentRect.bottom, List.empty[(SurfaceId, LayoutRect)])) {
              case ((bottomEdge, acc), slot) =>
                val y = bottomEdge - (if acc.isEmpty then 0 else gapRows) - slot.preferredHeight
                (
                  y,
                  acc :+ (slot.id -> LayoutRect(
                    xFor(slot.preferredWidth),
                    y,
                    slot.preferredWidth,
                    slot.preferredHeight
                  ))
                )
            }
            ._2
        else
          visible
            .foldLeft((contentRect.y, List.empty[(SurfaceId, LayoutRect)])) {
              case ((topEdge, acc), slot) =>
                val y = topEdge + (if acc.isEmpty then 0 else gapRows)
                (
                  y + slot.preferredHeight,
                  acc :+ (slot.id -> LayoutRect(
                    xFor(slot.preferredWidth),
                    y,
                    slot.preferredWidth,
                    slot.preferredHeight
                  ))
                )
            }
            ._2

      CornerOverlayLayout(placed, overflow.map(_.id).toSet)
