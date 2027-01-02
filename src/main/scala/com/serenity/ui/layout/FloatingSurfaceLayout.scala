package com.serenity.ui.layout

import scala.annotation.tailrec

import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, InterfaceDensityMetrics}
import com.serenity.state.models.*

/** Rect, size and cursor-anchor resolution for a single floating surface -- both the live, cursor-tracking path and the
  * cursor-peek prototype's frozen-anchor variant. Split out of `LayoutEngine` (600-line architecture ratchet); stacking
  * multiple floating surfaces together lives in [[OverlayStackLayout]], which calls back into the `private[layout]`
  * helpers here.
  */
object FloatingSurfaceLayout:

  private[layout] def calculateFloatingSurfaceRect(
    surface: UiSurface,
    state: AppState,
    panes: LaidOutPanes,
    topYOverride: Option[Int] = None,
    forcedHeight: Option[Int] = None
  ): Option[LayoutRect] =
    val caretPane = for
      paneId   <- state.persisted.layout.activeEditorPaneId
      pane     <- state.persisted.layout.editorPanes.get(paneId)
      bufferId <- pane.bufferId
      buffer   <- state.persisted.buffers.get(bufferId)
    yield (paneId, buffer)
    caretPane match
      case None if placedWithoutCaret(surface, state) =>
        state.runtime.viewportSize.map(caretlessRect(surface.content, _, state, topYOverride, forcedHeight))
      case None => None
      case Some((paneId, buffer)) =>
        panes.layouts
          .get(paneId)
          .flatMap(paneLayout =>
            calculateFloatingSurfaceRect(
              surface,
              buffer,
              paneId,
              paneLayout.contentRect,
              panes,
              state,
              topYOverride,
              forcedHeight
            )
          )

  /** A surface holding the keyboard still needs a place with no caret (the start page, or a pane left empty by closing
    * its last document): left without one, it took every key while drawn nowhere. The start page draws itself, and a
    * toolbar with no selection has nothing to act on.
    */
  private def placedWithoutCaret(surface: UiSurface, state: AppState): Boolean =
    surface.content match
      case SurfaceContent.StartPage(_) | SurfaceContent.ContextualToolbar(_)            => false
      case SurfaceContent.CommandPalette(_)                                             => true
      case SurfaceContent.ModalWorkflow(Modal.ListPicker(list)) if list.isCommandPicker => true
      case _ => state.persisted.focus == Focus.Surface(surface.id)

  /** Find, Replace and the line prompt are as wide as the text they act on; with no text they keep to the dialogs'
    * width rather than spanning the window.
    */
  private def caretlessWidth(content: SurfaceContent, width: Int): Int =
    content match
      case SurfaceContent.ModalWorkflow(_: Modal.Find | _: Modal.ReplaceWorkflow | _: Modal.TextPrompt) =>
        FloatingSurfaceSizing.capWidth(width)
      case _ => width

  /** Centred across the window with its top a fifth of the way down. */
  private def caretlessRect(
    content: SurfaceContent,
    viewport: ViewportSize,
    state: AppState,
    topYOverride: Option[Int],
    forcedHeight: Option[Int]
  ): LayoutRect =
    val window = LayoutRect(0, 0, viewport.width, viewport.height)
    val width  = caretlessWidth(content, FloatingSurfaceSizing.width(content, state, window))
    val top    = topYOverride.getOrElse(viewport.height / 5)
    val height = forcedHeight.getOrElse(
      calculateFloatingSurfaceHeight(content, width, viewport.height, state, viewport.height - top)
    )
    LayoutRect(
      x = math.max(0, (viewport.width - width) / 2),
      y = math.max(0, math.min(top, viewport.height - height)),
      width = width,
      height = height
    )

  private def calculateFloatingSurfaceRect(
    surface: UiSurface,
    buffer: Buffer,
    paneId: PaneId,
    contentRect: LayoutRect,
    panes: LaidOutPanes,
    state: AppState,
    topYOverride: Option[Int],
    forcedHeight: Option[Int]
  ): Option[LayoutRect] =
    surface.content match
      case SurfaceContent.CommandRunnerPeek(_) =>
        calculateFrozenCursorPeekRect(surface, contentRect, state)
      case _ =>
        calculateLiveFloatingSurfaceRect(surface, buffer, paneId, contentRect, panes, state, topYOverride, forcedHeight)

  /** The cursor-peek prototype's own rect resolution -- deliberately never calls [[floatingAnchor]] or
    * `LaidOutPanes.screenPosition`: `state.runtime.pointerGesture.cursorPeekResolvedAnchor` was already resolved once,
    * at render time, by `CursorPeekAnchorResolution` (state.manager), and is reused verbatim here on every subsequent
    * paint rather than re-derived, so a reformat underneath an open peek cannot move it. Sizing
    * (`calculateFloatingSurfaceWidth`/`calculateFloatingSurfaceHeight`) is still shared with the live path for a
    * consistent look.
    */
  private def calculateFrozenCursorPeekRect(
    surface: UiSurface,
    contentRect: LayoutRect,
    state: AppState
  ): Option[LayoutRect] =
    for
      anchorScreenPosition <- state.runtime.pointerGesture.cursorPeekResolvedAnchor
      placement <- surface.presentation match
        case SurfacePresentation.Floating(_, p) => Some(p)
        case _                                  => None
      preferredWidth  = calculateFloatingSurfaceWidth(contentRect.width)
      preferredHeight = calculateFloatingSurfaceHeight(surface.content, preferredWidth, contentRect.height, state)
      gapRows         = wholeRowOrigin(floatingCursorGapRows(state, surface.content))
      slot            = FrozenPeekSlot(surface.id, preferredWidth, preferredHeight)
      placed <- resolveFrozenCursorPeekStack(
        List(slot),
        anchorScreenPosition,
        contentRect,
        placement,
        gapRows
      ).headOption
    yield placed.rect

  private def calculateLiveFloatingSurfaceRect(
    surface: UiSurface,
    buffer: Buffer,
    paneId: PaneId,
    contentRect: LayoutRect,
    panes: LaidOutPanes,
    state: AppState,
    topYOverride: Option[Int],
    forcedHeight: Option[Int]
  ): Option[LayoutRect] =
    val preferredWidth = FloatingSurfaceSizing.width(surface.content, state, contentRect)
    val gapRows        = wholeRowOrigin(floatingCursorGapRows(state, surface.content))

    for
      anchor         <- floatingAnchor(surface, state, buffer)
      screenPosition <- panes.anchorPosition(paneId, anchor)
      if surface.content match
        case SurfaceContent.ContextualToolbar(_) => contentRect.contains(screenPosition.x, screenPosition.y)
        case _                                   => true
    yield
      val horizontalAnchorX = toolbarSelectionEndScreenPosition(surface, buffer, paneId, panes)
        .filter(_.y == screenPosition.y)
        .map(selectionEnd => (screenPosition.x + selectionEnd.x) / 2)
        .getOrElse(screenPosition.x)
      val overlayX = surface.content match
        // The command palette/settings surface -- and the shortcuts-help reference (issue #1247), for the same
        // reason -- is horizontally centered on screen, not cursor-anchored: unlike the contextual toolbar (anchored
        // to a text selection) or other floating content, its width and content bear no relationship to the cursor's
        // horizontal position, and cursor-anchoring left it pinned near whichever column the caret happened to be in
        // -- often far from center, sometimes hard against an edge. Vertical placement (above/below the cursor,
        // `overlayY` below) is unaffected.
        // Settings opens where the palette is, so it is placed by the palette's own rule, below.
        case content @ SurfaceContent.CommandPalette(_) if !placedLikePalette(content) =>
          contentRect.x + math.max(0, (contentRect.width - preferredWidth) / 2)
        case SurfaceContent.ShortcutsHelp(_, _) | SurfaceContent.ModalWorkflow(Modal.FileWorkflow(_)) =>
          contentRect.x + math.max(0, (contentRect.width - preferredWidth) / 2)
        case _ =>
          math.max(
            contentRect.x,
            math.min(horizontalAnchorX - (preferredWidth / 2), contentRect.right - preferredWidth)
          )
      // Below the anchor's whole text line: a tall prose row reaches past the cell under its top.
      val belowAnchorY = panes
        .anchorBottomRow(paneId, anchor)
        .fold(screenPosition.y + 1 + gapRows)(bottom => math.max(screenPosition.y + 1 + gapRows, bottom))
      val preferredBelowY = toolbarSelectionEndScreenPosition(surface, buffer, paneId, panes)
        .map(_.y + 1 + gapRows)
        .getOrElse(belowAnchorY)
      val roomBelow = contentRect.bottom - preferredBelowY
      val roomAbove = screenPosition.y - gapRows - contentRect.y
      // The palette and Settings open below when their tallest fits there, or when there is more room below than above,
      // and fit the side they chose: both decide alike, so they open on the same side and stay there.
      val paletteBelow = roomBelow >= paletteReferenceHeight(state) || roomBelow >= roomAbove
      val roomOnPreferredSide = surface.presentation match
        case SurfacePresentation.Floating(_, SurfacePlacement.BelowCursor) if placedLikePalette(surface.content) =>
          if paletteBelow then roomBelow else roomAbove
        case SurfacePresentation.Floating(_, SurfacePlacement.AboveCursor) => roomAbove
        case SurfacePresentation.Floating(_, SurfacePlacement.BelowCursor) => roomBelow
        case _                                                             => contentRect.height
      val preferredHeight =
        calculateFloatingSurfaceHeight(surface.content, preferredWidth, contentRect.height, state, roomOnPreferredSide)
      val finalHeight     = forcedHeight.getOrElse(preferredHeight)
      val preferredAboveY = screenPosition.y - finalHeight - gapRows
      val overlayY = topYOverride.getOrElse(surface.presentation match
        case SurfacePresentation.Floating(_, SurfacePlacement.AboveCursor) =>
          surface.content match
            case SurfaceContent.ContextualToolbar(_)
                if preferredAboveY < contentRect.y &&
                  preferredBelowY + finalHeight <= contentRect.bottom =>
              preferredBelowY
            case _ =>
              math.max(contentRect.y, preferredAboveY)
        case SurfacePresentation.Floating(_, SurfacePlacement.BelowCursor) =>
          surface.content match
            case SurfaceContent.ContextualToolbar(_) if preferredAboveY >= contentRect.y =>
              preferredAboveY
            case content if placedLikePalette(content) =>
              if paletteBelow then preferredBelowY
              else math.max(contentRect.y, screenPosition.y - finalHeight - gapRows)
            case _ if preferredBelowY + finalHeight <= contentRect.bottom =>
              preferredBelowY
            case _ =>
              math.max(contentRect.y, screenPosition.y - finalHeight - gapRows)
        case _ =>
          contentRect.y)

      LayoutRect(
        x = overlayX,
        y = math.max(contentRect.y, math.min(overlayY, contentRect.bottom - finalHeight)),
        width = preferredWidth,
        height = finalHeight
      )

  private def toolbarSelectionEndScreenPosition(
    surface: UiSurface,
    buffer: Buffer,
    paneId: PaneId,
    panes: LaidOutPanes
  ): Option[ScreenPosition] =
    surface.content match
      case SurfaceContent.ContextualToolbar(_) =>
        buffer.primarySelection.flatMap(selection => panes.screenPosition(paneId, selection.end))
      case _ =>
        None

  final private[layout] case class FloatingAnchorFrame(contentRect: LayoutRect, screenPosition: ScreenPosition)

  private[layout] def calculateFloatingAnchorFrame(
    surface: UiSurface,
    state: AppState,
    panes: LaidOutPanes
  ): Option[FloatingAnchorFrame] =
    for
      paneId         <- state.persisted.layout.activeEditorPaneId
      pane           <- state.persisted.layout.editorPanes.get(paneId)
      paneLayout     <- panes.layouts.get(paneId)
      bufferId       <- pane.bufferId
      buffer         <- state.persisted.buffers.get(bufferId)
      anchor         <- floatingAnchor(surface, state, buffer)
      screenPosition <- panes.anchorPosition(paneId, anchor)
    yield FloatingAnchorFrame(paneLayout.contentRect, screenPosition)

  private def calculateFloatingSurfaceWidth(maxWidth: Int): Int =
    FloatingSurfaceSizing.capWidth(maxWidth)

  private[layout] def floatingCursorGapRows(state: AppState, content: SurfaceContent): Double =
    content match
      // A cursor gap someone has set moves the palette and Settings alike, so they still line up.
      case content if placedLikePalette(content) =>
        state.persisted.config.surfaceConfig.commandRunnerCursorGapRows
          .fold(floatingStackGapRows(state))(math.max(0.0, _))
      case SurfaceContent.CommandPalette(_) =>
        math.max(0.0, state.effectiveCommandRunnerCursorGapRows)
      case _ => floatingStackGapRows(state)

  /** The command picker, and Settings, which opens where the picker is and is placed by the same rule. */
  private[layout] def placedLikePalette(content: SurfaceContent): Boolean =
    content match
      case SurfaceContent.ModalWorkflow(Modal.ListPicker(picker)) => picker.isCommandPicker
      case SurfaceContent.CommandPalette(runner) =>
        runner.surface match
          case _: com.serenity.command.CommandRunnerSurface.Settings => true
          case _                                                     => false
      case _ => false

  /** The most rows the palette and Settings list at once: `command_runner.visible_rows` when set, else the picker's. */
  private[layout] def paletteMaxRows(state: AppState): Int =
    state.persisted.config.surfaceConfig.commandRunnerVisibleRows
      .fold(ListPickerComposition.VisibleRows)(AppConfig.clampCommandRunnerVisibleRows)

  /** The height the palette and Settings take at their tallest, which decides the side they open on. */
  private def paletteReferenceHeight(state: AppState): Int =
    commandSurfaceFrameHeight(state, paletteMaxRows(state))

  private[layout] def floatingStackGapRows(state: AppState): Double =
    Option
      .when(state.effectiveUiElementGap > 0.0)(state.effectiveUiElementGap)
      .getOrElse(InterfaceDensityMetrics.forDensity(state.persisted.config.interfaceDensity).overlayGapRows.toDouble)

  private[layout] def wholeRowOrigin(rows: Double): Int =
    math.floor(math.max(0.0, rows)).toInt

  private[layout] def calculateFloatingSurfaceHeight(
    content: SurfaceContent,
    maxWidth: Int,
    maxHeight: Int,
    state: AppState,
    roomOnPreferredSide: Int = Int.MaxValue
  ): Int =
    FloatingSurfaceSizing.height(content, maxWidth, maxHeight, state, roomOnPreferredSide)

  /** The share of the available height a command surface may take when no explicit row count is configured. */
  private val CommandSurfaceViewportShare = 0.6

  /** The command palette's frame height: an explicit `command_runner.visible_rows` wins; otherwise as many rows as fit
    * in [[CommandSurfaceViewportShare]] of the space available and in the room on the side it is anchored to, never
    * fewer than the density's own minimum (#1045: a flat per-density cap showed three commands on any window, however
    * tall). Sizing to the room keeps the palette below the caret as it grows rather than flipping above it.
    */
  private[layout] def commandSurfaceMaxHeight(state: AppState, maxHeight: Int, roomOnPreferredSide: Int): Int =
    val config      = state.persisted.config
    val minimumRows = InterfaceDensityMetrics.forDensity(config.interfaceDensity).visibleRows
    val rows = config.surfaceConfig.commandRunnerVisibleRows
      .map(AppConfig.clampCommandRunnerVisibleRows)
      .getOrElse {
        val budget = math.min(math.floor(maxHeight * CommandSurfaceViewportShare).toInt, roomOnPreferredSide)
        (minimumRows to AppConfig.MaxCommandRunnerVisibleRows)
          .takeWhile(commandSurfaceBudget(state, _) <= budget)
          .lastOption
          .getOrElse(minimumRows)
      }
    wholeRowsWithin(state, commandSurfaceBudget(state, rows))

  /** The shortest a command surface goes when it has to share the room below the caret with other surfaces. */
  private[layout] def commandSurfaceMinimumHeight(state: AppState): Int =
    wholeRowsWithin(
      state,
      commandSurfaceBudget(
        state,
        InterfaceDensityMetrics.forDensity(state.persisted.config.interfaceDensity).visibleRows
      )
    )

  /** The height `rows` of the density's own target height take: what `command_runner.visible_rows` and the density
    * minimum have always meant, whatever height the open content's rows turn out to be.
    */
  private def commandSurfaceBudget(state: AppState, rows: Int): Int =
    val config = state.persisted.config
    SurfaceFrameLayout.frameHeightForItemRows(
      rows,
      hasHeader = true,
      hasFooter = true,
      borderCells = SurfaceFrameLayout.CommandSurfaceBorderCells,
      itemGapRows = config.effectiveCommandRunnerItemGapRows,
      itemTargetRows = SurfaceFrameLayout.minimumTargetRows(config.interfaceDensity),
      headerGap = SurfaceFrameLayout.headerGapFor(state.runtime.capabilities.isCellGrid)
    )

  /** The tallest frame within `budget` that holds whole rows of the open content, key hints included, so no spare rows
    * sit above the key hints. Its height changes only when the rows switch between one and two lines.
    */
  private def wholeRowsWithin(state: AppState, budget: Int): Int =
    @tailrec def fitted(rows: Int): Int =
      if rows < AppConfig.MaxCommandRunnerVisibleRows && commandSurfaceFrameHeight(state, rows + 1) <= budget then
        fitted(rows + 1)
      else rows
    commandSurfaceFrameHeight(state, fitted(1))

  private[layout] def commandSurfaceFrameHeight(state: AppState, rows: Int): Int =
    val config  = state.persisted.config
    val content = state.commandRunnerSurface.map(_.content)
    SurfaceFrameLayout.frameHeightForItemRows(
      rows,
      hasHeader = true,
      hasFooter = true,
      borderCells = SurfaceFrameLayout.CommandSurfaceBorderCells,
      itemGapRows = config.effectiveCommandRunnerItemGapRows,
      itemTargetRows = content.fold(SurfaceFrameLayout.minimumTargetRows(config.interfaceDensity))(
        SurfaceFrameLayout.itemTargetRowsFor(_, state)
      ),
      hasKeyHint = content.nonEmpty && config.surfaceConfig.commandRunnerShowKeyHints,
      headerGap = SurfaceFrameLayout.headerGapFor(state.runtime.capabilities.isCellGrid)
    )

  private def surfaceAnchor(surface: UiSurface): Option[CursorPosition] =
    surface.presentation match
      case SurfacePresentation.Floating(anchor, _) => anchor
      case _                                       => None

  private def floatingAnchor(
    surface: UiSurface,
    state: AppState,
    activeBuffer: Buffer
  ): Option[CursorPosition] =
    surface.content match
      case SurfaceContent.ContextualToolbar(_) =>
        activeBuffer.primarySelection.map(_.start).orElse(state.activeCursorPosition).orElse(surfaceAnchor(surface))
      case SurfaceContent.CommandPalette(_) =>
        state.activeCursorPosition.orElse(surfaceAnchor(surface))
      case _ =>
        surfaceAnchor(surface).orElse(state.activeCursorPosition)

  /** A panel's slot in a frozen cursor-peek stack: an id plus preferred size. Ordered-list-with-insertion shape
    * (`List[FrozenPeekSlot]`, not a single surface) so [[resolveFrozenCursorPeekStack]] is already the general
    * multi-panel case even though the cursor-peek prototype only ever passes one slot today.
    */
  final case class FrozenPeekSlot(id: SurfaceId, preferredWidth: Int, preferredHeight: Int)

  final case class FrozenPeekPlacement(id: SurfaceId, rect: LayoutRect)

  /** Resolves a frozen-anchor cursor-peek stack, box-layout style: each slot in `slots` is stacked in order starting
    * from `anchorScreenPosition`, on the side `placement` prefers, falling back to the other side and then clamping
    * within `contentRect` when neither side has room -- the same height-budget clamp
    * `OverlayStackLayout.stackBelowCursorSurfaces` already uses for its own (live) stack, reused rather than inventing
    * a second overflow mechanism. A slot with no height budget left is dropped from the result entirely rather than
    * rendered at zero height.
    *
    * Deliberately distinct from [[floatingAnchor]]/[[calculateFloatingSurfaceRect]]: `anchorScreenPosition` is supplied
    * once by the caller (captured from the cursor's *line* at summon time) rather than derived here from `AppState`/the
    * active buffer, so this function never re-reads live cursor state -- callers that want the cursor-peek prototype's
    * "frozen for the whole session, even across a reformat" behaviour resolve the anchor once and hold onto the result;
    * callers of the existing floating surfaces keep re-deriving it every layout pass, unchanged.
    */
  def resolveFrozenCursorPeekStack(
    slots: List[FrozenPeekSlot],
    anchorScreenPosition: ScreenPosition,
    contentRect: LayoutRect,
    placement: SurfacePlacement,
    gapRows: Int
  ): List[FrozenPeekPlacement] =
    if slots.isEmpty then Nil
    else
      val totalHeight     = slots.map(_.preferredHeight).sum + (gapRows * (slots.length - 1).max(0))
      val preferredBelowY = anchorScreenPosition.y + 1 + gapRows
      val preferredAboveY = anchorScreenPosition.y - gapRows - totalHeight
      val fitsBelow       = preferredBelowY + totalHeight <= contentRect.bottom
      val fitsAbove       = preferredAboveY >= contentRect.y

      def clamped: Int =
        math.max(
          contentRect.y,
          math.min(preferredBelowY, contentRect.bottom - math.min(totalHeight, contentRect.height))
        )

      val stackY = placement match
        case SurfacePlacement.BelowCursor =>
          if fitsBelow then preferredBelowY else if fitsAbove then preferredAboveY else clamped
        case SurfacePlacement.AboveCursor =>
          if fitsAbove then preferredAboveY else if fitsBelow then preferredBelowY else clamped
        case SurfacePlacement.Corner(_) | SurfacePlacement.Strip | SurfacePlacement.TopEdge |
            SurfacePlacement.Pinned(_, _) | SurfacePlacement.UnderTitle(_) | SurfacePlacement.AtPointer(_, _) |
            SurfacePlacement.BesideRow(_) =>
          // Never actually reached: `resolveFrozenCursorPeekStack` is only ever called with the cursor-peek
          // prototype's own AboveCursor/BelowCursor placement (`surfaceConfig.commandRunnerCursorPeekPlacement`).
          // Kept exhaustive, with the same fallback as BelowCursor, rather than partial.
          if fitsBelow then preferredBelowY else if fitsAbove then preferredAboveY else clamped

      val (_, placed) = slots.foldLeft((stackY, List.empty[FrozenPeekPlacement])) {
        case ((currentY, acc), slot) =>
          val heightBudget   = math.max(0, contentRect.bottom - currentY)
          val adjustedHeight = math.min(slot.preferredHeight, heightBudget)
          val adjustedY      = if adjustedHeight == 0 then contentRect.bottom else currentY
          val width          = math.min(slot.preferredWidth, contentRect.width)
          val x = math.max(
            contentRect.x,
            math.min(anchorScreenPosition.x - (width / 2), contentRect.right - width)
          )
          val rect = LayoutRect(x = x, y = adjustedY, width = width, height = adjustedHeight)
          (adjustedY + adjustedHeight + gapRows, acc :+ FrozenPeekPlacement(slot.id, rect))
      }
      placed.filter(_.rect.height > 0)
