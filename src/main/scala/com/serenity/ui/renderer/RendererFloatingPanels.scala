package com.serenity.ui.renderer

import com.serenity.config.MarkdownViewMode
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.theme.{Theme, ThemeColor}

/** Paints every surface that floats above or is pinned within the editor workspace: cursor-anchored overlays
  * (completion popups, hovers, ...), the modal backdrop + modal surface, and pinned/expanded panels (outline, markdown
  * split-preview). Whether a panel is repainted or left as the frame's pixels hold it is decided by
  * [[RendererFramePlanner]] from frame-wide damage this object never sees, and passed in as [[FramePanels.kept]].
  *
  * [[renderModalLayer]] and [[pinnedAndExpandedSurfaces]] are public for the reverse direction: the frame planner
  * schedules the modal layer in its own z-ordered layer stack, and drops the records of panels no longer on screen
  * against the set of panels actually on screen, both of which are facts only this object can state.
  */
object RendererFloatingPanels:

  /** The window's size in cells, which decides which corners of a flush docked panel touch its edge. */
  private def windowOf(state: AppState, context: RenderContext): ViewportSize = context.windowSize(state)

  def renderFloatingPanels(
    state: AppState,
    context: RenderContext,
    scene: UiSceneSnapshot
  ): Unit =
    renderFloatingPanels(state, context, FramePanels.of(state, context, scene))

  /** Paints the floating panel `id` and nothing else: what a frame that has it `lifted` leaves out. */
  def renderLifted(id: SurfaceId, state: AppState, context: RenderContext, scene: UiSceneSnapshot): Unit =
    context.surface.text.setFont(context.uiFont)
    FramePanels
      .of(state, context, scene)
      .floating
      .filter(_.surfaceId.contains(id))
      .foreach(paintFloating(state, context, _))

  private[renderer] def renderFloatingPanels(
    state: AppState,
    context: RenderContext,
    panels: FramePanels
  ): Unit =
    context.surface.text.setFont(context.uiFont)
    val overlays = panels.overlays

    def paintOverlay(overlay: TextOverlayView): Unit =
      overlay.surfaceId.flatMap(panels.sites.get) match
        case Some(site) =>
          PanelPainting.paint(context, site, panels.kept.contains(site.id))(
            paintFloating(state, _, overlay, panels.keptEdges.get(site.id))
          )
        case None => paintFloating(state, context, overlay)

    panels.floating.foreach(paintOverlay)

    // What each panel painted, which need not be whole cells: held against the cells a panel was placed in, every such
    // panel would seem to have moved. Recorded *after* this frame's panels are painted, so `dirtyRowsFor`'s read of this
    // same state (via `planFrame`, which always runs before this method for a given frame) still sees last frame's rects
    // while planning this one -- see `RendererFrameState.previousFloatingSurfaceRects`' doc comment.
    val currentFloatingRects: Map[SurfaceId, PixelRect] =
      (overlays.aboveCursorStack ++ panels.belowCursorOverlays ++ overlays.cornerStack ++ overlays.modal).flatMap {
        overlay =>
          overlay.surfaceId.map { id =>
            id -> panels.sites.get(id).fold(floatingPanelPixelRect(overlay.rect, context.cellMetrics))(_.painted)
          }
      }.toMap
    context.caches.frameState.rememberFloatingSurfaceRects(context.surface, currentFloatingRects)

  private def paintFloating(
    state: AppState,
    context: RenderContext,
    overlay: TextOverlayView,
    keptEdges: Option[KeptEdges] = None
  ): Unit =
    TextOverlayRenderer.render(
      context.surface,
      overlay,
      state.persisted.theme,
      state.persisted.config,
      context.cursorVisible,
      context.uiFont,
      context.cellMetrics,
      context.caches.measuredAdvances,
      windowOf(state, context),
      keptEdges
    )
    overlay.surfaceId.flatMap(state.surfaceById).map(_.content).foreach {
      case SurfaceContent.VersionPreview(_, version, firstLine) =>
        renderVersionPreview(version, firstLine, overlay.resolvedContentRect, state, context)
      case _ => ()
    }

  /** `rect` (in cell/row units, as every [[LayoutRect]] floating panels are placed with is) converted to the pixel
    * rectangle it occupies on screen, using the same `cellMetrics`-based conversion `paneRowRects` uses for pane
    * content rows -- the two need to agree for [[PanelCover]]'s intersection test to mean anything.
    */
  private def floatingPanelPixelRect(rect: LayoutRect, cellMetrics: CellMetrics): PixelRect =
    val leftPx = cellMetrics.toPixelX(rect.x)
    val topPx  = cellMetrics.toPixelY(rect.y)
    PixelRect(leftPx, topPx, cellMetrics.toPixelX(rect.right) - leftPx, cellMetrics.toPixelY(rect.bottom) - topPx)

  private val ModalBackdropEffect = LayerEffect(0.4f)

  def renderModalLayer(state: AppState, context: RenderContext, scene: UiSceneSnapshot): Unit =
    renderModalLayer(state, context, scene, FramePanels.of(state, context, scene))

  /** `kept` is what the frame holds from the one before, which dimmed it: dimmed again, it would be darker with every
    * key typed into the dialog.
    */
  private[renderer] def renderModalLayer(
    state: AppState,
    context: RenderContext,
    scene: UiSceneSnapshot,
    panels: FramePanels,
    kept: List[PixelRect] = Nil
  ): Unit =
    scene.modalBackdrop.foreach { backdrop =>
      PreservedPixels.keepingOff(context.surface, kept) {
        LayerCompositor.withEffect(context.surface)(ModalBackdropEffect) {
          context.surface.setBackgroundColor(state.persisted.theme.margin)
          context.surface.fillRect(
            backdrop.frameRect.x,
            backdrop.frameRect.y,
            backdrop.frameRect.width,
            backdrop.frameRect.height,
            ' '
          )
        }
      }
    }
    panels.overlays.modal.foreach { overlay =>
      TextOverlayRenderer.render(
        context.surface,
        overlay,
        state.persisted.theme,
        state.persisted.config,
        context.cursorVisible,
        context.uiFont,
        context.cellMetrics,
        context.caches.measuredAdvances,
        windowOf(state, context)
      )
    }

  def renderPinnedPanels(
    state: AppState,
    context: RenderContext,
    scene: UiSceneSnapshot
  ): Unit =
    renderPinnedPanels(state, context, scene, FramePanels.of(state, context, scene))

  private[renderer] def renderPinnedPanels(
    state: AppState,
    context: RenderContext,
    scene: UiSceneSnapshot,
    panels: FramePanels
  ): Unit =
    context.surface.text.setFont(context.uiFont)
    val surfaceNodes = scene.workspace.collect {
      case node @ SceneNode(SceneNodeId.Surface(surfaceId), _, _, _, _, _) => surfaceId -> node
    }.toMap
    pinnedAndExpandedSurfaces(state).foreach { surface =>
      surfaceNodes.get(surface.id).foreach { node =>
        val rect = node.frameRect
        def paintContent(layerContext: RenderContext): Unit =
          surface.content match
            case SurfaceContent.MarkdownPreview(bufferId, title) =>
              renderMarkdownPreviewPanel(bufferId, title, rect, node.contentRect, state, scene, layerContext)
            case _ =>
              PinnedPanelRenderer.render(
                layerContext.surface,
                PinnedPanelViewModel
                  .resolve(surface, rect, state, layerContext.caches.markdownPreviewCache)
                  .copy(contentRect = Some(node.contentRect)),
                state.persisted.theme,
                state.persisted.config,
                layerContext.cellMetrics,
                windowOf(state, layerContext),
                Some(PinnedPanelRenderer.PanelTextMeasure(layerContext.uiFont, layerContext.caches.measuredAdvances))
              )

        panels.sites.get(surface.id) match
          case Some(site) =>
            PanelPainting.paint(context, site, panels.kept.contains(site.id))(paintContent)
          case None => paintContent(context)
      }
    }

  /** Every docked panel, expanded or not -- `state.pinnedSurfaces` (issue #817) already includes the currently expanded
    * one (expansion is a `Layout.maximizedWorkspaceNodeId` overlay on an otherwise still-docked surface, not a separate
    * presentation), and the renderer paints both cases identically (an expanded panel is a pinned panel temporarily
    * grown to fill more of the workspace; both read their geometry from the same scene node and the same
    * [[PinnedPanelRenderer]]).
    */
  def pinnedAndExpandedSurfaces(state: AppState): List[UiSurface] =
    state.pinnedSurfaces

  /** The panel shows the buffer's text on the editor's own pipeline: the same layout, glyph runs and Markdown restyling
    * as an editor pane, in read mode so every marker is hidden, scrolled to the editor's top line, and without a caret,
    * selection or word-wrap setting of its own.
    */
  private def renderMarkdownPreviewPanel(
    bufferId: BufferId,
    title: String,
    rect: LayoutRect,
    contentRect: LayoutRect,
    state: AppState,
    scene: UiSceneSnapshot,
    context: RenderContext
  ): Unit =
    val shell = TextPanelView(rect = rect, contentRect = Some(contentRect), title = s"Preview: $title", rows = Nil)
    PinnedPanelRenderer.render(
      context.surface,
      shell,
      documentGround(state.persisted.theme),
      state.persisted.config,
      context.cellMetrics,
      windowOf(state, context),
      Some(PinnedPanelRenderer.PanelTextMeasure(context.uiFont, context.caches.measuredAdvances))
    )

    state.persisted.buffers.get(bufferId).foreach { buffer =>
      val textRect = markdownPreviewTextRect(
        rect,
        contentRect,
        context.surface.viewportWidth,
        onCells = !context.surface.text.measuresText
      )
      val previewState = readingState(state)
      val lineStart =
        buffer.clearSelections.copy(viewport = MarkdownPreviewScroll.previewViewport(buffer.viewport))
      val lineStartSnapshot = RendererPaneSetup.snapshotForBuffer(lineStart, textRect, previewState, context)
      val (previewBuffer, previewSnapshot) = followEditorWithinLine(buffer, lineStart, lineStartSnapshot)(
        scene,
        state,
        textRect,
        previewState,
        context
      )
      RendererPaneContent.renderReadOnlyText(previewBuffer, textRect, previewState, context, previewSnapshot)
    }

  /** A kept version of a document (#1208), set as the document is -- the editor's own layout and glyph runs, in read
    * mode with no caret or selection -- from `firstLine`, inside the preview's frame.
    */
  private def renderVersionPreview(
    version: Buffer,
    firstLine: Int,
    textRect: LayoutRect,
    state: AppState,
    context: RenderContext
  ): Unit =
    val previewState = readingState(state)
    val placed = version.clearSelections.copy(viewport =
      version.viewport.copy(topLine = firstLine, topVisualLine = 0, leftColumn = 0)
    )
    val snapshot = RendererPaneSetup.snapshotForBuffer(placed, textRect, previewState, context)
    RendererPaneContent.renderReadOnlyText(placed, textRect, previewState, context, snapshot)

  /** The preview shows a document, so its frame is filled as one: rows on the panel's colour would each read as a box.
    */
  private def documentGround(theme: Theme): Theme =
    theme.copy(panel = ThemeColor(theme.foreground, theme.background))

  /** Moves the preview from the start of the editor's top line to the same fraction of that line, so it scrolls with
    * the editor row by row instead of jumping a wrapped paragraph at a time.
    */
  private def followEditorWithinLine(editorBuffer: Buffer, lineStart: Buffer, lineStartSnapshot: TextLayoutSnapshot)(
    scene: UiSceneSnapshot,
    state: AppState,
    textRect: LayoutRect,
    previewState: AppState,
    context: RenderContext
  ): (Buffer, TextLayoutSnapshot) =
    val editorViewport = editorBuffer.viewport
    val row = for
      paneId   <- editorPaneShowing(state, editorBuffer.id)
      snapshot <- scene.textSnapshot(paneId)
      previewRows = MarkdownPreviewScroll.leadingRows(lineStartSnapshot, editorViewport.topLine)
      target = MarkdownPreviewScroll.previewRow(
        editorViewport.topVisualLine,
        MarkdownPreviewScroll.editorRows(editorViewport, snapshot),
        previewRows
      )
      if target > 0
    yield target
    row.fold((lineStart, lineStartSnapshot)) { target =>
      val scrolled = lineStart.copy(viewport = lineStart.viewport.copy(topVisualLine = target))
      (scrolled, RendererPaneSetup.snapshotForBuffer(scrolled, textRect, previewState, context))
    }

  private def editorPaneShowing(state: AppState, bufferId: BufferId): Option[PaneId] =
    val panes = state.persisted.layout.editorPanes
    state.persisted.layout.activeEditorPaneId
      .filter(id => panes.get(id).exists(_.bufferId.contains(bufferId)))
      .orElse(panes.collectFirst { case (id, pane) if pane.bufferId.contains(bufferId) => id })

  private def readingState(state: AppState): AppState =
    val config = state.persisted.config
    state.copy(persisted =
      state.persisted.copy(config =
        config
          .withMarkdownViewMode(MarkdownViewMode.Read)
          .withSurfaceConfig(
            config.surfaceConfig
              .copy(wordWrapEnabled = true, columnModeEnabled = false, focusedTextBodyEnabled = false)
          )
      )
    )

  /** Where the preview sets its text: out to the panel's own edge where it meets the window's, except on a cell grid,
    * where the frame's border takes those edge cells.
    */
  private[renderer] def markdownPreviewTextRect(
    rect: LayoutRect,
    contentRect: LayoutRect,
    viewportWidth: Int,
    onCells: Boolean
  ): LayoutRect =
    val x =
      if rect.x <= 0 && !onCells then rect.x
      else contentRect.x
    val right =
      if rect.right >= viewportWidth && !onCells then rect.right
      else contentRect.right

    LayoutRect(
      x = x,
      y = contentRect.y,
      width = math.max(1, right - x),
      height = math.max(1, contentRect.height)
    )
