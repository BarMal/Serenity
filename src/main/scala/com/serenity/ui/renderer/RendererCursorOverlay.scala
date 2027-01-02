package com.serenity.ui.renderer

import java.util.concurrent.atomic.AtomicReference

import com.serenity.config.CursorMode
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.*
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.*

/** Cursor-only redraws (blink ticks that don't need a full layout) and cursor-overlay frames (a base frame painted
  * without the caret, then the caret drawn on top so blinking never has to redraw the base). Both flavours reuse the
  * cached [[PreparedScene]] from the last full layout via [[resolveCursorRenderPlan]] when it is still valid.
  */
object RendererCursorOverlay:

  /** The render plan a cursor-only redraw needs: the cached one from the last full layout, if it is still valid for
    * these fonts/metrics/viewport, or a freshly prepared one otherwise. Shared by every cursor-only entry point (Swing
    * and surface-generic alike) so the cache is consulted exactly the same way regardless of shell.
    */
  private def resolveCursorRenderPlan(
    state0: AppState,
    authoritativeScene: UiSceneSnapshot,
    surface: RenderSurface,
    viewportSize: ViewportSize,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    caches: RenderCaches
  ): (CalculatedLayout, EditorPaneRenderPlan) =
    caches.frameState
      .preparedSceneFor(surface)
      .filter(_.matches(authoritativeScene, codeFont, textFont, uiFont, cellMetrics, uiMetrics, viewportSize))
      .map(value => value.scene.calculatedLayout -> value.renderPlan)
      .getOrElse {
        val next = RendererFramePlanner.prepareScene(
          state0,
          surface,
          viewportSize,
          authoritativeScene,
          cursorVisible,
          cursorColor,
          codeFont,
          textFont,
          uiFont,
          cellMetrics,
          uiMetrics,
          caches
        )
        caches.frameState.rememberPreparedScene(surface, next)
        next.scene.calculatedLayout -> next.renderPlan
      }

  /** Draw just the cursor glyphs for `renderPlan` into `surface` and flush. Shared tail of every cursor-only /
    * cursor-overlay entry point: the only thing that differs between them is which surface the cursor lands on and how
    * that surface's owning shell was told a fresh layout was needed.
    */
  private def paintCursorsOnly(
    state0: AppState,
    surface: RenderSurface,
    layout: CalculatedLayout,
    renderPlan: EditorPaneRenderPlan,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    caches: RenderCaches
  ): List[PixelRect] =
    val context = RenderContext(
      surface,
      layout,
      cursorVisible,
      cursorColor,
      codeFont,
      textFont,
      uiFont,
      cellMetrics,
      uiMetrics,
      caches
    )
    val cursorRects = fieldCaretOf(state0, caches).fold(
      RendererPaneContent.renderEditorCursors(state0, context, renderPlan)
    )(caret => if cursorVisible then paintFieldCaret(state0, context, caret) else Nil)
    presentHardwareCursor(surface, cursorVisible, cursorRects, cellMetrics, state0.persisted.config.cursorMode)
    surface.flush()
    cursorRects

  /** The focused field's caret. It takes the place of the document's, as that is where typing goes. */
  private def fieldCaretOf(state: AppState, caches: RenderCaches): Option[PixelRect] =
    state.focusedSurfaceId.flatMap(_ => caches.frameState.fieldCaret)

  private def paintFieldCaret(state: AppState, context: RenderContext, caret: PixelRect): List[PixelRect] =
    val color = RendererCursorGlyphs.cursorColorFor(
      state.persisted.config,
      state.persisted.theme,
      context,
      isPrimaryCursor = true
    )
    context.surface.pixels.fillCaret(caret.xPx, caret.yPx, caret.widthPx, caret.heightPx, color, CaretStyle.Plain)
    List(caret)

  /** #1170: on a surface that can delegate the caret to a real hardware/terminal cursor, position and style it from the
    * primary caret's rect instead of leaving it to be painted as surface content. A surface with no hardware cursor to
    * delegate to is entirely unaffected: this is a no-op there.
    */
  private def presentHardwareCursor(
    surface: RenderSurface,
    cursorVisible: Boolean,
    cursorRects: List[PixelRect],
    cellMetrics: CellMetrics,
    cursorMode: CursorMode
  ): Unit =
    surface.hardwareCursor.foreach { hardwareCursor =>
      cursorRects.headOption match
        case Some(rect) if cursorVisible =>
          hardwareCursor.present(
            cellMetrics.toCol(rect.xPx),
            cellMetrics.toRow(rect.yPx),
            HardwareCursorStyle.forMode(cursorMode)
          )
        case _ =>
          hardwareCursor.hide()
    }

  /** Surface-generic form of [[renderCursorOnly]]: redraws just the cursor glyphs into `surface`, reusing the cached
    * render plan from the last full layout when it is still valid. `false` only for a start-page-only state, which has
    * no cursor to draw.
    */
  def renderCursorOnly(
    state: AppState,
    cursorVisible: Boolean,
    surface: RenderSurface,
    viewportSize: ViewportSize,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    cursorColor: Option[RenderColor],
    caches: RenderCaches
  ): Boolean =
    // #1105/#1215: a surface that measures no text (a terminal) has no real font rendering to measure
    // against at all -- its own declared cellMetrics must reach this scene's cell-based layout, and must force it,
    // rather than being silently discarded by the font's own measured-vs-cell auto-detection. A surface that does
    // report one (every GUI canvas, and any other surface-generic caller with real font rendering) keeps this scene's
    // long-standing auto-detected behaviour untouched.
    val cellMetricsOverride = Option.when(!surface.text.measuresText)(cellMetrics)
    RendererEntryPoints.withSceneIfNeeded(
      state,
      caches.authoritativeScene
        .forState(state, viewportSize, codeFont, textFont, cellMetrics = cellMetricsOverride)
    )(_ => false) { authoritativeScene =>
      val (layout, renderPlan) = resolveCursorRenderPlan(
        state,
        authoritativeScene,
        surface,
        viewportSize,
        cursorVisible,
        cursorColor,
        codeFont,
        textFont,
        uiFont,
        cellMetrics,
        uiMetrics,
        caches
      )
      val _ = paintCursorsOnly(
        state,
        surface,
        layout,
        renderPlan,
        cursorVisible,
        cursorColor,
        codeFont,
        textFont,
        uiFont,
        cellMetrics,
        uiMetrics,
        caches
      )
      true
    }

  def renderCursorOnly(
    state: AppState,
    cursorVisible: Boolean,
    target: RenderTarget,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    uiMetrics: CellMetrics,
    cursorColor: Option[RenderColor],
    caches: RenderCaches = RenderCaches.create()
  ): Boolean =
    val frame        = SurfaceView.sizedOnce(target)
    val viewportSize = frame.viewportSize
    // A GUI surface (Swing, AWT fonts) always measures text -- no cellMetrics override needed, see the render() entry
    // point in RendererEntryPoints.
    RendererEntryPoints.withSceneIfNeeded(
      state,
      caches.authoritativeScene.forState(state, viewportSize, codeFont, textFont)
    )(_ => false) { authoritativeScene =>
      // A GUI surface measures text, as above.
      target.onFrameGeometry(FrameGeometry.of(state, authoritativeScene, frame.metrics, measuresText = true))
      // No base content is redrawn by this call, so the base frame contributes nothing to the repaint bound --
      // only the cursor's own old and new pixel rects can have changed on screen.
      target.onCursorOverlayReady(Some(Nil))(
        caretsOnly(
          state,
          authoritativeScene,
          cursorVisible,
          frame,
          target.caretCanvases,
          codeFont,
          textFont,
          uiFont,
          uiMetrics,
          cursorColor,
          caches
        )
      )
    }

  /** Surface-generic form of [[renderWithCursorOverlay]]: renders a base frame with the cursor left out, then draws the
    * cursor directly on top of the same surface and flushes again. Unlike the Swing form, whose window fills the carets
    * over the presented frame so blinking never has to redraw the base, this issues two flushes -- fine for any
    * `RenderSurface`, and inexpensive on a damage-diffed one, where the second flush only ever touches the handful of
    * cells the cursor occupies. The scrollbar thumbs are filled in beneath the cursor only on a surface that keeps
    * nothing between frames: one that keeps its pixels is presented by a window, which fills them over it.
    */
  def renderWithCursorOverlay(
    state: AppState,
    surface: RenderSurface,
    viewportSize: ViewportSize,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    cursorColor: Option[RenderColor],
    caches: RenderCaches
  ): Boolean =
    renderWithCursorOverlay(
      state,
      surface,
      viewportSize,
      codeFont,
      textFont,
      uiFont,
      cellMetrics,
      uiMetrics,
      cursorColor,
      Damage.Everything,
      caches
    )

  def renderWithCursorOverlay(
    state: AppState,
    surface: RenderSurface,
    viewportSize: ViewportSize,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    cellMetrics: CellMetrics,
    uiMetrics: CellMetrics,
    cursorColor: Option[RenderColor],
    damage: Damage,
    caches: RenderCaches
  ): Boolean =
    val repaintRegion = new AtomicReference[Option[List[PixelRect]]](None)
    val output        = Some(FrameOutput(ScreenIdentity(surface), repaintRegion))
    // #1105/#1215: see the surface-generic renderCursorOnly above for why this is scoped to a surface with no real
    // measured text.
    val cellMetricsOverride = Option.when(!surface.text.measuresText)(cellMetrics)
    RendererEntryPoints.withSceneIfNeeded(
      state,
      caches.authoritativeScene
        .forState(state, viewportSize, codeFont, textFont, cellMetrics = cellMetricsOverride)
    ) { page =>
      RendererEntryPoints.renderStartPageFrame(
        state,
        page,
        surface,
        viewportSize,
        uiFont,
        cellMetrics,
        uiMetrics,
        output,
        caches
      )
      true
    } { scene =>
      RendererFramePlanner
        .renderFrame(
          state,
          cursorVisible = false,
          surface,
          viewportSize,
          scene,
          codeFont,
          textFont,
          uiFont,
          cellMetrics,
          uiMetrics,
          cursorColor = None,
          output,
          damage,
          caches = caches
        )
        .fold(false) { renderPlan =>
          if surface.persistentContentKey.isEmpty then fillThumbs(surface, renderPlan.thumbs)
          val _ = paintCursorsOnly(
            state,
            surface,
            scene.calculatedLayout,
            renderPlan,
            true,
            cursorColor,
            codeFont,
            textFont,
            uiFont,
            cellMetrics,
            uiMetrics,
            caches = caches
          )
          true
        }
    }

  /** Render a base frame and its cursor overlay without recalculating the editor layout. */
  def renderWithCursorOverlay(
    state: AppState,
    target: RenderTarget,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    uiMetrics: CellMetrics,
    cursorColor: Option[RenderColor],
    damage: Damage = Damage.Everything,
    caches: RenderCaches = RenderCaches.create(),
    surfaces: FrameSurfaceFactory
  ): Boolean =
    val frame        = SurfaceView.sizedOnce(target)
    val viewportSize = frame.viewportSize
    // The window fills the carets over the presented frame, so this base frame is repainted whole every time; the
    // record is still kept up to date so the next frame knows what the screen is showing.
    val repaintRegion = new AtomicReference[Option[List[PixelRect]]](None)
    val output        = Some(FrameOutput(frame.geometry.identity, repaintRegion))
    // The pooled acquirer is what lets this frame reuse the pixels of the last frame drawn into the same image; the
    // carets are filled over it separately, so the base frame here is pure pane content and chrome.
    val surface = surfaces.create(
      FrameSurfaceRequest(
        frame.metrics,
        codeFont,
        frame.geometry,
        target.presentationSite,
        target.onBaseImageReady,
        target.acquireBaseImage,
        caches.surfaceText,
        caches.backendCaches,
        () => repaintRegion.get(),
        attachLayer = target.attachLayerPresenter
      )
    )
    // A GUI surface (Swing, AWT fonts) always measures text -- no cellMetrics override needed, see the render() entry
    // point in RendererEntryPoints.
    RendererEntryPoints.withSceneIfNeeded(
      state,
      caches.framePhases.layout(caches.authoritativeScene.forState(state, viewportSize, codeFont, textFont))
    ) { page =>
      RendererEntryPoints.renderStartPageFrame(
        state,
        page,
        surface,
        viewportSize,
        uiFont,
        frame.metrics,
        uiMetrics,
        output,
        caches
      )
      // The base frame published above went through onBaseImageReady, which does not repaint the canvas by
      // itself -- only onCursorOverlayReady does. The editor branch below reaches it naturally via its cursor
      // composite step; the startup page has no cursor to draw, but still needs this call to actually get painted.
      // A start page also has no persisted content to reason about, so this always forces a full repaint.
      target.onFieldCaret(caches.frameState.fieldCaret)
      target.onThumbs(Nil)
      target.onCursorOverlayReady(None)(Nil)
    } { scene =>
      caches.framePhases
        .draw(
          RendererFramePlanner
            .renderFrame(
              state,
              cursorVisible = false,
              surface,
              viewportSize,
              scene,
              codeFont,
              textFont,
              uiFont,
              frame.metrics,
              uiMetrics,
              cursorColor = None,
              output,
              damage,
              caches
            )
        )
        // No plan means the start page was drawn under a blocking prompt: no caret and nothing to reuse, but the
        // window must still repaint it, or the frame stays unseen until something else does.
        .fold {
          target.onThumbs(Nil)
          target.onCursorOverlayReady(None)(Nil)
        } { renderPlan =>
          target.onFrameGeometry(FrameGeometry.of(state, scene, frame.metrics, surface.text.measuresText))
          target.onFieldCaret(caches.frameState.fieldCaret)
          target.onThumbs(renderPlan.thumbs)
          target.onCursorOverlayReady(repaintRegion.get()) {
            val cursorSurface =
              CaretRecordingSurface.forGeometry(target.caretCanvases, frame.metrics, codeFont, frame.geometry)
            val _ = paintCursorsOnly(
              state,
              cursorSurface,
              scene.calculatedLayout,
              renderPlan,
              true,
              cursorColor,
              codeFont,
              textFont,
              uiFont,
              frame.metrics,
              uiMetrics,
              caches
            )
            caretPaints(cursorSurface)
          }
        }
    }

  /** Draws a frame onto `surface` with no thumbs or carets in it, and gives those to fill over it: what a window that
    * fills its own needs of a frame, without a [[RenderTarget]]. A start page has none. `lifted` panels are left out,
    * as [[RendererFramePlanner.renderFrame]] has it.
    */
  def renderWithOverlay(
    state: AppState,
    surface: RenderSurface,
    view: SurfaceView,
    canvases: CaretCanvases,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    uiMetrics: CellMetrics,
    cursorColor: Option[RenderColor],
    damage: Damage,
    caches: RenderCaches,
    lifted: Set[SurfaceId] = Set.empty
  ): FrameOverlay =
    val viewportSize  = view.viewportSize
    val repaintRegion = new AtomicReference[Option[List[PixelRect]]](None)
    val output        = Some(FrameOutput(view.geometry.identity, repaintRegion))
    RendererEntryPoints.withSceneIfNeeded(
      state,
      caches.framePhases.layout(caches.authoritativeScene.forState(state, viewportSize, codeFont, textFont))
    ) { page =>
      RendererEntryPoints
        .renderStartPageFrame(state, page, surface, viewportSize, uiFont, view.metrics, uiMetrics, output, caches)
      FrameOverlay.Empty
    } { scene =>
      caches.framePhases
        .draw(
          RendererFramePlanner.renderFrame(
            state,
            cursorVisible = false,
            surface,
            viewportSize,
            scene,
            codeFont,
            textFont,
            uiFont,
            view.metrics,
            uiMetrics,
            cursorColor = None,
            output,
            damage,
            caches = caches,
            lifted = lifted
          )
        )
        .fold(FrameOverlay.Empty) { renderPlan =>
          val carets = CaretRecordingSurface.forGeometry(canvases, view.metrics, codeFont, view.geometry)
          val _ = paintCursorsOnly(
            state,
            carets,
            scene.calculatedLayout,
            renderPlan,
            true,
            cursorColor,
            codeFont,
            textFont,
            uiFont,
            view.metrics,
            uiMetrics,
            caches
          )
          FrameOverlay(renderPlan.thumbs, caretPaints(carets))
        }
    }

  /** The carets of `state` over the frame already drawn for it, or `None` for a start page, which has no such frame. */
  def caretsOver(
    state: AppState,
    view: SurfaceView,
    canvases: CaretCanvases,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    uiMetrics: CellMetrics,
    cursorColor: Option[RenderColor],
    caches: RenderCaches
  ): Option[List[CaretPaint]] =
    val viewportSize = view.viewportSize
    RendererEntryPoints.withSceneIfNeeded(
      state,
      caches.authoritativeScene.forState(state, viewportSize, codeFont, textFont)
    )(_ => Option.empty[List[CaretPaint]]) { scene =>
      Some(
        caretsOnly(state, scene, true, view, canvases, codeFont, textFont, uiFont, uiMetrics, cursorColor, caches)
      )
    }

  private def caretsOnly(
    state: AppState,
    scene: UiSceneSnapshot,
    cursorVisible: Boolean,
    view: SurfaceView,
    canvases: CaretCanvases,
    codeFont: FontSpec,
    textFont: FontSpec,
    uiFont: FontSpec,
    uiMetrics: CellMetrics,
    cursorColor: Option[RenderColor],
    caches: RenderCaches
  ): List[CaretPaint] =
    val surface = CaretRecordingSurface.forGeometry(canvases, view.metrics, codeFont, view.geometry)
    val (layout, renderPlan) = resolveCursorRenderPlan(
      state,
      scene,
      surface,
      view.viewportSize,
      cursorVisible,
      cursorColor,
      codeFont,
      textFont,
      uiFont,
      view.metrics,
      uiMetrics,
      caches
    )
    val _ = paintCursorsOnly(
      state,
      surface,
      layout,
      renderPlan,
      cursorVisible,
      cursorColor,
      codeFont,
      textFont,
      uiFont,
      view.metrics,
      uiMetrics,
      caches
    )
    caretPaints(surface)

  /** A surface no window presents keeps nothing from frame to frame, so its thumbs can be filled into it. */
  private def fillThumbs(surface: RenderSurface, thumbs: List[ThumbPaint]): Unit =
    thumbs.foreach(thumb =>
      surface.pixels.fillPixelRect(thumb.rect.xPx, thumb.rect.yPx, thumb.rect.widthPx, thumb.rect.heightPx, thumb.color)
    )

  private def caretPaints(surface: CaretRecordingSurface): List[CaretPaint] =
    surface.recordedFills.map(fill => CaretPaint.styled(fill.rect, fill.color, fill.style))
