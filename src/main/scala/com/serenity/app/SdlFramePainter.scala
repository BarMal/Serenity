package com.serenity.app

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.Await
import scala.concurrent.duration.Duration

import com.serenity.diagnostics.FrameTimings
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{FrameGeometry, PixelRect}
import com.serenity.ui.renderer.{CaretPaint, FrameOverlay, RendererCursorOverlay, SurfaceView}
import com.serenity.ui.skia.{GlFrameSettings, SkiaCaretCanvases, SkiaGlPresenter}

/** Paints into a GL window (#2380). A frame is drawn on the window's render thread, straight onto the surface it is
  * shown from, so there is no surface factory in it; the scrollbar thumbs and the carets are filled over it as it is
  * shown.
  *
  * A paint returns once its frame is drawn, not once it is shown: the caches the next paint uses are then settled, and
  * a swap that waits for the display holds up the next frame's drawing rather than this call. It must not be made on
  * the render thread, which it waits for. `report` is told why a frame could not be drawn; the window keeps the one
  * before. The window can be resized while a frame is drawn, so `currentView` is asked once for each, and what it gives
  * must not change afterwards. `typingAt` is told where the caret of the focused field is, or else the document's, and
  * `caretPainted` the line of the focused document's caret each frame shows, before it is shown. `chromeAt` is told of
  * each frame drawn and the view it was drawn at, so a window drawing its own title bar moves from where it shows.
  */
final class SdlFramePainter(
    presenter: SkiaGlPresenter,
    currentView: () => SurfaceView,
    report: String => Unit,
    timings: FrameTimings,
    typingAt: PixelRect => Unit,
    caretPainted: Option[Int] => Unit,
    chromeAt: (AppState, SurfaceView) => Unit = (_, _) => ()
) extends FramePainter:

  private val caretCanvases = new SkiaCaretCanvases

  def paintFull(
    state: AppState,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    display: RuntimeDisplayState.Snapshot,
    damage: Damage,
    caches: RenderCaches
  ): Unit =
    val view    = currentView()
    val overlay = new AtomicReference(FrameOverlay.Empty)
    def drawing =
      presenter.draw(settings(view, display, caches, state.persisted.theme.background), caches.framePhases) { surface =>
        overlay.set(
          RendererCursorOverlay.renderWithOverlay(
            state,
            surface,
            view,
            caretCanvases,
            display.codeFont,
            display.textFont,
            display.uiFont,
            display.uiMetrics,
            cursorColor,
            damage,
            caches
          )
        )
      }
    caches.framePhases
      .awaitDrawn(Await.result(drawing, Duration.Inf))
      .fold(
        report,
        _ =>
          chromeAt(state, view)
          show(state, overlay.get.carets, cursorVisible, caches)(presenter.showOverlay(overlay.get.thumbs, _))
      )

  def paintCursor(
    state: AppState,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    display: RuntimeDisplayState.Snapshot,
    damage: Damage,
    caches: RenderCaches
  ): Unit =
    val over =
      if presenter.drawnFrames == 0 then None
      else
        RendererCursorOverlay.caretsOver(
          state,
          currentView(),
          caretCanvases,
          display.codeFont,
          display.textFont,
          display.uiFont,
          display.uiMetrics,
          cursorColor,
          caches
        )
    over.fold(paintFull(state, cursorVisible, cursorColor, display, damage, caches))(carets =>
      show(state, carets, cursorVisible, caches)(presenter.showCarets)
    )

  private def show(state: AppState, carets: List[CaretPaint], cursorVisible: Boolean, caches: RenderCaches)(
    present: List[CaretPaint] => Unit
  ): Unit =
    caches.frameState.fieldCaret.orElse(carets.headOption.map(_.rect)).foreach(typingAt)
    caretPainted(FrameGeometry.focusedCaret(state).map((_, position) => position.line))
    timings.framePublished()
    present(if cursorVisible then carets else Nil)

  private def settings(
    view: SurfaceView,
    display: RuntimeDisplayState.Snapshot,
    caches: RenderCaches,
    page: RenderColor
  ): GlFrameSettings =
    val geometry = view.geometry
    GlFrameSettings(
      view.metrics,
      display.codeFont,
      geometry.logicalWidthPx,
      geometry.logicalHeightPx,
      geometry.deviceScale.x,
      caches.surfaceText,
      caches.backendCaches,
      geometry.identity,
      geometry.windowPixels,
      page
    )
