package com.serenity.app

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.Await
import scala.concurrent.duration.Duration

import cats.syntax.all.*
import com.serenity.config.MotionLevel
import com.serenity.diagnostics.FrameTimings
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage, SurfaceId}
import com.serenity.ui.animation.{AnimationPose, PanelMove}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{FrameGeometry, PixelRect}
import com.serenity.ui.renderer.{CaretPaint, FrameOverlay, RendererCursorOverlay, SurfaceView}
import com.serenity.ui.skia.{GlFrameSettings, MovingPanel, SkiaCaretCanvases, SkiaGlPresenter}

/** Paints into a GL window (#2380). A frame is drawn on the window's render thread, straight onto the surface it is
  * shown from, so there is no surface factory in it; the scrollbar thumbs and the carets are filled over it as it is
  * shown.
  *
  * A paint returns once its frame is drawn, not once it is shown: the caches the next paint uses are then settled, and
  * a swap that waits for the display holds up the next frame's drawing rather than this call. It must not be made on
  * the render thread, which it waits for. `report` is told why a frame could not be drawn; the window keeps the one
  * before. The window can be resized while a frame is drawn, so `currentView` is asked once for each, and what it gives
  * must not change afterwards. `typingAt` is told where the caret of the focused field is, or else the document's, and
  * `caretPainted` the line of the focused document's caret each frame shows, before it is shown.
  *
  * The palette fades in and out as `animator` and `clock` move it: the page is drawn without it meanwhile, and it is
  * drawn once by itself, again only when what it holds changes.
  */
final class SdlFramePainter(
    presenter: SkiaGlPresenter,
    currentView: () => SurfaceView,
    report: String => Unit,
    timings: FrameTimings,
    typingAt: PixelRect => Unit,
    caretPainted: Option[Int] => Unit,
    animator: PanelAnimator,
    clock: PanelClock,
    systemReducesMotion: () => Boolean
) extends FramePainter:

  private val caretCanvases = new SkiaCaretCanvases
  private val painted       = new AtomicReference(Option.empty[PanelScene])

  def paintFull(
    state: AppState,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    display: RuntimeDisplayState.Snapshot,
    damage: Damage,
    caches: RenderCaches
  ): Unit =
    val now      = PanelScene(state, currentView(), display, caches)
    val before   = painted.getAndSet(Some(now))
    val surfaces = state.persisted.config.surfaceConfig
    val motion   = if surfaces.panelAnimation then surfaces.motion.level(systemReducesMotion()) else MotionLevel.Off
    val reduced  = motion == MotionLevel.Reduced
    PanelStep.of(motion != MotionLevel.Off, before, now, animator.current, damage) match
      case PanelStep.AllOnPage => paintWhole(now, cursorVisible, cursorColor, damage)
      case PanelStep.LeaveOn   => paintPage(now, cursorVisible, cursorColor, damage, Set.empty)(() => true): Unit
      case PanelStep.Leave(id) =>
        val move = PanelMove.leaving(surfaces.openingZoom, reduced)
        val leaves =
          animator.change(_.copy(move = move)) || before.exists(lift(_, id, AnimationPose.Rest, move))
        if leaves then
          animator.showCarets(Nil)
          if paintPage(now, cursorVisible, cursorColor, damage, Set.empty)(() => true) then clock.play(move)
        else paintWhole(now, cursorVisible, cursorColor, damage)
      case PanelStep.Carry(id, redraw) =>
        withoutPanel(now, id, cursorVisible, cursorColor, damage)(!redraw || redrawn(now, id))
      case PanelStep.Appear(id) =>
        val move = PanelMove.appearing(surfaces.openingZoom, reduced)
        withoutPanel(now, id, cursorVisible, cursorColor, damage) {
          val appears = (animator.change(_.copy(move = move)) && redrawn(now, id)) || lift(now, id, move.from, move)
          if appears then clock.play(move)
          appears
        }

  /** A frame with every panel in the page, the one that was lifted among them. */
  private def paintWhole(
    now: PanelScene,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    damage: Damage
  ): Unit =
    val putBack = animator.current.fold(damage) { panel =>
      if !panel.settled then clock.stop()
      (damage :: (now.palette.toList :+ panel.id).map(Damage.Surface(_))).combineAll
    }
    val _ = paintPage(now, cursorVisible, cursorColor, putBack, Set.empty) { () =>
      animator.drop()
      true
    }

  /** A frame with the panel `id` left to the animator, unless `ready` says it could not be drawn by itself. */
  private def withoutPanel(
    now: PanelScene,
    id: SurfaceId,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    damage: Damage
  )(ready: => Boolean): Unit =
    if !paintPage(now, cursorVisible, cursorColor, damage, Set(id))(() => ready) then
      paintWhole(now, cursorVisible, cursorColor, damage |+| Damage.Surface(id))

  /** Draws the page of `now` without `lifted`, then shows it once `ready`; false if that says not to. A frame that
    * could not be drawn is reported, and counts as shown: the window keeps the one before.
    */
  private def paintPage(
    now: PanelScene,
    cursorVisible: Boolean,
    cursorColor: Option[RenderColor],
    damage: Damage,
    lifted: Set[SurfaceId]
  )(ready: () => Boolean): Boolean =
    val overlay = new AtomicReference(FrameOverlay.Empty)
    val caches  = now.caches
    def drawing =
      presenter.draw(settings(now), caches.framePhases) { surface =>
        overlay.set(
          RendererCursorOverlay.renderWithOverlay(
            now.state,
            surface,
            now.view,
            caretCanvases,
            now.display.codeFont,
            now.display.textFont,
            now.display.uiFont,
            now.display.uiMetrics,
            cursorColor,
            damage,
            caches,
            lifted
          )
        )
      }
    caches.framePhases
      .awaitDrawn(Await.result(drawing, Duration.Inf))
      .fold(
        reason =>
          report(reason)
          true
        ,
        _ =>
          val shows = ready()
          if shows then
            show(now.state, overlay.get.carets, cursorVisible, caches)(presenter.showOverlay(overlay.get.thumbs, _))
          shows
      )

  /** Draws the panel `id` of `scene` by itself and starts it at `pose`; false if it could not be. */
  private def lift(scene: PanelScene, id: SurfaceId, pose: AnimationPose, move: PanelMove): Boolean =
    val panel = pictured(scene, id)
    panel.foreach(atRest => animator.lift(LiftedPanel(id, atRest, pose, move, scene.view.geometry.deviceScale.x)))
    panel.isDefined

  private def redrawn(scene: PanelScene, id: SurfaceId): Boolean =
    val panel = pictured(scene, id)
    panel.exists { atRest =>
      val changed = animator.change(_.copy(id = id, atRest = atRest))
      if !changed then presenter.release(atRest)
      changed
    }

  private def pictured(scene: PanelScene, id: SurfaceId): Option[MovingPanel] =
    val panel = scene.alone(id)
    panel.area.flatMap(area =>
      Await
        .result(presenter.pictured(settings(scene), area)(panel.paint), Duration.Inf)
        .fold(
          reason =>
            report(reason)
            None
          ,
          Some(_)
        )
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
      if presenter.drawnFrames == 0 || settledOffPage then None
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

  /** A panel that has come to rest beside the page goes back into it with the next paint, whatever that is for. */
  private def settledOffPage: Boolean =
    animator.current.exists(panel => panel.settled && !panel.leaving)

  private def show(state: AppState, carets: List[CaretPaint], cursorVisible: Boolean, caches: RenderCaches)(
    present: List[CaretPaint] => Unit
  ): Unit =
    caches.frameState.fieldCaret.orElse(carets.headOption.map(_.rect)).foreach(typingAt)
    caretPainted(FrameGeometry.focusedCaret(state).map((_, position) => position.line))
    timings.framePublished()
    val visible = if cursorVisible then carets else Nil
    val inPanel = state.focusedSurfaceId.exists(focused => animator.current.exists(_.id == focused))
    if animator.current.isDefined then animator.showCarets(if inPanel then visible else Nil)
    present(if inPanel then Nil else visible)

  private def settings(scene: PanelScene): GlFrameSettings =
    val geometry = scene.view.geometry
    GlFrameSettings(
      scene.view.metrics,
      scene.display.codeFont,
      geometry.logicalWidthPx,
      geometry.logicalHeightPx,
      geometry.deviceScale.x,
      scene.caches.surfaceText,
      scene.caches.backendCaches,
      geometry.identity,
      geometry.windowPixels,
      scene.state.persisted.theme.background
    )
