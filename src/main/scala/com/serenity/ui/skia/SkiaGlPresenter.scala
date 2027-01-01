package com.serenity.ui.skia

import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}

import scala.concurrent.{Future, Promise}
import scala.util.Try

import cats.effect.{IO, Resource}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.renderer.{RenderSurface, ThumbPaint}
import com.serenity.ui.sdl.{Sdl, SdlError, SdlGlWindow}
import org.jetbrains.skia.{BlendMode, IRect, Image, Paint, Rect, SamplingMode}

/** A caret to fill over a presented frame, in logical pixels. */
final case class GlCaret(xPx: Int, yPx: Int, widthPx: Int, heightPx: Int, color: RenderColor)

/** A panel in motion: its picture, where it is in device pixels and how opaque it is (0 to 255). */
final case class MovingPanel(image: Image, area: Rect, alpha: Int)

/** Draws frames onto a GL window and puts them on screen (#2380). Frames are drawn by the renderer straight onto a
  * persistent offscreen surface ([[SkiaGlFrames]]); presenting draws that whole surface onto the window's framebuffer,
  * since a swap leaves the back buffer undefined, fills the scrollbar thumbs and the carets over it, and swaps. Neither
  * is ever part of the persistent frame, so a blink presents again without drawing a frame.
  *
  * Everything here runs on the window's SDL thread, in the order the calls were made from whatever thread makes them.
  * Drawing is never skipped or merged: the persistent surface depends on each frame's damage. Only presenting is
  * merged: a run of requests that has not started yet is one present, of the state after the last draw before it.
  */
final class SkiaGlPresenter private (
    window: SdlGlWindow,
    context: SkiaGlContext,
    targets: SkiaGlTargets,
    frames: SkiaGlFrames,
    beforeSwap: Sdl => Unit
):

  private val carets         = new AtomicReference(List.empty[GlCaret])
  private val thumbs         = new AtomicReference(List.empty[ThumbPaint])
  private val panel          = new AtomicReference(Option.empty[MovingPanel])
  private val motionWaiting  = new AtomicBoolean(false)
  private val listener       = new AtomicReference(Option.empty[() => Unit])
  private val drawn          = new AtomicReference(Option.empty[(GlFrameSettings, SkiaGlTargets.Made)])
  private val queuedPresents = new AtomicInteger(0)
  private val presented      = new AtomicInteger(0)
  private val closed         = new AtomicBoolean(false)

  /** Queues `render` to draw a frame onto the persistent surface. Completes when it has run, with why it could not. */
  def draw(settings: GlFrameSettings)(render: RenderSurface => Unit): Future[Either[String, Unit]] =
    if closed.get then Future.successful(Left(SkiaGlPresenter.Closed))
    else
      onSdlThread { _ =>
        if closed.get then Left(SkiaGlPresenter.Closed)
        else
          if SkiaGlPresenter.finishPreviousPresent.get then context.direct.submit(true)
          val result = frames.draw(settings)(render)
          result.foreach { _ =>
            val widthPx  = SkiaRenderSurface.deviceDimension(settings.logicalWidthPx, settings.deviceScale)
            val heightPx = SkiaRenderSurface.deviceDimension(settings.logicalHeightPx, settings.deviceScale)
            targets.ensure(widthPx, heightPx, settings.deviceScale).foreach(made => drawn.set(Some((settings, made))))
          }
          result
      }

  /** Asks for the latest drawn frame to be put on the window; nothing is drawn before the first frame. */
  def requestPresent(): Unit =
    if !closed.get then
      val _ = queuedPresents.incrementAndGet()
      window.post(sdl => if queuedPresents.decrementAndGet() == 0 && !closed.get then present(sdl))

  /** Sets the carets to fill over the frame and presents it again. */
  def showCarets(next: List[GlCaret]): Unit =
    carets.set(next)
    requestPresent()

  /** Sets the scrollbar thumbs and, over them, the carets to fill over the frame, and presents it again. */
  def showOverlay(nextThumbs: List[ThumbPaint], nextCarets: List[GlCaret]): Unit =
    thumbs.set(nextThumbs)
    showCarets(nextCarets)

  /** Shows `next` over the page and its thumbs, beneath the carets, and presents the frame again. */
  def showPanel(next: Option[MovingPanel]): Unit =
    panel.set(next)
    motionWaiting.set(true)
    requestPresent()

  /** The pixels of `area`, in device pixels, of the last frame drawn. */
  def pictureOf(area: IRect): Future[Option[Image]] =
    onSdlThread(_ => drawn.get.flatMap((_, made) => Option(made.offscreen.makeImageSnapshot(area))))

  /** Completes once the GPU has finished all it was given. */
  def gpuFinished(): Future[Unit] = onSdlThread(_ => context.direct.submit(true))

  /** What `render` paints in `area` (device pixels), on a surface of its own: the page is not touched. */
  def pictureDrawn(settings: GlFrameSettings, area: IRect)(render: RenderSurface => Unit): Future[Option[Image]] =
    onSdlThread { _ =>
      drawn.get.map { (_, made) =>
        val own = made.offscreen.makeSurface(area.getWidth, area.getHeight)
        val _   = own.getCanvas.translate(-area.getLeft.toFloat, -area.getTop.toFloat)
        val surface = SkiaRenderSurface.retaining(
          own,
          settings.metrics,
          settings.font,
          settings.logicalWidthPx,
          settings.logicalHeightPx,
          settings.deviceScale,
          SkiaTextCaches.of(settings.backendCaches),
          settings.textCaches.styledFonts,
          keepsContent = false
        )
        render(surface)
        surface.flush()
        val image = own.makeImageSnapshot()
        own.close()
        image
      }
    }

  /** `callback` runs on the SDL thread after every swap. */
  def onRendered(callback: () => Unit): Unit = listener.set(Some(callback))

  def presentedFrames: Int = presented.get

  /** Completes once everything queued before this call has run. */
  def drained(): Future[Unit] = onSdlThread(_ => ())

  /** Runs `use` on the SDL thread with the surfaces of the last frame drawn, for a spec to look at. */
  private[skia] def withTargets[A](use: Option[SkiaGlTargets.Made] => A): Future[A] =
    onSdlThread(_ => use(drawn.get.map(_._2)))

  private def onSdlThread[A](task: Sdl => A): Future[A] =
    val result = Promise[A]()
    window.post(sdl => result.complete(Try(task(sdl))))
    result.future

  private def present(sdl: Sdl): Unit =
    drawn.get.foreach { (settings, made) =>
      val canvas = made.window.getCanvas
      val copy   = new Paint()
      copy.setBlendMode(BlendMode.SRC)
      made.offscreen.draw(canvas, 0, 0, copy)
      copy.close()
      SkiaThumbInk.draw(canvas, thumbs.get(), settings.deviceScale, settings.deviceScale)
      panel.get.foreach { moving =>
        val paint = new Paint()
        paint.setAlpha(moving.alpha)
        val whole = Rect.Companion.makeWH(moving.image.getWidth.toFloat, moving.image.getHeight.toFloat)
        val _ =
          canvas.drawImageRect(moving.image, whole, moving.area, SamplingMode.Companion.getLINEAR, paint, true)
        paint.close()
      }
      val ink   = new Paint()
      val scale = settings.deviceScale.toFloat
      carets.get().foreach { caret =>
        ink.setColor(caret.color.argb)
        canvas.drawRect(
          Rect.Companion.makeXYWH(
            caret.xPx * scale,
            caret.yPx * scale,
            caret.widthPx * scale,
            caret.heightPx * scale
          ),
          ink
        )
      }
      ink.close()
      val motion = motionWaiting.getAndSet(false)
      context.direct.flushAndSubmit(
        made.window,
        SkiaGlPresenter.finishEachPresent.get || (motion && SkiaGlPresenter.finishMotionPresents.get)
      )
      beforeSwap(sdl)
      val _ = sdl.glSwapWindow(window.handle)
      val _ = presented.incrementAndGet()
      listener.get.foreach(_())
    }

  /** Closes the surfaces, then the context; later frames and presents are refused. Harmless a second time. */
  private def shutDown(): Unit =
    if closed.compareAndSet(false, true) then
      targets.close()
      context.close()

object SkiaGlPresenter:

  private val Closed = "the presenter is closed"

  /** Spike only: whether a present waits for the GPU, so that no more than one is ever queued on it. */
  val finishEachPresent = new AtomicBoolean(false)

  /** Spike only: whether a present a moving panel asked for waits for the GPU, and no other. */
  val finishMotionPresents = new AtomicBoolean(false)

  /** Spike only: whether a draw first waits for the GPU to finish the present before it, which leaves it free to work
    * while the app plans the next frame.
    */
  val finishPreviousPresent = new AtomicBoolean(false)

  /** A presenter for `window`, or why Skia would not make a GL context for it (the cue for the raster fallback).
    * Releasing it closes its surfaces and context on the SDL thread. `beforeSwap` runs on the SDL thread just before
    * each swap, which is the last moment the framebuffer holds the frame; it is for a spec to read it.
    */
  def open(window: SdlGlWindow, beforeSwap: Sdl => Unit = _ => ()): Resource[IO, Either[SdlError, SkiaGlPresenter]] =
    Resource.make(
      window.onSdlThread { sdl =>
        SkiaGlContext.open(sdl).map { context =>
          val targets = SkiaGlTargets(context)
          new SkiaGlPresenter(window, context, targets, SkiaGlFrames(context, targets), beforeSwap)
        }
      }
    )(_.fold(_ => IO.unit, presenter => window.onSdlThread(_ => presenter.shutDown())))
