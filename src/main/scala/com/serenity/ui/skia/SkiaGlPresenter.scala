package com.serenity.ui.skia

import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}

import scala.concurrent.{Future, Promise}
import scala.util.Try

import cats.effect.{IO, Resource}
import com.serenity.diagnostics.{FramePhaseClock, FrameTimings, PaintSource}
import com.serenity.ui.layout.PixelRect
import com.serenity.ui.renderer.{CaretPaint, DevicePixels, RenderSurface, ThumbPaint}
import com.serenity.ui.sdl.{Sdl, SdlError, SdlGlThread, SdlGlWindow}
import org.jetbrains.skia.{BlendMode, Canvas, Image, Paint, Rect, SamplingMode}

/** A panel in motion over the page: a picture of it, where it is now in device pixels, and how opaque (0 to 1). */
final case class MovingPanel(picture: Image, area: Rect, opacity: Float)

/** Draws frames onto a GL window and puts them on screen (#2380). Frames are drawn by the renderer straight onto a
  * persistent offscreen surface ([[SkiaGlFrames]]); presenting draws that whole surface onto the window's framebuffer,
  * since a swap leaves the back buffer undefined, fills the scrollbar thumbs and the carets over it, and swaps. Neither
  * is ever part of the persistent frame, so a blink presents again without drawing a frame.
  *
  * Everything here runs on the window's render thread ([[SdlGlWindow.renderThread]]), in the order the calls were made
  * from whatever thread makes them, so the window's SDL thread goes on taking events while a frame is drawn. Drawing is
  * never skipped or merged: the persistent surface depends on each frame's damage. Only presenting is merged: a run of
  * requests that has not started yet is one present, of the state after the last draw before it.
  */
final class SkiaGlPresenter private (
    gl: SdlGlThread,
    context: SkiaGlContext,
    targets: SkiaGlTargets,
    frames: SkiaGlFrames,
    beforeSwap: Sdl => Unit,
    timings: FrameTimings,
    windowPixels: () => DevicePixels
):

  private val carets         = new AtomicReference(List.empty[CaretPaint])
  private val thumbs         = new AtomicReference(List.empty[ThumbPaint])
  private val panel          = new AtomicReference(Option.empty[MovingPanel])
  private val waitForGpu     = new AtomicBoolean(false)
  private val pictures       = new AtomicReference(Set.empty[Image])
  private val listener       = new AtomicReference(Option.empty[() => Unit])
  private val drawn          = new AtomicReference(Option.empty[(GlFrameSettings, SkiaGlTargets.Made)])
  private val queuedPresents = new AtomicInteger(0)
  private val presented      = new AtomicInteger(0)
  private val framesDrawn    = new AtomicInteger(0)
  private val closed         = new AtomicBoolean(false)

  /** Queues `render` to draw a frame onto the persistent surface. Completes when it has run, with why it could not.
    * `phases` is told what the render thread spent on it.
    */
  def draw(settings: GlFrameSettings, phases: FramePhaseClock = new FramePhaseClock)(
    render: RenderSurface => Unit
  ): Future[Either[String, Unit]] =
    if closed.get then Future.successful(Left(SkiaGlPresenter.Closed))
    else onRenderThread(_ => phases.onDrawThread(drawNow(settings)(render)))

  private def drawNow(settings: GlFrameSettings)(render: RenderSurface => Unit): Either[String, Unit] =
    if closed.get then Left(SkiaGlPresenter.Closed)
    else
      val result = frames.draw(settings)(render)
      result.foreach { _ =>
        val _ = framesDrawn.incrementAndGet()
        targets.ensure(settings).foreach(made => drawn.set(Some((settings, made))))
      }
      result

  /** Asks for the latest drawn frame to be put on the window; nothing is drawn before the first frame. */
  def requestPresent(): Unit =
    if !closed.get then
      val _ = queuedPresents.incrementAndGet()
      gl.post(sdl => if queuedPresents.decrementAndGet() == 0 && !closed.get then present(sdl))

  /** Sets the carets to fill over the frame and presents it again. */
  def showCarets(next: List[CaretPaint]): Unit =
    carets.set(next)
    requestPresent()

  /** Sets the scrollbar thumbs and, over them, the carets to fill over the frame, and presents it again. */
  def showOverlay(nextThumbs: List[ThumbPaint], nextCarets: List[CaretPaint]): Unit =
    thumbs.set(nextThumbs)
    showCarets(nextCarets)

  /** Shows `next` over the page and its thumbs, beneath the carets, and presents the frame again. It is not to be
    * [[release]]d while it is shown.
    *
    * These presents alone wait for the GPU. A panel asks for them faster than a slow GPU fills them, and each one left
    * queued would hold up the frame of a key typed meanwhile.
    */
  def showPanel(next: Option[MovingPanel]): Unit =
    panel.set(next)
    waitForGpu.set(true)
    requestPresent()

  /** `panel`, which covers `area` of the page in logical pixels, as `render` paints it with the page's own coordinates:
    * at rest and opaque, ready to be moved. It is drawn once, on a surface of its own, so the page is not touched and
    * showing it again costs only the copy. Fails as [[draw]] does. [[release]] it when it is no longer shown.
    */
  def pictured(settings: GlFrameSettings, area: PixelRect)(
    render: RenderSurface => Unit
  ): Future[Either[String, MovingPanel]] =
    onRenderThread { _ =>
      if closed.get then Left(SkiaGlPresenter.Closed)
      else
        val made = frames.picture(settings, area)(render)
        made.foreach(panel => pictures.updateAndGet(_ + panel.picture))
        made
    }

  /** Closes the picture of `panel`, which must not be shown again. */
  def release(panel: MovingPanel): Unit =
    gl.post(_ => if pictures.getAndUpdate(_ - panel.picture).contains(panel.picture) then panel.picture.close())

  /** `callback` runs on the render thread after every swap. */
  def onRendered(callback: () => Unit): Unit = listener.set(Some(callback))

  def presentedFrames: Int = presented.get

  /** The frames drawn so far; a present needs one. */
  def drawnFrames: Int = framesDrawn.get

  /** Asks for `interval` between swaps (see [[Sdl.glSetSwapInterval]]), on the thread the context is current on. */
  def setSwapInterval(interval: Int): Future[Either[SdlError, Unit]] = onRenderThread(_.glSetSwapInterval(interval))

  /** Runs `task` on the render thread once the work queued before it has run, for a harness to take its readings where
    * the work happens.
    */
  def afterQueued(task: () => Unit): Unit = gl.post(_ => task())

  /** Completes once everything queued before this call has run. */
  def drained(): Future[Unit] = onRenderThread(_ => ())

  /** Runs `use` on the render thread with the surfaces of the last frame drawn, for a spec to look at. */
  private[skia] def withTargets[A](use: Option[SkiaGlTargets.Made] => A): Future[A] =
    onRenderThread(_ => use(drawn.get.map(_._2)))

  private def onRenderThread[A](task: Sdl => A): Future[A] =
    val result = Promise[A]()
    gl.post(sdl => result.complete(Try(task(sdl))))
    result.future

  private def present(sdl: Sdl): Unit =
    drawn.get.map((settings, made) => (settings, shownNow(settings, made))).foreach { (settings, made) =>
      val started = timings.paintStarted(PaintSource.Swap)
      val canvas  = made.window.getCanvas
      val copy    = new Paint()
      copy.setBlendMode(BlendMode.SRC)
      fillSurround(made, canvas, settings, copy)
      made.offscreen.draw(canvas, 0, 0, copy)
      copy.close()
      SkiaThumbInk.draw(canvas, thumbs.get(), settings.deviceScale, settings.deviceScale)
      panel.get.foreach(drawPanel(canvas, _))
      SkiaCaretInk.draw(canvas, carets.get(), settings.deviceScale.toFloat)
      context.direct.flushAndSubmit(made.window, waitForGpu.getAndSet(false))
      beforeSwap(sdl)
      val swapStarted = System.nanoTime()
      val _           = sdl.glSwapWindow(gl.window)
      timings.paintFinished(started, PaintSource.Swap, swapNanos = Some(System.nanoTime() - swapStarted))
      val _ = presented.incrementAndGet()
      listener.get.foreach(_())
    }

  /** What a window larger than its frame leaves over. The sliver an odd number of pixels leaves at a whole scale
    * carries the frame's edges over; anything wider, as a present after the window grew and before a frame was drawn
    * for it leaves, is cleared to the page, since the frame's edges would repeat the frame across it.
    */
  private def fillSurround(made: SkiaGlTargets.Made, canvas: Canvas, settings: GlFrameSettings, copy: Paint): Unit =
    val (frameWidth, frameHeight) = (made.offscreen.getWidth, made.offscreen.getHeight)
    val overWidth                 = (made.window.getWidth - frameWidth).max(0)
    val overHeight                = (made.window.getHeight - frameHeight).max(0)
    val sliver                    = math.ceil(settings.deviceScale).toInt
    if overWidth > sliver || overHeight > sliver then
      val page = new Paint()
      page.setColor(settings.page.argb)
      page.setBlendMode(BlendMode.SRC)
      try
        val right  = Rect.Companion.makeXYWH(frameWidth.toFloat, 0f, overWidth.toFloat, made.window.getHeight.toFloat)
        val bottom = Rect.Companion.makeXYWH(0f, frameHeight.toFloat, frameWidth.toFloat, overHeight.toFloat)
        List(right, bottom).foreach(strip => canvas.drawRect(strip, page): Unit)
      finally page.close()
    else if overWidth > 0 || overHeight > 0 then made.offscreen.draw(canvas, overWidth, overHeight, copy)

  /** `made`, on a window surface the size SDL last reported: a present after a resize, before the next frame is drawn,
    * would otherwise put the frame where the old size put it. The old surface if Skia cannot make one that size.
    */
  private def shownNow(settings: GlFrameSettings, made: SkiaGlTargets.Made): SkiaGlTargets.Made =
    targets.shownOn(windowPixels()).flatMap(_.toOption).filter(_ ne made).fold(made) { next =>
      drawn.set(Some((settings, next)))
      next
    }

  private def drawPanel(canvas: Canvas, moving: MovingPanel): Unit =
    val picture = moving.picture
    val paint   = new Paint()
    paint.setAlphaf(moving.opacity)
    val _ = canvas.drawImageRect(
      picture,
      Rect.Companion.makeWH(picture.getWidth.toFloat, picture.getHeight.toFloat),
      moving.area,
      SamplingMode.Companion.getLINEAR,
      paint,
      true
    )
    paint.close()

  /** Closes the surfaces, then the context; later frames and presents are refused. Harmless a second time. */
  private def shutDown(): Unit =
    if closed.compareAndSet(false, true) then
      pictures.getAndSet(Set.empty).foreach(_.close())
      targets.close()
      context.close()

object SkiaGlPresenter:

  private val Closed = "the presenter is closed"

  /** A presenter for `window`, or why Skia would not make a GL context for it (the cue for the raster fallback). It
    * takes the window's GL context onto a render thread of its own; releasing it closes its surfaces and Skia context
    * there and gives the GL context back. `beforeSwap` runs on the render thread just before each swap, which is the
    * last moment the framebuffer holds the frame; it is for a spec to read it.
    */
  def open(
    window: SdlGlWindow,
    beforeSwap: Sdl => Unit = _ => (),
    timings: FrameTimings = FrameTimings()
  ): Resource[IO, Either[SdlError, SkiaGlPresenter]] =
    window.renderThread.flatMap(
      _.fold(
        refused => Resource.pure(Left(refused)),
        gl =>
          Resource.make(
            gl.run { sdl =>
              SkiaGlContext.open(sdl).map { context =>
                val targets = SkiaGlTargets(context)
                val shownOn = () => DevicePixels.apply.tupled(window.pixelSizeNow)
                new SkiaGlPresenter(gl, context, targets, SkiaGlFrames(context, targets), beforeSwap, timings, shownOn)
              }
            }
          )(_.fold(_ => IO.unit, presenter => gl.run(_ => presenter.shutDown())))
      )
    )
