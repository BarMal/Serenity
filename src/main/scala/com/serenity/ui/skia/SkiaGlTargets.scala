package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import scala.util.Try

import com.serenity.ui.renderer.DevicePixels
import org.jetbrains.skia.gpu.ganesh.SurfaceFactoryKt
import org.jetbrains.skia.{BackendRenderTarget, ImageInfo, Surface, SurfaceColorFormat, SurfaceOrigin}

/** The two surfaces a GL window is drawn on (#2380): an offscreen one that keeps the frame between draws, so the
  * renderer can draw only what changed, and the window's own framebuffer, which a swap leaves undefined and which is
  * therefore only ever drawn over in full.
  *
  * Both are made again when the frame's pixel size or the scale changes, and the new offscreen surface is a different
  * `Surface`, which is how the renderer knows it holds no earlier frame. The window's size alone changes only the
  * window's surface. Use it, and close it, on the thread the GL context is current on, before the context is closed.
  */
final class SkiaGlTargets private (context: SkiaGlContext) extends AutoCloseable:
  import SkiaGlTargets.*

  private val state = new AtomicReference(Option.empty[Made])

  def ensure(settings: GlFrameSettings): Either[String, Made] =
    ensure(settings.framePixels, settings.windowPixels, settings.deviceScale)

  def ensure(widthPx: Int, heightPx: Int, scale: Double): Either[String, Made] =
    ensure(DevicePixels(widthPx, heightPx), DevicePixels(widthPx, heightPx), scale)

  /** The targets for a frame of `frame` device pixels at `scale`, shown on a window of `window`: the ones already made
    * while the frame's size and scale still hold, otherwise new ones, with the old ones closed. Skia's reason when it
    * cannot make a surface that size.
    *
    * `window` only sizes new targets: once made, the window's surface follows [[shownOn]], which the present asks with
    * the size SDL last reported, since a frame drawn before a resize is presented after it.
    */
  private def ensure(frame: DevicePixels, window: DevicePixels, scale: Double): Either[String, Made] =
    state.get().filter(_.draws(frame, scale)).toRight(()).left.flatMap { _ =>
      state.getAndSet(None).foreach(_.close())
      build(context, frame, window, scale).map { made =>
        state.set(Some(made))
        made
      }
    }

  /** The targets made last, with the window's surface `window` device pixels: the same frame, on a surface made again
    * when the window's size changed. Nothing before the first frame; Skia's reason when it cannot make the surface.
    */
  def shownOn(window: DevicePixels): Option[Either[String, Made]] =
    state.get().map { made =>
      if made.windowPixels == window then Right(made)
      else
        windowSurface(context, window).map { (backend, surface) =>
          val next = made.reshown(surface, backend, window)
          state.set(Some(next))
          next
        }
    }

  def close(): Unit = state.getAndSet(None).foreach(_.close())

object SkiaGlTargets:

  private val Rgba8 = 0x8058

  def apply(context: SkiaGlContext): SkiaGlTargets = new SkiaGlTargets(context)

  /** What was made for one size and scale. */
  final class Made private[SkiaGlTargets] (
      val offscreen: Surface,
      val window: Surface,
      backend: BackendRenderTarget,
      framePixels: DevicePixels,
      val windowPixels: DevicePixels,
      scale: Double
  ) extends AutoCloseable:

    private[SkiaGlTargets] def draws(frame: DevicePixels, at: Double): Boolean =
      framePixels == frame && scale == at

    /** The same frame on `surface`; this one's window surface is closed. */
    private[SkiaGlTargets] def reshown(
      surface: Surface,
      target: BackendRenderTarget,
      shownOn: DevicePixels
    ): Made =
      window.close()
      backend.close()
      new Made(offscreen, surface, target, framePixels, shownOn, scale)

    def close(): Unit =
      window.close()
      backend.close()
      offscreen.close()

  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  private def build(
    context: SkiaGlContext,
    frame: DevicePixels,
    shownOn: DevicePixels,
    scale: Double
  ): Either[String, Made] =
    Try(
      Option(
        SurfaceFactoryKt.makeRenderTarget(
          Surface.Companion,
          context.direct,
          true,
          ImageInfo.Companion.makeN32Premul(frame.width, frame.height),
          0,
          SurfaceOrigin.TOP_LEFT,
          null,
          false
        )
      )
    ).toEither.left
      .map(reasonOf)
      .flatMap(_.toRight(s"Skia could not make a ${frame.width}x${frame.height} GL surface"))
      .flatMap { offscreen =>
        windowSurface(context, shownOn)
          .map((backend, window) => new Made(offscreen, window, backend, frame, shownOn, scale))
          .left
          .map { reason =>
            offscreen.close()
            reason
          }
      }

  /** The window's framebuffer, `shownOn` device pixels, as a surface. */
  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  private def windowSurface(
    context: SkiaGlContext,
    shownOn: DevicePixels
  ): Either[String, (BackendRenderTarget, Surface)] =
    val backend = BackendRenderTarget.Companion.makeGL(shownOn.width, shownOn.height, 0, 8, 0, Rgba8)
    Try(
      Option(
        SurfaceFactoryKt.makeFromBackendRenderTarget(
          Surface.Companion,
          context.direct,
          backend,
          SurfaceOrigin.BOTTOM_LEFT,
          SurfaceColorFormat.RGBA_8888,
          null,
          null
        )
      )
    ).toEither.left
      .map(reasonOf)
      .flatMap(_.toRight(s"Skia could not make a ${shownOn.width}x${shownOn.height} GL surface"))
      .map(window => (backend, window))
      .left
      .map { reason =>
        backend.close()
        reason
      }

  private def reasonOf(failure: Throwable): String =
    Option(failure.getMessage).getOrElse(failure.getClass.getName)
