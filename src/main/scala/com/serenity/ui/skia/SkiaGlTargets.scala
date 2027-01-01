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
  * Both are made again when the pixel size or the scale changes, and the new offscreen surface is a different
  * `Surface`, which is how the renderer knows it holds no earlier frame. Use it, and close it, on the thread the GL
  * context is current on, before the context is closed.
  */
final class SkiaGlTargets private (context: SkiaGlContext) extends AutoCloseable:
  import SkiaGlTargets.*

  private val state = new AtomicReference(Option.empty[Made])

  def ensure(settings: GlFrameSettings): Either[String, Made] =
    ensure(settings.framePixels, settings.windowPixels, settings.deviceScale)

  def ensure(widthPx: Int, heightPx: Int, scale: Double): Either[String, Made] =
    ensure(DevicePixels(widthPx, heightPx), DevicePixels(widthPx, heightPx), scale)

  /** The targets for a frame of `frame` device pixels at `scale`, shown on a window of `window`: the ones already made
    * while those still hold, otherwise new ones, with the old ones closed. Skia's reason when it cannot make a surface
    * that size.
    */
  private def ensure(frame: DevicePixels, window: DevicePixels, scale: Double): Either[String, Made] =
    state.get().filter(_.fits(frame, window, scale)).toRight(()).left.flatMap { _ =>
      state.getAndSet(None).foreach(_.close())
      build(context, frame, window, scale).map { made =>
        state.set(Some(made))
        made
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
      windowPixels: DevicePixels,
      scale: Double
  ) extends AutoCloseable:

    private[SkiaGlTargets] def fits(frame: DevicePixels, shownOn: DevicePixels, at: Double): Boolean =
      framePixels == frame && windowPixels == shownOn && scale == at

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
    Try {
      val offscreen = SurfaceFactoryKt.makeRenderTarget(
        Surface.Companion,
        context.direct,
        true,
        ImageInfo.Companion.makeN32Premul(frame.width, frame.height),
        0,
        SurfaceOrigin.TOP_LEFT,
        null,
        false
      )
      val backend = BackendRenderTarget.Companion.makeGL(shownOn.width, shownOn.height, 0, 8, 0, Rgba8)
      val window = SurfaceFactoryKt.makeFromBackendRenderTarget(
        Surface.Companion,
        context.direct,
        backend,
        SurfaceOrigin.BOTTOM_LEFT,
        SurfaceColorFormat.RGBA_8888,
        null,
        null
      )
      (Option(offscreen), Option(window), backend)
    }.toEither.left
      .map(failure => Option(failure.getMessage).getOrElse(failure.getClass.getName))
      .flatMap {
        case (Some(offscreen), Some(window), backend) =>
          Right(new Made(offscreen, window, backend, frame, shownOn, scale))
        case (offscreen, window, backend) =>
          offscreen.foreach(_.close())
          window.foreach(_.close())
          backend.close()
          Left(s"Skia could not make a ${frame.width}x${frame.height} GL surface")
      }
