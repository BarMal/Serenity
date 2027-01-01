package com.serenity.ui.skia

import scala.util.Try

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{CellMetrics, PixelRect}
import com.serenity.ui.renderer.{
  BackendCaches,
  DeviceArea,
  DevicePixels,
  FontSpec,
  RenderSurface,
  ScreenIdentity,
  SurfaceTextCaches
}
import org.jetbrains.skia.{IRect, Surface}

/** What the renderer needs to draw one frame of a GL window: the geometry it lays out for and the caches it draws with.
  * The frame's pixel size follows from the logical size and the scale; `window` is the window's own, where it differs.
  */
final case class GlFrameSettings(
    metrics: CellMetrics,
    font: FontSpec,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    deviceScale: Double,
    textCaches: SurfaceTextCaches,
    backendCaches: BackendCaches,
    screen: ScreenIdentity,
    window: Option[DevicePixels] = None,
    page: RenderColor = RenderColor.Black
):

  def framePixels: DevicePixels = DevicePixels(
    SkiaRenderSurface.deviceDimension(logicalWidthPx, deviceScale),
    SkiaRenderSurface.deviceDimension(logicalHeightPx, deviceScale)
  )

  def windowPixels: DevicePixels = window.getOrElse(framePixels)

/** Draws frames straight onto the persistent offscreen surface of a GL window (#2380): the renderer's own drawing runs
  * over a [[SkiaRenderSurface.retaining]] that surface, so it may draw only what changed, and the frame stays there
  * until the next one. Showing it on the window is the presenter's step.
  *
  * Call it on the thread the GL context is current on; frames drawn there are drawn in the order they are asked for.
  */
final class SkiaGlFrames private (context: SkiaGlContext, targets: SkiaGlTargets):

  /** Runs `render` over the offscreen surface and flushes the GPU work, or says why it could not: no surface of that
    * size, or `render` failing. A frame that failed has drawn whatever it drew before; the next frame still draws.
    */
  def draw(settings: GlFrameSettings)(render: RenderSurface => Unit): Either[String, Unit] =
    drawNoting(settings)(render).map(_ => ())

  /** [[draw]], with what the frame changed on the surface. */
  private[skia] def drawNoting(settings: GlFrameSettings)(
    render: RenderSurface => Unit
  ): Either[String, WindowChange] =
    page(settings).flatMap { made =>
      val changes = ChangeRecorder(
        settings.deviceScale,
        settings.deviceScale,
        made.offscreen.getWidth,
        made.offscreen.getHeight,
        new PresentPhases
      )
      val surface = surfaceOver(made.offscreen, settings, screen = Some(settings.screen), changes = Some(changes))
      rendered(surface)(render).map { _ =>
        context.direct.flushAndSubmit(made.offscreen, false)
        WindowChange.Areas(changes.moves.map(movedOver) ++ changes.paintRecords)
      }
    }

  /** Where rows were moved to; where they came from, a frame paints whatever it leaves there. */
  private def movedOver(move: RasterCopyPlan.Move): DeviceArea =
    move.area.copy(top = move.area.top + move.dyPx)

  /** What `render` paints in `area` (logical pixels) of a frame, on a surface of its own that starts out clear. */
  def picture(settings: GlFrameSettings, area: PixelRect)(render: RenderSurface => Unit): Either[String, MovingPanel] =
    val covered = SkiaGlFrames.deviceArea(area, settings.deviceScale)
    page(settings)
      .flatMap(made =>
        Try(Option(made.offscreen.makeSurface(covered.getWidth, covered.getHeight))).toEither.left
          .map(reasonOf)
          .flatMap(_.toRight(s"Skia could not make a ${covered.getWidth}x${covered.getHeight} GL surface"))
      )
      .flatMap { own =>
        val _       = own.getCanvas.translate(-covered.getLeft.toFloat, -covered.getTop.toFloat)
        val surface = surfaceOver(own, settings, screen = None, keepsContent = false)
        val panel = rendered(surface)(render).map { _ =>
          context.direct.flushAndSubmit(own, false)
          MovingPanel(own.makeImageSnapshot(), covered.toRect(), opacity = 1f)
        }
        own.close()
        panel
      }

  private def page(settings: GlFrameSettings): Either[String, SkiaGlTargets.Made] =
    targets.ensure(settings)

  private def surfaceOver(
    target: Surface,
    settings: GlFrameSettings,
    screen: Option[ScreenIdentity],
    changes: Option[ChangeRecorder] = None,
    keepsContent: Boolean = true
  ): SkiaRenderSurface =
    SkiaRenderSurface.retaining(
      target,
      settings.metrics,
      settings.font,
      settings.logicalWidthPx,
      settings.logicalHeightPx,
      settings.deviceScale,
      SkiaTextCaches.of(settings.backendCaches),
      settings.textCaches.styledFonts,
      screen = screen,
      changes = changes,
      keepsContent = keepsContent
    )

  private def rendered(surface: SkiaRenderSurface)(render: RenderSurface => Unit): Either[String, Unit] =
    Try {
      render(surface)
      surface.flush()
    }.toEither.left.map(reasonOf)

  private def reasonOf(failure: Throwable): String =
    Option(failure.getMessage).getOrElse(failure.getClass.getName)

object SkiaGlFrames:

  def apply(context: SkiaGlContext, targets: SkiaGlTargets): SkiaGlFrames = new SkiaGlFrames(context, targets)

  /** The device pixels `area` touches, whole. */
  private def deviceArea(area: PixelRect, scale: Double): IRect =
    IRect.Companion.makeLTRB(
      math.floor(area.xPx * scale).toInt,
      math.floor(area.yPx * scale).toInt,
      math.ceil((area.xPx + area.widthPx) * scale).toInt,
      math.ceil((area.yPx + area.heightPx) * scale).toInt
    )
