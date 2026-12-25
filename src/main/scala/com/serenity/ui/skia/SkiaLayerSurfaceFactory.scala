package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference
import javax.swing.JPanel

import scala.util.{Failure, Success, Try}

import com.serenity.ui.renderer.{
  BackendCacheKey,
  DeviceArea,
  FrameSurfaceFactory,
  FrameSurfaceRequest,
  PresentationSite,
  RenderSurface
}
import com.serenity.ui.terminal.SwingPresentationSite
import org.jetbrains.skia.{PictureRecorder, Surface}
import org.slf4j.LoggerFactory

/** Paints a window's frames through a GPU layer: each frame is recorded as a Skia `Picture` and handed to the window's
  * [[LayerHost]], which replays it on the event thread. A picture frame redraws everything, as a surface with no
  * persistent pixels must; an image frame (see [[LayerFrames]]) paints on a surface that keeps its pixels.
  *
  * If the layer cannot be made (no GL context, a native failure) the window keeps working: this window's frames go to
  * `fallback` from then on, instead of a blank canvas.
  */
class LayerSurfaceFactory private[ui] (
    buildHost: JPanel => LayerHost,
    fallback: FrameSurfaceFactory,
    frames: LayerFrames = LayerFrames.Picture
) extends FrameSurfaceFactory:

  def create(request: FrameSurfaceRequest): RenderSurface =
    request.site match
      case SwingPresentationSite(canvas) =>
        LayerSurfaceFactory.WindowLayer
          .of(canvas)
          .host(request, canvas, buildHost)
          .fold(fallback.create(request))(host =>
            frames match
              case LayerFrames.Picture => record(request, host)
              case LayerFrames.Image   => paint(request, host)
          )
      case _ => fallback.create(request)

  override def prepare(site: PresentationSite): Unit =
    site match
      case SwingPresentationSite(canvas) => LayerSurfaceFactory.WindowLayer.of(canvas).prepare(canvas, buildHost)
      case _                             => ()

  /** Paints the frame on one of the window's two raster surfaces and publishes a snapshot of it. A frame whose content
    * persists starts from the pixels the last one left, so the renderer paints only what changed, as the raster arm
    * does; it paints the surface whose snapshot is not the one published, so the event thread can draw frame N while
    * frame N+1 is painted without Skia copying the whole surface first ([[LayerImageFrames]]). Any other frame gets a
    * surface of its own, closed once the snapshot is taken.
    */
  private def paint(request: FrameSurfaceRequest, host: LayerHost): RenderSurface =
    val geometry = request.geometry
    val scale    = geometry.deviceScale
    val kept = Option.when(request.contentPersists)(
      request.backendCaches.getOrCreate(LayerSurfaceFactory.LayerImageKey)(new LayerImageFrames)
    )
    val (widthPx, heightPx) = (geometry.deviceWidthPx, geometry.deviceHeightPx)
    val surface =
      kept.fold(Surface.Companion.makeRaster(RasterFrames.frameInfo(widthPx, heightPx)))(
        _.surfaceFor(widthPx, heightPx, scale.x)
      )
    val changes = kept.map(frames => ChangeRecorder(scale.x, scale.y, widthPx, heightPx, frames.phases))
    SkiaRenderSurface.retaining(
      surface,
      request.metrics,
      request.font,
      geometry.logicalWidthPx,
      geometry.logicalHeightPx,
      scale.x,
      SkiaTextCaches.of(request.backendCaches),
      request.textCaches.styledFonts,
      onFlush = () =>
        val image = surface.makeImageSnapshot()
        kept.fold(surface.close()) { frames =>
          val moves = changes.fold(Nil)(_.moves)
          frames.presented(
            changedAreas(request, changes, widthPx, heightPx),
            moves,
            changes.filter(_ => moves.nonEmpty).map(_.paint)
          )
        }
        host.publishImage(image)
      ,
      screen = Some(geometry.identity),
      changes = changes,
      keepsContent = kept.isDefined,
      contentOwner = kept.map(_.content)
    )

  /** Every device area the frame changed besides the rows it moved, which [[LayerImageFrames]] is told of apart: what
    * the renderer reported and everything the surface recorded painting. `None` when the renderer could not say.
    */
  private def changedAreas(
    request: FrameSurfaceRequest,
    changes: Option[ChangeRecorder],
    widthPx: Int,
    heightPx: Int
  ): Option[List[DeviceArea]] =
    val scale = request.geometry.deviceScale
    request.changedRegion().map { reported =>
      reported.map(DeviceArea.around(_, scale.x, scale.y, widthPx, heightPx)) ++ changes.fold(Nil)(paintOf)
    }

  /** What the surface recorded painting, as recorded when [[LayerImageFrames]] can plan over that many areas exactly,
    * and as the row bands kept while recording when it cannot.
    */
  private def paintOf(changes: ChangeRecorder): List[DeviceArea] =
    val records = changes.paintRecords
    if records.sizeIs <= LayerImageFrames.ExactPlanAreas then records else changes.paintBands

  private def record(request: FrameSurfaceRequest, host: LayerHost): RenderSurface =
    val geometry      = request.geometry
    val logicalWidth  = geometry.logicalWidthPx
    val logicalHeight = geometry.logicalHeightPx
    val scale         = geometry.deviceScale
    val recorder      = new PictureRecorder()
    val recording     = PictureRecording.begin(recorder, geometry.deviceWidthPx, geometry.deviceHeightPx)
    SkiaRenderSurface.onCanvas(
      recording,
      request.metrics,
      request.font,
      logicalWidth,
      logicalHeight,
      scale.x,
      SkiaTextCaches.of(request.backendCaches),
      request.textCaches.styledFonts,
      onFlush = () =>
        val picture = recorder.finishRecordingAsPicture()
        recorder.close()
        host.publish(picture)
      ,
      screen = Some(geometry.identity)
    )

/** The factory a window uses: a Skiko layer made on its canvas, with the Skia raster surface behind it. */
object SkiaLayerSurfaceFactory
    extends LayerSurfaceFactory(
      canvas => SkiaLayerHost.create(canvas),
      SkiaRasterSurfaceFactory,
      LayerFrames.configured
    )

/** For a timing run: asks the layer to wait for the GPU after each draw, which Skiko only allows where the canvas has a
  * GPU context; it has none, so this draws like [[SkiaLayerSurfaceFactory]], and the layer's draw stats say so.
  */
object SynchronousSkiaLayerSurfaceFactory
    extends LayerSurfaceFactory(
      canvas => SkiaLayerHost.create(canvas, syncGpu = true),
      SkiaRasterSurfaceFactory,
      LayerFrames.configured
    )

object LayerSurfaceFactory:

  private[skia] val LayerImageKey = BackendCacheKey(classOf[LayerImageFrames])

  private val log = LoggerFactory.getLogger(classOf[LayerSurfaceFactory])

  /** One window's layer, made when the window is shown or when its first frame is drawn, whichever comes first, or the
    * record that it could not be. It belongs to the canvas, not to the caches a frame is drawn with: a frame may come
    * with caches of its own, but the canvas holds one heavyweight layer, and a second would be repainted along with the
    * first by every publish. It is made under this holder's lock, so a first frame that asks while it is being made
    * waits for it rather than making another, and it is handed to the window with the first frame.
    */
  final private[skia] class WindowLayer:

    private enum State:
      case Unbuilt
      case Made(host: LayerHost)
      case Ready(host: LayerHost)
      case Failed

    private val state = new AtomicReference[State](State.Unbuilt)

    def prepare(canvas: JPanel, build: JPanel => LayerHost): Unit =
      val _ = made(canvas, build)

    def host(request: FrameSurfaceRequest, canvas: JPanel, build: JPanel => LayerHost): Option[LayerHost] =
      state.get() match
        case State.Ready(host) => Some(host)
        case State.Failed      => None
        case _ =>
          made(canvas, build).map { host =>
            val current = state.get()
            if current == State.Made(host) && state.compareAndSet(current, State.Ready(host)) then
              request.attachLayer(host)
            host
          }

    private def made(canvas: JPanel, build: JPanel => LayerHost): Option[LayerHost] =
      synchronized {
        state.get() match
          case State.Made(host)  => Some(host)
          case State.Ready(host) => Some(host)
          case State.Failed      => None
          case State.Unbuilt =>
            Try(build(canvas)) match
              case Success(host) =>
                state.set(State.Made(host))
                Some(host)
              case Failure(error) =>
                state.set(State.Failed)
                log.warn("The Skia layer could not be made; this window paints with the fallback surface", error)
                None
      }

  object WindowLayer:

    private val Property = "serenity.skia.windowLayer"

    /** The canvas's layer holder, made on first use. */
    def of(canvas: JPanel): WindowLayer =
      classOf[WindowLayer].synchronized {
        canvas.getClientProperty(Property) match
          case existing: WindowLayer => existing
          case _ =>
            val made = new WindowLayer
            canvas.putClientProperty(Property, made)
            made
      }
