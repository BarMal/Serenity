package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.renderer.DeviceArea
import org.jetbrains.skia.impl.BufferUtil
import org.jetbrains.skia.{BlendMode, ContentChangeMode, Paint, Pixmap, Surface}

/** The two raster surfaces a window's layer paints its image frames on, in turn. A frame publishes a snapshot of its
  * surface for the event thread to draw; painting that surface again while the snapshot is alive makes Skia copy all of
  * it first, 0.4 ms at 1024x736 and 3 to 8 ms at 3000x2000 (#2489). So each frame paints the other surface, once it has
  * copied in what the last frame changed. If the event thread still holds that surface's old snapshot, Skia's own copy
  * still runs: only the saving depends on timing, never the pixels.
  *
  * Kept apart from the raster arm's [[RasterFrames]], which also remembers the images it copied into, which a window
  * that falls back to the raster arm must not inherit.
  */
final private[skia] class LayerImageFrames:
  import LayerImageFrames.*

  private val state = new AtomicReference(State.empty)

  private[skia] val phases = new PresentPhases

  /** The surface for a frame of `widthPx` x `heightPx` device pixels, holding what the last presented frame showed. A
    * frame that was opened and never presented hands out the same surface again, as it was left.
    */
  def surfaceFor(widthPx: Int, heightPx: Int, scale: Double): Surface =
    val current = state.get()
    current.painting.filter(_.fits(widthPx, heightPx, scale)) match
      case Some(open) =>
        state.set(current.copy(abandoned = true))
        open.surface
      case None =>
        current.front.filter(_.fits(widthPx, heightPx, scale)) match
          case Some(front) =>
            val reused = current.back.filter(_.fits(widthPx, heightPx, scale))
            val target = reused.getOrElse(Held.blank(widthPx, heightPx, scale))
            val copied = copyAreas(front.surface, target.surface, reused.fold(Option.empty)(_ => current.behind))
            state.set(current.copy(back = None, painting = Some(target), copiedPixels = copied))
            target.surface
          case None =>
            current.surfaces.foreach(_.close())
            val fresh = Held.blank(widthPx, heightPx, scale)
            state.set(State.empty.copy(painting = Some(fresh)))
            fresh.surface

  /** Ends the frame [[surfaceFor]] opened, whose snapshot is now published. `changed` is every device area the frame
    * painted or moved rows into, `None` if that is not known; the surface the next frame paints is behind by exactly
    * that.
    */
  def presented(
    changed: Option[List[DeviceArea]],
    moves: List[RasterCopyPlan.Move] = Nil,
    writes: Option[List[DeviceArea]] = None
  ): Unit =
    val _ = (moves, writes)
    val _ = state.updateAndGet(current =>
      current.painting.fold(current)(painted =>
        State(
          front = Some(painted),
          back = current.front,
          behind = if current.abandoned then None else changed,
          painting = None,
          abandoned = false,
          copiedPixels = current.copiedPixels,
          content = current.content
        )
      )
    )

  /** What both surfaces hold, for the renderer to key what it knows about the window's kept pixels by: the same object
    * whichever surface a frame paints, and a new one once both start blank.
    */
  def content: AnyRef = state.get().content

  /** How many device pixels the last surface handed out had to copy from the other one. */
  def copiedPixels: Long = state.get().copiedPixels

object LayerImageFrames:

  final private case class Held(surface: Surface, widthPx: Int, heightPx: Int, scale: Double):
    def fits(width: Int, height: Int, at: Double): Boolean = widthPx == width && heightPx == height && scale == at

  private object Held:
    def blank(widthPx: Int, heightPx: Int, scale: Double): Held =
      Held(Surface.Companion.makeRaster(RasterFrames.frameInfo(widthPx, heightPx)), widthPx, heightPx, scale)

  /** `front` was presented last and its snapshot may still be drawn; `back` is the other surface, behind `front` by
    * `behind` (`None`: by everything); `painting` is the one a frame has open, which an abandoned frame left as it was.
    */
  final private case class State(
      front: Option[Held],
      back: Option[Held],
      behind: Option[List[DeviceArea]],
      painting: Option[Held],
      abandoned: Boolean,
      copiedPixels: Long,
      content: Content
  ):
    def surfaces: List[Surface] = (front.toList ++ back.toList ++ painting.toList).map(_.surface).distinct

  /** The identity of one run of frames on surfaces that kept each other's pixels. */
  final private class Content

  private object State:
    def empty: State = State(None, None, None, None, abandoned = false, copiedPixels = 0L, content = new Content)

  /** Copies `areas` of `from` into the same place on `to` (all of it for `None`), row by row through both surfaces' own
    * memory. `to` is told first, so Skia copies it out from under a snapshot that may still be drawn; reading `from`
    * changes nothing, so its published snapshot is never copied.
    */
  private def copyAreas(from: Surface, to: Surface, areas: Option[List[DeviceArea]]): Long =
    val whole  = DeviceArea(0, 0, to.getWidth, to.getHeight)
    val within = areas.fold(List(whole))(listed => RowBands.of(listed.map(DeviceAreas.intersect(_, whole))).areas)
    to.notifyContentWillChange(ContentChangeMode.RETAIN)
    val source = Pixmap()
    val target = Pixmap()
    try
      if from.peekPixels(source) && to.peekPixels(target) && source.getRowBytes == target.getRowBytes then
        val rowBytes = source.getRowBytes
        val read     = BufferUtil.INSTANCE.getByteBufferFromPointer(source.getAddr, rowBytes * from.getHeight)
        val write    = BufferUtil.INSTANCE.getByteBufferFromPointer(target.getAddr, rowBytes * to.getHeight)
        val pixel    = source.getInfo.getBytesPerPixel
        within.foreach { area =>
          (area.top until area.top + area.height).foreach { y =>
            val offset = y * rowBytes + area.left * pixel
            val _      = write.put(offset, read, offset, area.width * pixel)
          }
        }
        within.map(area => area.width.toLong * area.height).sum
      else
        val snapshot = from.makeImageSnapshot()
        try to.getCanvas.drawImage(snapshot, 0f, 0f, RasterCopy)
        finally snapshot.close()
        whole.width.toLong * whole.height
    finally
      source.close()
      target.close()

  private val RasterCopy: Paint =
    val paint = Paint()
    paint.setBlendMode(BlendMode.SRC)
    paint
