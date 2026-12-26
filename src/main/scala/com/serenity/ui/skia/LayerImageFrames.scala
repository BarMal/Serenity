package com.serenity.ui.skia

import java.lang.foreign.MemorySegment
import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.renderer.DeviceArea
import org.jetbrains.skia.impl.BufferUtil
import org.jetbrains.skia.{IRect, Pixmap, Surface}

/** The raster surface a window's layer paints its image frames on, and the images of its row bands as last published. A
  * frame gives the layer a new image only of the bands whose pixels it changed: each new image is a texture to upload,
  * and one of the whole window at 2x took longer than everything else a typed key does on the GPU (#2489).
  *
  * The images are copies, so the event thread can draw a frame while the next one is painted.
  *
  * Kept apart from the raster arm's [[RasterFrames]], which also remembers the images it copied into, which a window
  * that falls back to the raster arm must not inherit.
  */
final private[skia] class LayerImageFrames(bandRows: Int = LayerImageFrames.BandRows):
  import LayerImageFrames.*

  private val state = new AtomicReference(State.empty)

  private[skia] val phases = new PresentPhases

  /** The surface for a frame of `widthPx` x `heightPx` device pixels, holding what the last frame left on it. */
  def surfaceFor(widthPx: Int, heightPx: Int, scale: Double): Surface =
    val current = state.get()
    current.held.filter(_.fits(widthPx, heightPx, scale)) match
      case Some(held) =>
        state.set(current.copy(open = true, abandoned = current.open || current.abandoned))
        held.surface
      case None =>
        current.held.foreach(_.surface.close())
        current.bands.foreach(_.release())
        val held =
          Held(Surface.Companion.makeRaster(RasterFrames.frameInfo(widthPx, heightPx)), widthPx, heightPx, scale)
        state.set(State.empty.copy(held = Some(held), open = true))
        held.surface

  /** Ends the frame [[surfaceFor]] opened. `changed` is every device area the frame may have changed, rows it moved
    * included, or `None` if that is not known.
    */
  def presented(changed: Option[List[DeviceArea]]): LayerImage =
    val current = state.get()
    current.held.fold(LayerImage(Vector.empty)) { held =>
      val known = changed.filterNot(_ => current.abandoned || current.bands.isEmpty)
      val bands = phases.timed(PresentPhase.CopyOut) {
        known.fold(everyBand(held))(areas => withChanges(held, current.bands, areas))
      }
      current.bands.zip(bands).foreach((before, after) => if before ne after then before.release())
      val copied =
        bands.filterNot(current.bands.contains).map(_.image).map(image => image.getWidth.toLong * image.getHeight)
      state.set(current.copy(bands = bands, open = false, abandoned = false, copiedPixels = copied.sum))
      LayerImage(bands.map(_.share()))
    }

  /** Names the surface's run of kept pixels, for the renderer to key what it knows about them by: a new one once the
    * surface starts blank.
    */
  def content: AnyRef = state.get().content

  /** How many device pixels the last presented frame copied into images of its own. */
  def copiedPixels: Long = state.get().copiedPixels

  private def everyBand(held: Held): Vector[LayerImage.Band] =
    (0 until held.heightPx by bandRows).map(copyOf(held, _)).toVector

  private def copyOf(held: Held, topPx: Int): LayerImage.Band =
    val rows = IRect.makeLTRB(0, topPx, held.widthPx, (topPx + bandRows).min(held.heightPx))
    LayerImage.Band(held.surface.makeImageSnapshot(rows), topPx)

  /** What a frame says it changed is generous: its clear repaints background over background in columns as tall as the
    * window. So a band is compared where the frame reached it, and copied only if a pixel there differs.
    */
  private def withChanges(
    held: Held,
    bands: Vector[LayerImage.Band],
    areas: List[DeviceArea]
  ): Vector[LayerImage.Band] =
    val whole  = DeviceArea(0, 0, held.widthPx, held.heightPx)
    val inside = areas.map(DeviceAreas.intersect(_, whole)).filter(area => area.width > 0 && area.height > 0)
    withPixels(held.surface.peekPixels(_)) { painted =>
      bands.map { band =>
        val reached = inside
          .map(DeviceAreas.intersect(_, DeviceArea(0, band.topPx, held.widthPx, bandRows)))
          .filter(_.height > 0)
        if reached.isEmpty || unchanged(painted, band, reached) then band else copyOf(held, band.topPx)
      }
    }.getOrElse(everyBand(held))

  private def unchanged(painted: Pixels, band: LayerImage.Band, areas: List[DeviceArea]): Boolean =
    withPixels(band.image.peekPixels(_)) { published =>
      areas.forall { area =>
        (area.top until area.top + area.height).forall { row =>
          painted.sameRow(row, published, row - band.topPx, area.left, area.width)
        }
      }
    }.contains(true)

object LayerImageFrames:

  /** How many painted areas a frame's bands are compared in one by one, rather than as the runs of rows they reach. */
  private[skia] val ComparedAreas = 128

  /** The rows of one band, about two lines of text at 2x: a typed key changes a line or two. */
  private[skia] val BandRows = 64

  final private case class Held(surface: Surface, widthPx: Int, heightPx: Int, scale: Double):
    def fits(width: Int, height: Int, at: Double): Boolean = widthPx == width && heightPx == height && scale == at

  /** `bands` are the images of the last published frame. `open` is set while a frame is being painted, and `abandoned`
    * once one was opened and never presented, so that what the surface holds beyond `bands` is not known.
    */
  final private case class State(
      held: Option[Held],
      bands: Vector[LayerImage.Band],
      open: Boolean,
      abandoned: Boolean,
      copiedPixels: Long,
      content: Content
  )

  /** The identity of one run of frames that kept each other's pixels. */
  final private class Content

  private object State:
    def empty: State =
      State(None, Vector.empty, open = false, abandoned = false, copiedPixels = 0L, content = new Content)

  final private class Pixels(memory: MemorySegment, rowBytes: Long, pixelBytes: Long):

    def sameRow(row: Int, other: Pixels, otherRow: Int, left: Int, width: Int): Boolean =
      val from      = row * rowBytes + left * pixelBytes
      val otherFrom = other.start(otherRow, left)
      val bytes     = width * pixelBytes
      MemorySegment.mismatch(memory, from, from + bytes, other.segment, otherFrom, otherFrom + bytes) == -1L

    private def start(row: Int, left: Int): Long = row * rowBytes + left * pixelBytes
    private def segment: MemorySegment           = memory

  /** Gives `use` the memory `peek` finds, or nothing where the pixels are not in memory. */
  private def withPixels[A](peek: Pixmap => Boolean)(use: Pixels => A): Option[A] =
    val pixmap = Pixmap()
    try
      Option.when(peek(pixmap)) {
        val rowBytes = pixmap.getRowBytes
        val info     = pixmap.getInfo
        val memory   = BufferUtil.INSTANCE.getByteBufferFromPointer(pixmap.getAddr, rowBytes * info.getHeight)
        use(Pixels(MemorySegment.ofBuffer(memory), rowBytes.toLong, info.getBytesPerPixel.toLong))
      }
    finally pixmap.close()
