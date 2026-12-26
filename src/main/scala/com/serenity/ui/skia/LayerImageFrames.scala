package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.renderer.DeviceArea
import org.jetbrains.skia.impl.BufferUtil
import org.jetbrains.skia.{BlendMode, ContentChangeMode, IRect, Paint, Pixmap, Surface}

/** What a window's layer is given for each image frame, and the two raster surfaces the frames are painted on (#2489).
  *
  * Every image that is new to the layer is a texture to upload, and one of the whole window at 2x took longer than
  * everything else a typed key does on the GPU. So a frame that changed few rows is the last whole image with the bands
  * of rows changed since drawn over it, and only the bands it changed itself are new. The bands are copies, so such
  * frames go on painting one surface.
  *
  * A frame that changed most rows is published whole, as a snapshot, which copies nothing until its surface is painted
  * again: Skia then copies all of it first, 0.4 ms at 1024x736 and 3 to 8 ms at 3000x2000. So the next frame paints the
  * other surface, once it has copied in what that one lacks. If the event thread still holds that surface's old
  * snapshot, Skia's own copy still runs: only the saving depends on timing, never the pixels.
  *
  * Kept apart from the raster arm's [[RasterFrames]], which also remembers the images it copied into, which a window
  * that falls back to the raster arm must not inherit.
  */
final private[skia] class LayerImageFrames(bandRows: Int = LayerImageFrames.BandRows):
  import LayerImageFrames.*

  private val state = new AtomicReference(State.empty)

  private[skia] val phases = new PresentPhases

  /** The surface for a frame of `widthPx` x `heightPx` device pixels, holding what the last presented frame showed. A
    * frame that was opened and never presented hands out the same surface again, as it was left.
    */
  def surfaceFor(widthPx: Int, heightPx: Int, scale: Double): Surface =
    val current                   = state.get()
    def fits(held: Held): Boolean = held.fits(widthPx, heightPx, scale)
    current.painting.filter(fits) match
      case Some(open) =>
        state.set(current.copy(abandoned = true))
        open.surface
      case None =>
        current.latest.filter(fits) match
          case Some(latest) =>
            state.set(current.copy(latest = None, painting = Some(latest), copiedPixels = 0L))
            latest.surface
          case None =>
            current.base.filter(base => fits(base.held)) match
              case Some(base) => besides(base, current)
              case None       => blank(current, widthPx, heightPx, scale)

  private def besides(base: Base, current: State): Surface =
    val from   = base.held
    val target = current.spare.getOrElse(Held.blank(from.widthPx, from.heightPx, from.scale))
    val copied = current.spare.fold(copyAreas(from.surface, target.surface, None))(_ =>
      catchUp(from.surface, target.surface, current.behind)
    )
    state.set(current.copy(spare = None, behind = None, painting = Some(target), copiedPixels = copied))
    target.surface

  private def blank(current: State, widthPx: Int, heightPx: Int, scale: Double): Surface =
    current.surfaces.foreach(_.close())
    current.published.foreach(_.release())
    val fresh = Held.blank(widthPx, heightPx, scale)
    state.set(State.empty.copy(painting = Some(fresh)))
    fresh.surface

  /** Ends the frame [[surfaceFor]] opened and gives what the layer shows for it. `changed` is every device area the
    * frame may have changed besides the rows it moved, `None` if that is not known; `moves` are those, moved before it
    * painted, and `writes` what it painted after them (`None` if not known), as [[RasterCopyPlan.Filled]] has them.
    */
  def presented(
    changed: Option[List[DeviceArea]],
    moves: List[RasterCopyPlan.Move] = Nil,
    writes: Option[List[DeviceArea]] = None
  ): LayerImage =
    val current = state.get()
    current.painting.fold(LayerImage(Vector.empty)) { painted =>
      val missed  = Missed(changed.filterNot(_ => current.abandoned), moves, writes)
      val overlay = current.base.flatMap(base => changedBands(painted, base, current.bands, missed))
      val next    = overlay.fold(whole(current, painted, missed))(fresh => banded(current, painted, fresh))
      state.set(next.copy(painting = None, abandoned = false))
      LayerImage(next.published.map(_.share()))
    }

  private def whole(current: State, painted: Held, missed: Missed): State =
    current.published.foreach(_.release())
    current.copy(
      base = Some(Base(painted, LayerImage.Band(painted.surface.makeImageSnapshot(), 0))),
      bands = Map.empty,
      spare = current.base.map(_.held),
      behind = if current.drifted.isEmpty then Some(missed) else missed.touched.map(Missed.copied(_, current.drifted)),
      drifted = Nil,
      latest = None
    )

  private def banded(current: State, painted: Held, fresh: List[LayerImage.Band]): State =
    fresh.flatMap(band => current.bands.get(band.topPx)).foreach(_.release())
    current.copy(
      bands = current.bands ++ fresh.map(band => band.topPx -> band),
      drifted = fresh.map(_.area) ++ current.drifted.filterNot(area => fresh.exists(_.topPx == area.top)),
      latest = Some(painted)
    )

  /** New images of the bands whose pixels differ from those shown, or `None` once most of the window does.
    *
    * What a frame says it changed is generous: its clear repaints background over background in columns as tall as the
    * window. So a band is compared where the frame reached it. A frame that moved most rows, as a scroll does, is not
    * worth comparing.
    */
  private def changedBands(
    painted: Held,
    base: Base,
    bands: Map[Int, LayerImage.Band],
    frame: Missed
  ): Option[List[LayerImage.Band]] =
    val rows = (0 until painted.heightPx by bandRows).toList
      .map(top => DeviceArea(0, top, painted.widthPx, bandRows.min(painted.heightPx - top)))
    def within(band: DeviceArea, areas: List[DeviceArea]): List[DeviceArea] =
      areas.map(DeviceAreas.intersect(_, band)).filterNot(_.isEmpty)
    def few(some: List[DeviceArea]): Boolean = some.size * 4 <= rows.size * 3
    for
      areas <- frame.touched
      if few(rows.filter(within(_, frame.moved).nonEmpty))
      changed = rows.filter { band =>
        val reached = within(band, areas)
        reached.nonEmpty && !SurfacePixels.same(painted.surface, bands.getOrElse(band.top, base.image), reached)
      }
      if few(changed)
    yield changed.map { band =>
      val copied = IRect.makeXYWH(band.left, band.top, band.width, band.height)
      LayerImage.Band(painted.surface.makeImageSnapshot(copied), band.top)
    }

  /** Names the run of frames that kept each other's pixels, for the renderer to key what it knows about them by: the
    * same object whichever surface a frame paints, and a new one once both start blank.
    */
  def content: AnyRef = state.get().content

  /** How many device pixels the last surface handed out had to copy from the other one. */
  def copiedPixels: Long = state.get().copiedPixels

object LayerImageFrames:

  /** How many changed areas a frame's copy is planned over exactly before it falls back to row bands. A typing frame
    * names a few dozen once covered paint is left out; an exact plan over hundreds cost more than its copy (#2947).
    */
  private[skia] val ExactPlanAreas = 128

  final private case class Held(surface: Surface, widthPx: Int, heightPx: Int, scale: Double):
    def fits(width: Int, height: Int, at: Double): Boolean = widthPx == width && heightPx == height && scale == at

  private object Held:
    def blank(widthPx: Int, heightPx: Int, scale: Double): Held =
      Held(Surface.Companion.makeRaster(RasterFrames.frameInfo(widthPx, heightPx)), widthPx, heightPx, scale)

  /** The rows of one band, about two lines of text at 2x: a typed key changes a line or two. */
  private[skia] val BandRows = 64

  /** What a frame did: what it changed, the rows it moved, and what it painted after moving them. */
  final private case class Missed(
      changed: Option[List[DeviceArea]],
      moves: List[RasterCopyPlan.Move],
      writes: Option[List[DeviceArea]]
  ):
    /** The rows it moved, where they came from and where they went. */
    def moved: List[DeviceArea] =
      moves.flatMap(move => List(move.area, DeviceAreas.shifted(move.area, move.dyPx)))

    def touched: Option[List[DeviceArea]] = changed.map(_ ++ moved)

  private object Missed:
    /** A frame's areas together with those of the frames before it, whose moves can no longer be followed. */
    def copied(touched: List[DeviceArea], before: List[DeviceArea]): Missed = Missed(Some(before ++ touched), Nil, None)

  /** The last frame published whole, and the surface it is a snapshot of, which is left alone while it is shown. */
  final private case class Base(held: Held, image: LayerImage.Band)

  /** `bands`, by their top row, are drawn over `base`, and `drifted` are the areas where they differ from it. `latest`
    * is the surface that holds what is shown, once a frame was published as bands; until then the next one paints on
    * `spare`, behind `base` by `behind` (`None`: by everything). `painting` is the one a frame has open, which an
    * abandoned frame left as it was.
    */
  final private case class State(
      base: Option[Base],
      bands: Map[Int, LayerImage.Band],
      drifted: List[DeviceArea],
      latest: Option[Held],
      spare: Option[Held],
      behind: Option[Missed],
      painting: Option[Held],
      abandoned: Boolean,
      copiedPixels: Long,
      content: Content
  ):
    def surfaces: List[Surface] = (base.map(_.held).toList ++ latest ++ spare ++ painting).map(_.surface).distinct

    def published: Vector[LayerImage.Band] = base.map(_.image).toVector ++ bands.values

  /** The identity of one run of frames on surfaces that kept each other's pixels. */
  final private class Content

  private object State:
    def empty: State =
      State(None, Map.empty, Nil, None, None, None, None, abandoned = false, copiedPixels = 0L, content = new Content)

  /** Brings `to`, a frame behind `from`, up to it. A frame that moved rows has `to` move its own the same way and copy
    * only what the frame changed besides, as the raster arm's image does ([[RasterCopyPlan.missedOne]]); any other
    * frame, or one whose paint after the move is not known, has everything it touched copied.
    */
  private def catchUp(from: Surface, to: Surface, behind: Option[Missed]): Long =
    val whole = DeviceArea(0, 0, to.getWidth, to.getHeight)
    val plan =
      behind.flatMap(frame =>
        RasterCopyPlan.missedOne(RasterCopyPlan.Filled(to, frame.changed, frame.moves, frame.writes), whole)
      )
    plan.fold(copyAreas(from, to, behind.flatMap(_.touched))) { followed =>
      followed.shifts.foreach(move => PixelMove.inPlace(to, move.area, move.dyPx))
      copyListed(from, to, followed.copies)
    }

  /** Copies `areas` of `from` into the same place on `to` (all of it for `None`), row by row through both surfaces' own
    * memory. `to` is told first, so Skia copies it out from under a snapshot that may still be drawn; reading `from`
    * changes nothing, so its published snapshot is never copied.
    *
    * Up to [[ExactPlanAreas]] areas are merged exactly. Row bands, one area per run of rows the areas reach, are what a
    * plan over hundreds of them could afford (#2947), but a typing frame's clear leaves columns as tall as the window,
    * and the band they make is the whole surface (#2489).
    */
  private def copyAreas(from: Surface, to: Surface, areas: Option[List[DeviceArea]]): Long =
    val whole = DeviceArea(0, 0, to.getWidth, to.getHeight)
    val planned = areas.fold(List(whole)) { listed =>
      val inside = listed.map(DeviceAreas.intersect(_, whole))
      if inside.size <= ExactPlanAreas then RasterCopyPlan.disjoint(inside) else RowBands.of(inside).areas
    }
    copyListed(from, to, planned)

  /** Copies `within`, areas that share no pixel and lie inside `to`, as [[copyAreas]] does. */
  private def copyListed(from: Surface, to: Surface, within: List[DeviceArea]): Long =
    val whole = DeviceArea(0, 0, to.getWidth, to.getHeight)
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
