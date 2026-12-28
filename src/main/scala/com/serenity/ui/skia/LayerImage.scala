package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.ui.renderer.DeviceArea
import org.jetbrains.skia.{BlendMode, Canvas, Image, Paint, Rect, SamplingMode}

/** A frame's pixels as parts of images as wide as the window, side by side: of one image of all of it, of those of the
  * rows changed since, and of either moved to where a scroll took them. The GPU keeps a texture for each image it has
  * drawn, so one a frame shares with the last costs it no upload (#2489).
  */
final private[ui] class LayerImage(val tiles: Vector[LayerImage.Tile]):

  /** The images the tiles are parts of. */
  val bands: Vector[LayerImage.Band] = tiles.map(_.band).distinct

  def draw(canvas: Canvas): Unit = tiles.foreach(_.draw(canvas))

  def close(): Unit = bands.foreach(_.release())

private[ui] object LayerImage:

  /** Blended, a pixel no frame has painted would show the one it covers. */
  private val Replacing: Paint =
    val paint = Paint()
    paint.setBlendMode(BlendMode.SRC)
    paint

  def whole(image: Image): LayerImage = LayerImage(Vector(Tile.of(Band(image, 0))))

  /** Belongs to whoever made it and to every frame that shares it, and closes its image once the last of them lets go.
    * `topPx` is the window's row it was taken from.
    */
  final class Band(val image: Image, val topPx: Int):
    private val holders = new AtomicInteger(1)

    val area: DeviceArea = DeviceArea(0, topPx, image.getWidth, image.getHeight)

    def share(): Band =
      val _ = holders.incrementAndGet()
      this

    def release(): Unit = if holders.decrementAndGet() == 0 then image.close()

  /** The part of `band` shown at `area` of the window, `movedPx` rows below where it was taken from. */
  final case class Tile(band: Band, area: DeviceArea, movedPx: Int):

    /** The window's row the first row of the image is at, or would be if it were shown. */
    def imageTopPx: Int = band.topPx + movedPx

    def draw(canvas: Canvas): Unit =
      val top = (area.top - imageTopPx).toFloat
      val from =
        Rect.Companion.makeXYWH(area.left.toFloat, top, area.width.toFloat, area.height.toFloat)
      val to =
        Rect.Companion.makeXYWH(area.left.toFloat, area.top.toFloat, area.width.toFloat, area.height.toFloat)
      val _ = canvas.drawImageRect(band.image, from, to, SamplingMode.Companion.getDEFAULT, Replacing, true)

  object Tile:

    def of(band: Band): Tile = Tile(band, band.area, 0)

  /** What is shown once the rows of `move` are where it took them, in a window of `whole`. Every source row is as it
    * was before the move, and one that would land outside the window is dropped, as [[PixelMove]] has it.
    */
  def moved(tiles: Vector[Tile], move: RasterCopyPlan.Move, whole: DeviceArea): Vector[Tile] =
    val source = DeviceAreas.shifted(landing(move, whole), -move.dyPx)
    val taken = tiles.flatMap { tile =>
      val part = DeviceAreas.intersect(tile.area, source)
      Option.unless(part.isEmpty)(
        tile.copy(area = DeviceAreas.shifted(part, move.dyPx), movedPx = tile.movedPx + move.dyPx)
      )
    }
    without(tiles, landing(move, whole)) ++ taken

  /** Where in the window the rows of `move` end up. */
  def landing(move: RasterCopyPlan.Move, whole: DeviceArea): DeviceArea =
    DeviceAreas.intersect(DeviceAreas.shifted(DeviceAreas.intersect(move.area, whole), move.dyPx), whole)

  /** `tiles` where they lie outside `gone`. */
  def without(tiles: Vector[Tile], gone: DeviceArea): Vector[Tile] =
    tiles.flatMap(tile => DeviceAreas.subtract(List(tile.area), List(gone)).map(part => tile.copy(area = part)))
