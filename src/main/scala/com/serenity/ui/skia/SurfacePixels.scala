package com.serenity.ui.skia

import java.lang.foreign.MemorySegment

import com.serenity.ui.renderer.DeviceArea
import org.jetbrains.skia.impl.BufferUtil
import org.jetbrains.skia.{Pixmap, Surface}

/** Compares a raster surface with an image published from it, in their own memory. */
private[skia] object SurfacePixels:

  /** Whether every pixel of `areas`, given in the window's rows, is on `surface` as `shown` has it. Pixels that cannot
    * be read are taken to differ.
    */
  def same(surface: Surface, shown: Vector[LayerImage.Tile], areas: List[DeviceArea]): Boolean =
    withPixels(surface.peekPixels(_)) { painted =>
      shown.forall { tile =>
        val parts = DeviceAreas.inside(tile.area, areas)
        parts.isEmpty || withPixels(tile.band.image.peekPixels(_))(published =>
          parts.forall(part =>
            (part.top until part.top + part.height)
              .forall(row => painted.sameRow(row, published, row - tile.imageTopPx, part.left, part.width))
          )
        ).contains(true)
      }
    }.contains(true)

  final private class Pixels(memory: MemorySegment, rowBytes: Long, pixelBytes: Long):

    def sameRow(row: Int, other: Pixels, otherRow: Int, left: Int, width: Int): Boolean =
      other.sameBytes(otherRow, left, memory, startOf(row, left), width * pixelBytes)

    private def sameBytes(row: Int, left: Int, others: MemorySegment, from: Long, bytes: Long): Boolean =
      val start = startOf(row, left)
      MemorySegment.mismatch(memory, start, start + bytes, others, from, from + bytes) == -1L

    private def startOf(row: Int, left: Int): Long = row * rowBytes + left * pixelBytes

  private def withPixels[A](peek: Pixmap => Boolean)(use: Pixels => A): Option[A] =
    val pixmap = Pixmap()
    try
      Option.when(peek(pixmap)) {
        val info   = pixmap.getInfo
        val memory = BufferUtil.INSTANCE.getByteBufferFromPointer(pixmap.getAddr, pixmap.getRowBytes * info.getHeight)
        use(Pixels(MemorySegment.ofBuffer(memory), pixmap.getRowBytes.toLong, info.getBytesPerPixel.toLong))
      }
    finally pixmap.close()
