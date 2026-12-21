package com.serenity.ui.skia

import com.serenity.ui.layout.PixelRect
import com.serenity.ui.renderer.{DeviceArea, LiftedPixels, PixelLifting}
import org.jetbrains.skia.{Bitmap, BlendMode, IRect, Image, ImageInfo, Paint, Pixmap, Surface}

/** A rect of a raster `Surface` as it was lifted, in device pixels. */
final private[skia] case class SkiaLiftedPixels(area: DeviceArea, bitmap: Bitmap) extends LiftedPixels

/** A rect of a GPU `Surface` as it was lifted, in device pixels: a snapshot that stays on the GPU. */
final private[skia] case class SkiaLiftedSnapshot(area: DeviceArea, image: Image) extends LiftedPixels

/** Lifts pixels off a `Surface` that keeps them from frame to frame, and puts them back. `onRestored` is told where it
  * has written to the surface, so the surface can forget which of its pixels it knows to be clean and note what the
  * frame painted.
  *
  * A raster surface's pixels are copied into CPU storage. A GPU surface's are kept as a snapshot and drawn back:
  * reading them into CPU memory would make the GPU finish the frame so far before the frame could go on.
  */
final private[skia] class SkiaPixelLifting(
    surface: Surface,
    deviceScaleX: Double,
    deviceScaleY: Double,
    onRestored: DeviceArea => Unit
) extends PixelLifting:

  private lazy val holdsCpuPixels: Boolean =
    val pixels = Pixmap()
    try surface.peekPixels(pixels)
    finally pixels.close()

  private val restore =
    val paint = Paint()
    paint.setBlendMode(BlendMode.SRC)
    paint

  override def lift(area: PixelRect, spare: Option[LiftedPixels]): LiftedPixels =
    val device = DeviceArea.around(area, deviceScaleX, deviceScaleY, surface.getWidth, surface.getHeight)
    if holdsCpuPixels || device.isEmpty then liftedToCpu(device, spare)
    else
      spare.foreach { case SkiaLiftedSnapshot(_, image) => image.close(); case _ => () }
      SkiaLiftedSnapshot(
        device,
        surface.makeImageSnapshot(IRect.Companion.makeXYWH(device.left, device.top, device.width, device.height))
      )

  private def liftedToCpu(device: DeviceArea, spare: Option[LiftedPixels]): LiftedPixels =
    val bitmap = spare
      .collect {
        case SkiaLiftedPixels(held, storage) if held.width == device.width && held.height == device.height => storage
      }
      .getOrElse(allocated(device))
    if !device.isEmpty then require(surface.readPixels(bitmap, device.left, device.top), "cannot lift the pixels")
    SkiaLiftedPixels(device, bitmap)

  private def allocated(device: DeviceArea): Bitmap =
    val bitmap = Bitmap()
    if !device.isEmpty then
      require(
        bitmap.allocPixels(ImageInfo.Companion.makeN32Premul(device.width, device.height)),
        "cannot allocate the pixels to lift"
      )
    bitmap

  override def putBack(lifted: LiftedPixels): Unit = lifted match
    case SkiaLiftedPixels(device, bitmap) if !device.isEmpty =>
      onRestored(device)
      surface.writePixels(bitmap, device.left, device.top)
    case SkiaLiftedSnapshot(device, image) if !device.isEmpty =>
      onRestored(device)
      val canvas = surface.getCanvas
      val saved  = canvas.save()
      try
        val _ = canvas.resetMatrix()
        val _ = canvas.drawImage(image, device.left.toFloat, device.top.toFloat, restore)
      finally
        val _ = canvas.restoreToCount(saved)
    case _ => ()
