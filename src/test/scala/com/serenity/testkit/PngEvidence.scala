package com.serenity.testkit

import java.nio.file.{Files, Path}
import java.nio.{ByteBuffer, ByteOrder}

import org.jetbrains.skia.{Bitmap, ColorAlphaType, ColorType, EncodedImageFormat, Image, ImageInfo}

/** PNG files of a spec's frames, written and read through Skia. They are opaque: a pixel's colour bits are written as
  * held and its alpha dropped, as the RGB images written by ImageIO before them did.
  */
object PngEvidence:

  def write(path: Path, pixels: ArgbPixels): Unit =
    val _ = Files.write(path, encode(pixels))

  def read(path: Path): ArgbPixels = decode(Files.readAllBytes(path))

  def encode(pixels: ArgbPixels): Array[Byte] =
    val image =
      Image.Companion.makeRaster(info(pixels.widthPx, pixels.heightPx), bytesOf(pixels.argb), pixels.widthPx * 4)
    try
      val data = image.encodeToData(EncodedImageFormat.PNG, 100, 0)
      require(data != null, s"Skia could not encode a ${pixels.widthPx}x${pixels.heightPx} PNG")
      try data.getBytes
      finally data.close()
    finally image.close()

  def decode(png: Array[Byte]): ArgbPixels =
    val image = Image.Companion.makeFromEncoded(png)
    try
      val (width, height) = (image.getWidth, image.getHeight)
      val bitmap          = Bitmap()
      try
        require(bitmap.allocPixels(info(width, height)) && image.readPixels(bitmap), "Skia could not decode the PNG")
        ArgbPixels.adopting(width, height, intsOf(bitmap.readPixels(info(width, height), width * 4, 0, 0)))
      finally bitmap.close()
    finally image.close()

  // BGRA bytes in memory are little-endian 0xAARRGGBB ints.
  private def info(width: Int, height: Int): ImageInfo =
    ImageInfo(width, height, ColorType.BGRA_8888, ColorAlphaType.OPAQUE)

  private def bytesOf(argb: Array[Int]): Array[Byte] =
    val buffer = ByteBuffer.allocate(argb.length * 4).order(ByteOrder.LITTLE_ENDIAN)
    buffer.asIntBuffer().put(argb.map(_ | 0xff000000))
    buffer.array()

  private def intsOf(bytes: Array[Byte]): Array[Int] =
    val ints = new Array[Int](bytes.length / 4)
    ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN).asIntBuffer().get(ints)
    ints
