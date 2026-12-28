package com.serenity.ui.skia

import scala.util.Using

import cats.syntax.all.*
import org.jetbrains.skia.{Bitmap, ColorAlphaType, ColorType, Image, ImageInfo}

/** Pixels as red, green, blue and alpha bytes, row by row, with alpha not multiplied in. */
final case class RgbaImage(width: Int, height: Int, rgba: IArray[Byte])

object RgbaImage:

  private val ApplicationIconResource = "/icons/serenity.png"

  /** Decoded by Skia, so a window that shows it loads no AWT. */
  def applicationIcon: Either[String, RgbaImage] =
    Option(getClass.getResourceAsStream(ApplicationIconResource))
      .toRight(s"$ApplicationIconResource is not on the class path")
      .flatMap(stream => Using(stream)(_.readAllBytes()).toEither.leftMap(_.toString))
      .flatMap(decode)

  def decode(encoded: Array[Byte]): Either[String, RgbaImage] =
    Either
      .catchNonFatal(Image.Companion.makeFromEncoded(encoded))
      .leftMap(failure => s"Skia could not decode the image: $failure")
      .flatMap(image =>
        try pixelsOf(image)
        finally image.close()
      )

  private def pixelsOf(image: Image): Either[String, RgbaImage] =
    val (width, height) = (image.getWidth, image.getHeight)
    val info            = ImageInfo(width, height, ColorType.RGBA_8888, ColorAlphaType.UNPREMUL)
    val bitmap          = Bitmap()
    try
      Option
        .when(bitmap.allocPixels(info) && image.readPixels(bitmap))(bitmap.readPixels(info, width * 4, 0, 0))
        .flatMap(Option(_))
        .map(bytes => RgbaImage(width, height, IArray.unsafeFromArray(bytes)))
        .toRight(s"Skia could not read the ${width}x$height image's pixels")
    finally bitmap.close()
