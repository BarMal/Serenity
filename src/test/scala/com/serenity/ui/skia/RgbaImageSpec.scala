package com.serenity.ui.skia

import org.jetbrains.skia.{ColorAlphaType, ColorType, EncodedImageFormat, Image, ImageInfo}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RgbaImageSpec extends AnyFlatSpec with Matchers:

  private def png(width: Int, height: Int, rgba: Array[Byte]): Array[Byte] =
    val image = Image.Companion.makeRaster(
      ImageInfo(width, height, ColorType.RGBA_8888, ColorAlphaType.UNPREMUL),
      rgba,
      width * 4
    )
    try
      val data = image.encodeToData(EncodedImageFormat.PNG, 100, 0)
      try data.getBytes
      finally data.close()
    finally image.close()

  "A PNG" should "decode to its pixels as red, green, blue and alpha bytes, with alpha not multiplied in" in {
    val pixels = Array[Byte](-1, 0, 0, -1, 0, 0, -1, -128)
    val image  = RgbaImage.decode(png(2, 1, pixels)).fold(fail(_), identity)
    (image.width, image.height) shouldBe (2, 1)
    image.rgba.toSeq shouldBe pixels.toSeq
  }

  it should "say why bytes that are not an image cannot be decoded" in {
    RgbaImage.decode("not a png".getBytes("UTF-8")) shouldBe a[Left[?, ?]]
  }

  "The application's icon" should "decode at 256 pixels square" in {
    val image = RgbaImage.applicationIcon.fold(fail(_), identity)
    (image.width, image.height, image.rgba.length) shouldBe (256, 256, 256 * 256 * 4)
  }
