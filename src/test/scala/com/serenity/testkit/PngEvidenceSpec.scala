package com.serenity.testkit

import java.awt.image.BufferedImage
import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import javax.imageio.ImageIO

import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PngEvidenceSpec extends AnyFlatSpec with Matchers:

  // Opaque colours, a translucent premultiplied one and a transparent one, as a Skia read-back holds them.
  private val pixels = ArgbPixels(3, 2, Array(0xff336699, 0xff000000, 0xffffffff, 0x80402010, 0x00000000, 0xff0a0b0c))

  private def opaque(of: ArgbPixels): ArgbPixels =
    ArgbPixels(of.widthPx, of.heightPx, of.argb.map(_ | 0xff000000))

  /** What the evidence writers did before: the ints set into an RGB image, written by ImageIO. */
  private def awtPng(of: ArgbPixels): Array[Byte] =
    val image = new BufferedImage(of.widthPx, of.heightPx, BufferedImage.TYPE_INT_RGB)
    image.setRGB(0, 0, of.widthPx, of.heightPx, of.argb, 0, of.widthPx)
    val out = ByteArrayOutputStream()
    ImageIO.write(image, "png", out)
    out.toByteArray

  "A PNG written as evidence" should "read back as the same colours, opaque" in {
    PngEvidence.decode(PngEvidence.encode(pixels)) shouldBe opaque(pixels)
  }

  it should "show the colours an RGB image written by ImageIO showed" in {
    val ours   = ImageIO.read(ByteArrayInputStream(PngEvidence.encode(pixels)))
    val theirs = PngEvidence.decode(awtPng(pixels))
    val shown  = ArgbPixels(3, 2, ours.getRGB(0, 0, 3, 2, null, 0, 3))
    (shown, theirs) shouldBe ((opaque(pixels), opaque(pixels)))
  }

  it should "round-trip through a file" in {
    val read = TestTemp.within("png-evidence") { directory =>
      val path = directory.resolve("frame.png")
      PngEvidence.write(path, pixels)
      PngEvidence.read(path)
    }
    read shouldBe opaque(pixels)
  }

  it should "keep a frame's size when it is wider than tall and the reverse" in {
    val wide = ArgbPixels(5, 1, Array.fill(5)(0xff112233))
    val tall = ArgbPixels(1, 5, Array.fill(5)(0xff112233))
    (PngEvidence.decode(PngEvidence.encode(wide)), PngEvidence.decode(PngEvidence.encode(tall))) shouldBe ((wide, tall))
  }
