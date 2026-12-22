package com.serenity.ui.terminal

import java.awt.image.BufferedImage

import com.serenity.ui.renderer.FrameImage
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The Swing window shows a frame by wrapping its pixels, never by copying them: a frame is about 50 MB at 2x. */
class SwingFrameImageSpec extends AnyFlatSpec with Matchers:

  "The AWT image of a frame" should "share the frame's pixels both ways" in {
    val frame = FrameImage(4, 3, opaque = true)
    val image = SwingWindow.awtImage(frame)

    frame.argb(1 * 4 + 2) = 0xff102030
    image.getRGB(2, 1) shouldBe 0xff102030

    image.setRGB(3, 2, 0xff405060)
    frame.argb(2 * 4 + 3) & 0xffffff shouldBe 0x405060
  }

  it should "have the frame's size and the type a window blits without converting" in {
    val opaque = SwingWindow.awtImage(FrameImage(4, 3, opaque = true))
    (opaque.getWidth, opaque.getHeight, opaque.getType) shouldBe (4, 3, BufferedImage.TYPE_INT_RGB)

    SwingWindow.awtImage(FrameImage(4, 3, opaque = false)).getType shouldBe BufferedImage.TYPE_INT_ARGB_PRE
  }

  it should "ignore the alpha of an opaque frame, and read a translucent one as premultiplied" in {
    val opaque = FrameImage(1, 1, opaque = true)
    opaque.argb(0) = 0x00102030
    SwingWindow.awtImage(opaque).getRGB(0, 0) shouldBe 0xff102030

    val translucent = FrameImage(1, 1, opaque = false)
    translucent.argb(0) = 0x80800000
    SwingWindow.awtImage(translucent).getRGB(0, 0) shouldBe 0x80ff0000
  }
