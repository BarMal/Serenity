package com.serenity.ui.skia

import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.renderer.StyledFontCache
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a drawing nobody sees leaves behind: the shaped text it was made for, and nothing a frame on another thread
  * could be painting with.
  */
class ThrowawayDrawingSpec extends AnyFlatSpec with Matchers:

  private val font     = TestFontSpecs.logical("Monospaced", 12f).copy(ligatures = true)
  private val metrics  = TestMeasure.cellMetrics(font)
  private val viewport = ViewportSize(40, 4)

  private def drawIn(caches: SkiaTextCaches, colours: Int): Unit =
    ThrowawayDrawing.shaping(viewport, metrics, font, caches, StyledFontCache()) { surface =>
      (1 to colours).foreach { colour =>
        surface.setForegroundColor(RenderColor.fromArgb(0xff000000 | colour))
        surface.text.drawRunPx(0f, 0, 200f, metrics.lineHeight, metrics.ascent, "office -> waffle")
      }
    }

  "A throwaway drawing" should "leave the text it drew shaped for the next surface" in {
    val caches = SkiaTextCaches.fresh()

    drawIn(caches, colours = 1)
    val shaped = caches.shapedText.shapings
    drawIn(caches, colours = 1)

    shaped shouldBe 1L
    caches.shapedText.shapings shouldBe shaped
  }

  it should "close none of the ink shaders a frame may be painting with, however many colours it draws" in {
    val caches = SkiaTextCaches.fresh()
    val inUse  = caches.inks.shaderOf(0xffabcdef)

    drawIn(caches, colours = SkiaInkCache.DefaultLimit + 1)

    inUse.isClosed shouldBe false
    caches.inks.size shouldBe 1
  }
