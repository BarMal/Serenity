package com.serenity.ui.skia

import java.awt.Font

import com.serenity.testkit.AwtFonts
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.renderer.{PanelOutlineDrawing, StyledFontCache, VerticalInk}
import org.jetbrains.skia.{Paint, Surface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How far a painted row's ink reaches up and down decides whether a frame must paint it again beside a redrawn row
  * (#2662), so the surface's answer may be larger than the ink but never smaller.
  */
class SkiaInkReachSpec extends AnyFlatSpec with Matchers:

  private val metrics = CellMetrics(charWidth = 7, lineHeight = 13, ascent = 10)
  private val awtFont = new Font(Font.MONOSPACED, Font.PLAIN, 12)
  private val caches  = SkiaTextCaches.fresh()
  private val width   = 200
  private val height  = 80
  private val ink     = RenderColor.fromRgba(20, 20, 20)

  private def surface(scale: Double = 2.0): SkiaRenderSurface =
    SkiaRenderSurface.retaining(
      Surface.Companion.makeRasterN32Premul(
        SkiaRenderSurface.deviceDimension(width, scale),
        SkiaRenderSurface.deviceDimension(height, scale)
      ),
      metrics,
      AwtFonts.spec(awtFont),
      width,
      height,
      scale,
      caches,
      StyledFontCache()
    )

  private def probe(render: SkiaRenderSurface): PanelOutlineDrawing =
    render.panelOutlines.getOrElse(fail("a Skia surface draws outlines"))

  /** Where Skia itself puts the ink of `text` in the surface's font, drawn on `baseline`. */
  private def glyphBox(text: String, baseline: Int): (Float, Float) =
    val box = caches.fonts.faceFor(AwtFonts.spec(awtFont)).font.measureText(text, new Paint())
    (baseline + box.getTop, baseline + box.getBottom)

  "Painting nothing" should "reach nowhere" in {
    probe(surface()).inkOf(()) shouldBe VerticalInk.Blank
  }

  "A fill" should "reach exactly its own rows of pixels" in {
    val render = surface()
    probe(render).inkOf(render.pixels.fillPixelRect(10, 20, 30, 5, ink)) shouldBe VerticalInk.Spanning(20, 25)
  }

  "A run of text" should "reach at least as far as its glyphs' ink, above and below the baseline" in {
    val render = surface()
    val text   = "│gjÅÉ"
    val reach = probe(render).inkOf {
      render.setForegroundColor(ink)
      render.text.drawRunPx(5f, 30, 100f, metrics.lineHeight, metrics.ascent, text)
    }
    val (inkTop, inkBottom) = glyphBox(text, 30 + metrics.ascent)
    reach match
      case VerticalInk.Spanning(top, bottom) =>
        top should be <= inkTop.toDouble
        bottom should be >= inkBottom.toDouble
        bottom should be > (30 + metrics.ascent).toDouble
      case other => fail(s"a run in a face Skia measured reaches somewhere, not $other")
  }

  "A cell of text" should "reach at least as far as its glyph's ink" in {
    val render = surface()
    val reach = probe(render).inkOf {
      render.setForegroundColor(ink)
      render.putString(1, 2, "│")
    }
    val (_, inkBottom) = glyphBox("│", metrics.toPixelY(2) + metrics.ascent)
    reach match
      case VerticalInk.Spanning(_, bottom) => bottom should be >= inkBottom.toDouble
      case other                           => fail(s"a cell in a face Skia measured reaches somewhere, not $other")
  }

  "A probe inside another" should "tell the outer one what it found" in {
    val render = surface()
    val outer = probe(render).inkOf {
      render.pixels.fillPixelRect(0, 40, 10, 2, ink)
      val inner = probe(render).inkOf(render.pixels.fillPixelRect(0, 10, 10, 2, ink))
      inner shouldBe VerticalInk.Spanning(10, 12)
    }
    outer shouldBe VerticalInk.Spanning(10, 42)
  }

  "A fill while nothing is probing" should "be drawn as before and reach no later probe" in {
    val render = surface()
    render.pixels.fillPixelRect(0, 0, 10, 70, ink)
    probe(render).inkOf(render.pixels.fillPixelRect(0, 30, 10, 1, ink)) shouldBe VerticalInk.Spanning(30, 31)
  }
