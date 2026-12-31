package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import com.serenity.testkit.TestFontSpecs
import com.serenity.text.AllocationProbe
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.renderer.StyledFontCache
import org.jetbrains.skia.Surface
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A list row draws each of its lines under its own translation and each part of a line as its own run, so what one
  * translation or one run asks of the heap is paid many times a frame.
  */
class SkiaRenderSurfaceAllocationSpec extends AnyFlatSpec with Matchers:

  private val metrics = CellMetrics(charWidth = 7, lineHeight = 13, ascent = 10)

  private def surface(): SkiaRenderSurface =
    SkiaRenderSurface.retaining(
      Surface.Companion.makeRasterN32Premul(420, 260),
      metrics,
      TestFontSpecs.logical("Monospaced", 12),
      210,
      130,
      2.0,
      SkiaTextCaches.fresh(),
      StyledFontCache()
    )

  "A pixel translation" should "ask nothing of the heap" in {
    val s = surface()

    AllocationProbe.allocatedBytes(s.pixels.withPixelTranslation(1.5, 2.25)(())).foreach(_ shouldBe 0L)
  }

  "A run of narrow text drawn in the font's own spacing" should "ask no more of the heap than one drawn on the grid" in {
    val s = surface()
    // Spacing is switched on outside the probe, so both sides measure the one draw and nothing else: a wrapper counted
    // on one side only differs by whether the JIT has removed its closure yet, which made this flaky (#3370).
    def drawn(): Option[Long] = AllocationProbe.allocatedBytes(s.putString(1, 2, "hello world"))
    val onGrid                = drawn()
    val spacing               = AtomicReference(Option.empty[Long])
    s.text.withFontSpacing(spacing.set(drawn()))

    onGrid.zip(spacing.get()).foreach((grid, spaced) => spaced should be <= grid)
  }
