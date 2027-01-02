package com.serenity.ui.skia

import com.serenity.text.AllocationProbe
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A list row draws each of its lines under its own translation and each part of a line as its own run, so what one
  * translation or one run asks of the heap is paid many times a frame.
  */
class SkiaRenderSurfaceAllocationSpec extends AnyFlatSpec with Matchers:

  private def surface(): SkiaRenderSurface = SkiaRenderSurfaceAllocationChild.surface()

  "A pixel translation" should "ask nothing of the heap" in {
    val s = surface()

    AllocationProbe.allocatedBytes(s.pixels.withPixelTranslation(1.5, 2.25)(())).foreach(_ shouldBe 0L)
  }

  "A run of narrow text drawn in the font's own spacing" should "ask no more of the heap than one drawn on the grid" in {
    SkiaRenderSurfaceAllocationChild.measured() match
      case Left(failure)   => fail(failure)
      case Right(measured) => measured.foreach((grid, spaced) => spaced should be <= grid)
  }
