package com.serenity.perf

import com.serenity.SkiaFrames
import com.serenity.state.manager.RenderCaches
import com.serenity.testkit.{ArgbPixels, TestMeasure}
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.renderer.{FontSpec, RenderSurface, ScreenIdentity, SurfaceSizing}
import com.serenity.ui.skia.SkiaTestFonts

/** An image a Skia surface persists into, with caches that resolve the fallback test font, which Skia's font manager
  * does not hold.
  */
final class SkiaFallbackFrame(
    metrics: CellMetrics,
    font: FontSpec,
    logicalWidthPx: Int,
    logicalHeightPx: Int,
    scale: Double
):
  val caches: RenderCaches = TestMeasure.renderCaches()

  require(
    SkiaTestFonts.install(caches.backendCaches, SkiaFallbackFrame.FontResource).isRight,
    s"the fallback test font ${SkiaFallbackFrame.FontResource} did not install"
  )

  private val frame = SkiaFrames.newFrame(
    SurfaceSizing.deviceImageDimension(logicalWidthPx, scale),
    SurfaceSizing.deviceImageDimension(logicalHeightPx, scale)
  )

  def surface(screen: ScreenIdentity): RenderSurface =
    SkiaFrames.surfaceOver(
      frame,
      metrics,
      font,
      logicalWidthPx,
      logicalHeightPx,
      scale,
      persists = true,
      caches,
      Some(screen)
    )

  def pixels: ArgbPixels = frame.pixels

object SkiaFallbackFrame:
  val FontResource = "/fonts/SerenityFallbackTest.ttf"
