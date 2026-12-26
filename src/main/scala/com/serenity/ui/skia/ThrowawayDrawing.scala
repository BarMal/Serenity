package com.serenity.ui.skia

import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.{FontSpec, StyledFontCache}
import org.jetbrains.skia.PictureRecorder

/** Drawing for what it leaves in the text caches: the draws are recorded into a picture nothing plays, so no pixel is
  * rasterised and nothing outlives the call but the fonts and the shaped text.
  */
object ThrowawayDrawing:

  /** Runs `draw` on a surface that shares `caches`' fonts and shaped text. It may run beside a frame using the same
    * caches, so it brings its own ink shaders: a full [[SkiaInkCache]] closes the ones it holds, which a frame on
    * another thread could be painting with.
    */
  def shaping(
    viewport: ViewportSize,
    metrics: CellMetrics,
    font: FontSpec,
    caches: SkiaTextCaches,
    styled: StyledFontCache
  )(
    draw: SkiaRenderSurface => Unit
  ): Unit =
    val widthPx  = metrics.toPixelX(viewport.width)
    val heightPx = metrics.toPixelY(viewport.height)
    val recorder = new PictureRecorder()
    try
      draw(
        SkiaRenderSurface.onCanvas(
          PictureRecording.begin(recorder, widthPx, heightPx),
          metrics,
          font,
          widthPx,
          heightPx,
          deviceScale = 1.0,
          caches.copy(inks = new SkiaInkCache(), squiggles = new SkiaSquiggleTiles()),
          styled
        )
      )
    finally recorder.close()
