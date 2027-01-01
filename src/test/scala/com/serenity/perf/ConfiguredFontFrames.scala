package com.serenity.perf

import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, TypographyRole}
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.{FramePixels, SkiaFrames}

/** A laptop-sized frame drawn in the fonts `state` configures, the ones layout measures with, so a floating surface
  * sits on the text exactly as it does in the app. [[LaptopFrameBenchmarks.renderedFrame]] draws in fixed test fonts
  * for comparable rows, and a surface laid out from the configured fonts can look misplaced in its pixels: use this for
  * a screenshot meant to show where things are.
  */
private[perf] object ConfiguredFontFrames:

  def render(state: AppState, caches: RenderCaches, image: FramePixels, cursorVisible: Boolean = true): FramePixels =
    val fonts   = state.persisted.config.editorConfig.fontConfig
    val code    = FontLoader.previewSpecForRole(fonts, TypographyRole.Code)
    val prose   = FontLoader.previewSpecForRole(fonts, TypographyRole.Prose)
    val metrics = TestMeasure.cellMetrics(code)
    val surface = SkiaFrames.surfaceOver(
      image,
      metrics,
      code,
      LaptopFrameBenchmarks.LogicalWidthPx,
      LaptopFrameBenchmarks.LogicalHeightPx,
      LaptopFrameBenchmarks.DeviceScale,
      persists = false,
      caches
    )
    RendererEntryPoints.render(
      state,
      cursorVisible,
      surface,
      viewportFor(state),
      code,
      prose,
      metrics,
      None,
      caches
    )
    image

  /** The cells a laptop frame holds in the configured code font. */
  def viewportFor(state: AppState): ViewportSize =
    val metrics = TestMeasure.cellMetrics(
      FontLoader.previewSpecForRole(state.persisted.config.editorConfig.fontConfig, TypographyRole.Code)
    )
    ViewportSize(
      LaptopFrameBenchmarks.LogicalWidthPx / metrics.charWidth,
      LaptopFrameBenchmarks.LogicalHeightPx / metrics.lineHeight
    )
