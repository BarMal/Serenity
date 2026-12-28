package com.serenity.perf

import com.serenity.FramePixels
import com.serenity.config.AppConfig
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{BundledFontSpecs, TestMeasure}
import com.serenity.ui.layout.ViewportSize

/** The laptop frames in fonts the app ships, for a spec that counts what a frame draws. [[LaptopFrameBenchmarks]] draws
  * in the logical families, so there the machine's fonts decide how prose wraps and whether a row's ink reaches the
  * next one.
  *
  * The text is in Courier Prime because its lines have two pixels to spare (`PinnedLaptopFontsSpec`) above and below
  * its letters. macOS and Windows put the edge of the same glyph up to a pixel further out than Linux does, and in a
  * font without that room (the bundled Inter has none below) rows touch on one system and not on another.
  */
private[perf] object PinnedLaptopFonts:

  val code = BundledFontSpecs.monaspaceNeon(12f)

  /** With ligatures on, as the app loads it, so that it is laid out by its own widths and not on the code font's grid.
    */
  val text = BundledFontSpecs.courierPrime(15f).copy(ligatures = true)

  private val metrics = TestMeasure.cellMetrics(code)

  val grid: ViewportSize = ViewportSize(
    LaptopFrameBenchmarks.LogicalWidthPx / metrics.charWidth,
    LaptopFrameBenchmarks.LogicalHeightPx / metrics.lineHeight
  )

  /** `config` with these fonts, so that the state manager wraps and scrolls the text as the frames draw it. */
  def in(config: AppConfig): AppConfig =
    config.withFontConfig(
      config.editorConfig.fontConfig.copy(
        codeFontFamily = code.family,
        fontSize = code.sizePt,
        textFontFamily = text.family,
        textFontSize = text.sizePt
      )
    )

  def frames(caches: RenderCaches = TestMeasure.renderCaches()): LaptopFrameBenchmarks.PersistingFrames =
    LaptopFrameBenchmarks.PersistingFrames(code, text, metrics, grid, caches = caches)

  def coldFrame(state: AppState): FramePixels = frames().render(state, Damage.Everything)
