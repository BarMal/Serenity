package com.serenity.ui.skia

import com.serenity.ui.renderer.FontSpec

/** Skia's own vertical metrics of a font, for specs that name what a line of it measures: ascent (negative above the
  * baseline), descent and leading, read from the faces the measurer lays out with.
  */
object SkiaTestMetrics:

  def of(font: FontSpec): (Float, Float, Float) =
    SkiaVerticalMetrics.of(com.serenity.testkit.TestMeasure.faces.faceFor(font).font)
