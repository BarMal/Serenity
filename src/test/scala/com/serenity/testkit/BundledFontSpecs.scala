package com.serenity.testkit

import com.serenity.ui.renderer.FontSpec

/** The bundled font files the tests lay out and draw with, as specs built from data: each family and face named as AWT
  * named the file's face when the tests read the file, plain, as `Font.createFont` reads every file whatever its
  * weight, which a pin held them to while the specs moved off AWT fonts (#2660, #3215). Skia finds the runtime faces
  * among the bundled ones and the test-only faces through [[com.serenity.ui.skia.TestBundledTypefaces]] or
  * [[com.serenity.ui.skia.SkiaTestFonts]].
  */
object BundledFontSpecs:

  def courierPrime(size: Float): FontSpec     = bundled("Courier Prime", "Courier Prime Regular", size)
  def courierPrimeBold(size: Float): FontSpec = bundled("Courier Prime", "Courier Prime Bold", size)
  def monaspaceNeon(size: Float): FontSpec    = bundled("Monaspace Neon", "Monaspace Neon Regular", size)
  def interSubset(size: Float): FontSpec      = bundled("Inter", "Inter Regular", size)
  def notoSans(size: Float): FontSpec         = bundled("Noto Sans", "Noto Sans Regular", size)
  def notoSerif(size: Float): FontSpec        = bundled("Noto Serif", "Noto Serif Regular", size)
  def fallbackTest(size: Float): FontSpec = bundled("Serenity Fallback Test", "Serenity Fallback Test Regular", size)
  def proseTest(size: Float): FontSpec    = bundled("Serenity Prose Test", "Serenity Prose Test Regular", size)

  private def bundled(family: String, face: String, size: Float): FontSpec =
    FontSpec(family, face, size, bold = false, italic = false, ligatures = false, strikethrough = false)
