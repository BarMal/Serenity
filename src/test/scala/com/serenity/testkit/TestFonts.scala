package com.serenity.testkit

import com.serenity.ui.fonts.LogicalFontFamilies
import com.serenity.ui.renderer.FontSpec

/** The logical families the specs lay out and draw with, as the specs layout and the renderer take. Each face is named
  * as AWT named it, which a pin held them to while the specs moved off AWT fonts (#2660, #3211).
  */
object TestFonts:

  def monospaced(sizePt: Float, bold: Boolean = false, italic: Boolean = false): FontSpec =
    logical(LogicalFontFamilies.Monospaced, sizePt, bold, italic)

  def serif(sizePt: Float, bold: Boolean = false, italic: Boolean = false): FontSpec =
    logical(LogicalFontFamilies.Serif, sizePt, bold, italic)

  def sansSerif(sizePt: Float, bold: Boolean = false, italic: Boolean = false): FontSpec =
    logical(LogicalFontFamilies.SansSerif, sizePt, bold, italic)

  private def logical(family: String, sizePt: Float, bold: Boolean, italic: Boolean): FontSpec =
    val style = if bold && italic then "bolditalic" else if bold then "bold" else if italic then "italic" else "plain"
    FontSpec(family, s"$family.$style", sizePt, bold, italic, ligatures = false, strikethrough = false)
