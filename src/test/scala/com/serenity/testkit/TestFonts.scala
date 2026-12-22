package com.serenity.testkit

import com.serenity.ui.fonts.LogicalFontFamilies
import com.serenity.ui.renderer.FontSpec

/** The fonts specs lay out and draw with, as the specs layout and the renderer take. `TestFontsSpec` holds each equal
  * to what [[AwtFonts.spec]] reads from the AWT font of the same family, size and style, so a spec that moves here from
  * `java.awt.Font` tests what it did (#2660).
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
