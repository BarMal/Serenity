package com.serenity.testkit

import com.serenity.ui.renderer.FontSpec

/** Font specs for tests, built from data rather than read from AWT fonts (#2660). */
object TestFontSpecs:

  /** A spec in one of the JDK's logical families (`Monospaced`, `Serif`, `SansSerif`, `Dialog`), named as AWT names the
    * face of such a font, `<family>.<style>`, so it equals the spec a test used to read from `new Font(family, style,
    * size)`.
    */
  def logical(family: String, size: Float, bold: Boolean = false, italic: Boolean = false): FontSpec =
    val style = (bold, italic) match
      case (false, false) => "plain"
      case (true, false)  => "bold"
      case (false, true)  => "italic"
      case (true, true)   => "bolditalic"
    FontSpec(family, s"$family.$style", size, bold, italic, ligatures = false, strikethrough = false)
