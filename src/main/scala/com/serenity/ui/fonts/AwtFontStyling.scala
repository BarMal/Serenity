package com.serenity.ui.fonts

import java.awt.Font
import java.awt.font.TextAttribute

import scala.jdk.CollectionConverters.*

import com.serenity.ui.theme.TextStyle

/** The AWT fonts a style derives, kept with the loader so no other package names an AWT font to make one. */
object AwtFontStyling:

  /** Derive the concrete AWT font a style paints (and is measured) with, over a base font. This is the single source
    * both a surface's `enableStyle` (drawing) and the measured-layout caret measurement use, so a run's glyph advances
    * always match the glyphs actually drawn.
    *
    * An underline is not part of the font: the surface draws it as a rule under the run, so an underlined run shares
    * the font of its plain counterpart. Strikethrough is still a font attribute.
    */
  def styledFont(
    base: Font,
    style: TextStyle,
    resolve: String => String = LogicalFontFamilies.system.resolve
  ): Font =
    val fontMode = modeOf(style)
    val size     = style.fontSize.getOrElse(base.getSize2D).max(1.0f)
    val styled = style.fontFamily match
      case Some(family) => Font(resolve(family), fontMode, size.round.max(1)).deriveFont(fontMode, size)
      case None         => derivedFrom(base, fontMode, size)
    if style.isStrikethrough then
      val strike: Map[TextAttribute, AnyRef] = Map(TextAttribute.STRIKETHROUGH -> TextAttribute.STRIKETHROUGH_ON)
      styled.deriveFont(strike.asJava)
    else styled

  private def modeOf(style: TextStyle): Int =
    (if style.isBold then Font.BOLD else 0) | (if style.isItalic then Font.ITALIC else 0)

  /** `base` at `mode` and `size`: drawn with the bundled Bold face when `base` is a bundled font and the mode is bold
    * ([[BundledBoldFaces]]), still flagged bold so that whatever reads the style off the font (the fallback chain)
    * draws bold too, and carrying the ligature setting of `base`; derived from `base` otherwise, which finds the real
    * bold of a named family when it has one and synthesises one when it has not.
    */
  private def derivedFrom(base: Font, mode: Int, size: Float): Font =
    if (mode & Font.BOLD) == 0 then base.deriveFont(mode, size)
    else
      BundledBoldFaces.of(base) match
        case None => base.deriveFont(mode, size)
        case Some(bold) =>
          val face = bold.deriveFont(mode, size)
          base.getAttributes.get(TextAttribute.LIGATURES) match
            case ligatures: Integer =>
              face.deriveFont(java.util.Map.of[TextAttribute, Integer](TextAttribute.LIGATURES, ligatures))
            case _ => face
