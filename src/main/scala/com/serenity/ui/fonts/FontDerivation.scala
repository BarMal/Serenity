package com.serenity.ui.fonts

import java.awt.GraphicsEnvironment

import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.TextStyle

/** The font a style or a fallback family asks for, worked out from a [[FontSpec]]'s own data. A style that names a
  * family keeps the name, and whatever draws it finds the face (a family nothing supplies is drawn in `Dialog`'s). A
  * fallback family AWT does not list, which includes the colour-emoji family, is still the logical `Dialog` family, and
  * a bundled variable font set bold is its static Bold.
  */
object FontDerivation:

  /** `base` as `style` paints it: the style's size, weight and slant, its family when it names one, and strikethrough
    * as a text attribute (an underline is a rule drawn under the run, not part of the font).
    */
  def styled(
    base: FontSpec,
    style: TextStyle,
    resolve: String => String = LogicalFontFamilies.system.resolve
  ): FontSpec =
    val size = style.fontSize.getOrElse(base.sizePt).max(1.0f)
    style.fontFamily match
      case Some(family) =>
        val named = resolve(family)
        base.copy(
          family = named,
          faceName = named,
          sizePt = size,
          bold = style.isBold,
          italic = style.isItalic,
          ligatures = false,
          strikethrough = style.isStrikethrough
        )
      case None =>
        base.copy(
          family = if style.isBold then staticBoldFamily(base.family) else base.family,
          sizePt = size,
          bold = style.isBold,
          italic = style.isItalic,
          strikethrough = base.strikethrough || style.isStrikethrough
        )

  /** `family` at `primary`'s weight, slant and size, with `primary`'s ligature setting unless `ligaturesOn` forces them
    * on.
    */
  def fallback(primary: FontSpec, family: String, ligaturesOn: Boolean = false): FontSpec =
    val named = listedFamily(family)
    primary.copy(
      family = named,
      faceName = named,
      ligatures = ligaturesOn || primary.ligatures,
      strikethrough = false
    )

  /** The static file whose Bold a bundled variable font draws bold with; its advances are the regular's exactly. */
  private val StaticBoldFamilies = Map("Monaspace Neon Var" -> "Monaspace Neon")

  private def staticBoldFamily(family: String): String = StaticBoldFamilies.getOrElse(family, family)

  private val Logical = List(
    LogicalFontFamilies.Serif,
    LogicalFontFamilies.SansSerif,
    LogicalFontFamilies.Monospaced,
    LogicalFontFamilies.Dialog,
    LogicalFontFamilies.DialogInput
  )

  /** The families the app bundles that the loader used to register with AWT, which made AWT list them. */
  private val BundledEmojiAndIcons = List("Noto Emoji", "Material Icons Round")

  /** `family` as AWT spells it when it lists it, or as the bundle names it, else `Dialog`. */
  private[fonts] def listedFamily(family: String): String =
    val listed =
      GraphicsEnvironment.getLocalGraphicsEnvironment.getAvailableFontFamilyNames.iterator ++ Logical.iterator ++
        BundledEmojiAndIcons.iterator
    listed.find(_.equalsIgnoreCase(family)).getOrElse(LogicalFontFamilies.Dialog)
