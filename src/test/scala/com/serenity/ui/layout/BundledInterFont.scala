package com.serenity.ui.layout

import java.awt.Font
import java.awt.font.TextAttribute

import com.serenity.ui.renderer.FontSpec

/** A pinned Inter subset with its GSUB/GPOS tables, so tests of shaping do not depend on which font the platform maps
  * the logical families to.
  */
object BundledInterFont:

  private val Resource = "/fonts/Inter-Regular-Subset.ttf"

  /** The subset as the layout and the renderer take it; Skia finds it through
    * [[com.serenity.ui.skia.TestBundledTypefaces]].
    */
  def spec(sizePx: Float): FontSpec =
    FontSpec("Inter", "Inter Regular", sizePx, bold = false, italic = false, ligatures = false, strikethrough = false)

  def ligaturedSpec(sizePx: Float): FontSpec = spec(sizePx).copy(ligatures = true)

  def plain(sizePx: Float): Font =
    val stream = getClass.getResourceAsStream(Resource)
    try Font.createFont(Font.TRUETYPE_FONT, stream).deriveFont(sizePx)
    finally stream.close()

  def ligatured(sizePx: Float): Font =
    plain(sizePx).deriveFont(java.util.Map.of(TextAttribute.LIGATURES, TextAttribute.LIGATURES_ON))
