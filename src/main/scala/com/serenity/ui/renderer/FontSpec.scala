package com.serenity.ui.renderer

import java.awt.Font
import java.awt.font.TextAttribute

import scala.jdk.CollectionConverters.*

/** The font a [[RenderSurface]] draws text with and the renderer entry points are handed. Owned by the render seam so
  * frontends and renderers name a font without naming `java.awt` (#1812).
  *
  * A spec is the data that picks a face: family, the face's own name, size, style and the two text attributes layout
  * and drawing read. Two specs with the same data are equal, so caches key on what chooses the face and not on which
  * AWT instance happened to describe it. `faceName` is there because AWT calls a bundled bold file plain: only the face
  * name tells it from the regular file of the same family.
  *
  * Layout, Swing chrome and PDF export still measure and draw through AWT, so a spec read from an AWT font keeps that
  * font and [[toAwt]] returns it; one made from data builds an equivalent. The kept font is not part of equality.
  */
final case class FontSpec(
    family: String,
    faceName: String,
    sizePt: Float,
    bold: Boolean,
    italic: Boolean,
    ligatures: Boolean,
    strikethrough: Boolean
)(origin: Option[Font] = None):

  def isBold: Boolean = bold

  def isItalic: Boolean = italic

  /** The AWT font this spec was read from, when it was read from one. */
  def awtOrigin: Option[Font] = origin

  lazy val toAwt: Font = origin.getOrElse(FontSpec.awtFontFor(this))

  /** The same size and style in `family`, with none of the text attributes: what a named family is asked for. */
  def inFamily(family: String): FontSpec =
    copy(family = family, faceName = family, ligatures = false, strikethrough = false)(None)

  /** A plain font of this size in `family`: what a generic family is asked for at a size. */
  def plainIn(family: String): FontSpec =
    copy(family = family, faceName = family, bold = false, italic = false, ligatures = false, strikethrough = false)(
      None
    )

  /** This font at `size`, keeping its style. */
  def atSize(size: Float): FontSpec = copy(sizePt = size)(None)

  /** Whether the font asks for kerning, ligatures or other layout of its own, beyond what its family and size choose.
    */
  def hasLayoutAttributes: Boolean = toAwt.hasLayoutAttributes

  /** Whether the font asks for layout of its own beyond what its family and size choose: the two text attributes a spec
    * carries are the only ones the app sets.
    */
  def carriesLayoutAttributes: Boolean = ligatures || strikethrough

  /** This font set italic. */
  def italicised: FontSpec = if italic then this else copy(italic = true)(None)

object FontSpec:

  /** The spec of `font`. A font does not change, and layout asks about the same few font instances over and over, so
    * the last few read are kept by identity: reading a font's attributes builds a map each time.
    */
  def fromAwt(font: Font): FontSpec = font match
    case built: BuiltFromSpec => built.spec
    case _                    => readAwt(font)

  private def readAwt(font: Font): FontSpec =
    val slot = System.identityHashCode(font) & (RecentlyRead.length() - 1)
    Option(RecentlyRead.get(slot)).filter(_._1 eq font).map(_._2).getOrElse {
      val spec = readFrom(font)
      RecentlyRead.set(slot, (font, spec))
      spec
    }

  private val RecentlyRead = new java.util.concurrent.atomic.AtomicReferenceArray[(Font, FontSpec)](16)

  private def readFrom(font: Font): FontSpec =
    val attributes = font.getAttributes
    FontSpec(
      font.getFamily,
      font.getFontName,
      font.getSize2D,
      font.isBold,
      font.isItalic,
      attributes.get(TextAttribute.LIGATURES) == TextAttribute.LIGATURES_ON,
      attributes.get(TextAttribute.STRIKETHROUGH) == TextAttribute.STRIKETHROUGH_ON
    )(Some(font))

  private def awtFontFor(spec: FontSpec): Font =
    val style = (if spec.bold then Font.BOLD else Font.PLAIN) | (if spec.italic then Font.ITALIC else Font.PLAIN)
    val base  = new Font(spec.family, style, math.round(spec.sizePt)).deriveFont(spec.sizePt)
    val attributes: Map[TextAttribute, AnyRef] =
      Map.from(
        Option.when(spec.ligatures)(TextAttribute.LIGATURES -> TextAttribute.LIGATURES_ON) ++
          Option.when(spec.strikethrough)(TextAttribute.STRIKETHROUGH -> TextAttribute.STRIKETHROUGH_ON)
      )
    new BuiltFromSpec(if attributes.isEmpty then base else base.deriveFont(attributes.asJava), spec)

  /** AWT cannot hold a family it does not list, so a font built from a spec keeps the spec for [[fromAwt]] to give
    * back.
    */
  final private class BuiltFromSpec(font: Font, val spec: FontSpec) extends Font(font)
