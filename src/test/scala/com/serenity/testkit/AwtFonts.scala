package com.serenity.testkit

import java.awt.Font
import java.awt.font.TextAttribute
import java.util.concurrent.atomic.AtomicReferenceArray

import scala.jdk.CollectionConverters.*

import com.serenity.ui.renderer.FontSpec

/** How a test turns an AWT font into the spec the renderer and layout take, and back (#2660, the last AWT font
  * dependency): the specs themselves no longer know AWT, so the reading that `AwtFonts.spec` did lives here.
  *
  * [[spec]] reads a font's family, face name, size, style and the two text attributes a spec carries. A test that asks
  * [[font]] for the spec it read gets the font it read it from, as `toAwt` handed it back; a spec made from data gets a
  * font built from its family, which AWT resolves to `Dialog` for a family it does not list, so that font carries the
  * spec and [[spec]] gives it back.
  */
object AwtFonts:

  /** The spec of `font`. A font does not change and tests ask about the same few font instances over and over, so the
    * last few read are kept by identity: reading a font's attributes builds a map each time.
    */
  def spec(font: Font): FontSpec = font match
    case built: BuiltFromSpec => built.spec
    case _                    => read(font)

  /** The AWT font for `spec`: the one it was read from when it was read from one, else a font built from its data. */
  def font(spec: FontSpec): Font =
    synchronized(Option(readFrom.get(spec)).orElse(Option(built.get(spec))).getOrElse {
      val made = builtFrom(spec)
      built.put(spec, made)
      made
    })

  def ligaturesEnabled(font: Font): Boolean =
    Option(font.getAttributes.get(TextAttribute.LIGATURES)).contains(TextAttribute.LIGATURES_ON)

  private val RecentlyRead = new AtomicReferenceArray[(Font, FontSpec)](16)

  // Keyed by the spec's value, so two fonts that read to equal specs share the font read last.
  private val readFrom = new java.util.WeakHashMap[FontSpec, Font]()

  // Fonts made from data, one per spec value, so that asking twice for the same spec gives the same font.
  private val built = new java.util.WeakHashMap[FontSpec, Font]()

  private def read(font: Font): FontSpec =
    val slot = System.identityHashCode(font) & (RecentlyRead.length() - 1)
    Option(RecentlyRead.get(slot)).filter(_._1 eq font).map(_._2).getOrElse {
      val attributes = font.getAttributes
      val spec = FontSpec(
        font.getFamily,
        font.getFontName,
        font.getSize2D,
        font.isBold,
        font.isItalic,
        attributes.get(TextAttribute.LIGATURES) == TextAttribute.LIGATURES_ON,
        attributes.get(TextAttribute.STRIKETHROUGH) == TextAttribute.STRIKETHROUGH_ON
      )()
      synchronized(readFrom.put(spec, font))
      RecentlyRead.set(slot, (font, spec))
      spec
    }

  private def builtFrom(spec: FontSpec): Font =
    val style = (if spec.bold then Font.BOLD else Font.PLAIN) | (if spec.italic then Font.ITALIC else Font.PLAIN)
    val base  = new Font(spec.family, style, math.round(spec.sizePt)).deriveFont(spec.sizePt)
    val attributes: Map[TextAttribute, AnyRef] =
      Map.from(
        Option.when(spec.ligatures)(TextAttribute.LIGATURES -> TextAttribute.LIGATURES_ON) ++
          Option.when(spec.strikethrough)(TextAttribute.STRIKETHROUGH -> TextAttribute.STRIKETHROUGH_ON)
      )
    new BuiltFromSpec(if attributes.isEmpty then base else base.deriveFont(attributes.asJava), spec)

  final private class BuiltFromSpec(font: Font, val spec: FontSpec) extends Font(font)
