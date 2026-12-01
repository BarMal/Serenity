package com.serenity.ui.fonts

import com.serenity.text.fallback.FontSlot
import com.serenity.ui.renderer.FontSpec

/** Which fonts draw a codepoint the primary font has no glyph for: the configured `families` in order, the bundled
  * `emojiFamily` if there is one, then the logical `Dialog` font, whose fontconfig-driven component fonts reach
  * whatever the system has installed. The chain is a pure function of this value and the primary font, so measuring and
  * painting build the same fonts from it.
  *
  * Slot 0 is the primary; slot `i` is `families(i - 1)`; the emoji face, when present, follows the configured families;
  * the last slot is `Dialog`.
  */
final case class FontFallback(families: Vector[String] = Vector.empty, emojiFamily: Option[String] = None):

  def slotCount: Int = slotFamilies.length + 1

  /** The family of slots 1 and up, in order. */
  def slotFamilies: Vector[String] = (families ++ emojiFamily) :+ FontFallback.LastResort

  /** The slot of the emoji face, preferred for clusters that ask for emoji presentation. */
  def emojiSlot: Option[FontSlot] = emojiFamily.map(_ => FontSlot(families.length + 1))

  private def familyAt(slot: FontSlot): String =
    slotFamilies.lift(slot.index - 1).getOrElse(FontFallback.LastResort)

  /** The font that draws `slot` next to `primary`, at its style, size and ligature setting so a fallback glyph does not
    * change size or weight mid-line.
    */
  def specFor(slot: FontSlot, primary: FontSpec): FontSpec =
    if slot == FontSlot.Primary then primary else FontDerivation.fallback(primary, familyAt(slot))

object FontFallback:

  /** The logical `Dialog` family, which the system resolves to whatever it has installed. */
  val LastResort: String = "Dialog"

  /** No configured families: only the system's own resolver stands behind the primary. */
  val Default: FontFallback = FontFallback()
