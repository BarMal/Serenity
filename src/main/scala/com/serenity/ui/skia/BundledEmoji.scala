package com.serenity.ui.skia

import com.serenity.text.TextEditing
import com.serenity.text.fallback.FallbackItemiser
import com.serenity.ui.fonts.FontLoader
import org.jetbrains.skia.{Font, Typeface}

/** The emoji face the application bundles, for text that no layout has cut into fonts, such as a panel's. A cluster
  * that asks for emoji presentation takes it ahead of every other font, as in a document (`FallbackItemiser`): an
  * installed font may have the first character of a joined emoji and not the joiner, which then draws as empty boxes.
  */
private[skia] object BundledEmoji:

  /** The face's font for `base`'s text, when the cluster at `[from, until)` asks for emoji and the face has it. */
  def fontFor(base: Font, text: String, from: Int, until: Int): Option[Font] =
    Option
      .when(FallbackItemiser.asksForEmoji(text, from, until))(faceFor(base.getTypeface.isBold))
      .flatten
      .filter(has(_, text, from, until))
      .map(FallbackFonts.derived(base, _))

  /** The clusters of `text` the face draws, as `[from, until)`. */
  def clustersIn(text: String, bold: Boolean): Vector[(Int, Int)] =
    if !text.exists(mayAskForEmoji) then Vector.empty
    else
      val starts = Iterator.iterate(0)(TextEditing.nextGraphemeBoundary(text, _)).takeWhile(_ < text.length).toVector
      starts
        .zip(starts.drop(1) :+ text.length)
        .filter((from, until) =>
          FallbackItemiser.asksForEmoji(text, from, until) && faceFor(bold).exists(has(_, text, from, until))
        )

  /** A character no emoji cluster is without: one outside the basic plane, a symbol, or the emoji selector. */
  private def mayAskForEmoji(char: Char): Boolean =
    Character.isSurrogate(char) || (char >= 0x2000 && char < 0x3300) || char == 0xfe0f

  private def faceFor(bold: Boolean): Option[Typeface] =
    FontLoader.emojiFontFamily.flatMap(BundledFaces.default.faceOf(_, bold, italic = false))

  private def has(face: Typeface, text: String, from: Int, until: Int): Boolean =
    text
      .substring(from, until)
      .codePoints()
      .allMatch(shown => FallbackItemiser.isDefaultIgnorable(shown) || face.getUTF32Glyph(shown) != 0)
