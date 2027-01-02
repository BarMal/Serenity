package com.serenity.ui.skia

import com.ibm.icu.lang.UScript
import com.ibm.icu.text.BreakIterator
import org.jetbrains.skia.Font

/** The runs Skia's shaper is given for left-to-right text of any script: where each grapheme starts and the text ends,
  * and the end of each font, script and bidi run with its font, script or level. No run ends inside a grapheme, so a
  * letter is never cut from its marks.
  */
final private[skia] case class GraphemeRuns(
    boundaries: Array[Int],
    fonts: Vector[(Int, Font)],
    scripts: Vector[(Int, String)],
    levels: Vector[(Int, Int)]
)

/** The fonts and scripts are the ones `TextLine` would choose, without the 5 to 8 ms it takes to choose them. Joiners
  * and selectors are characters like any other: the font of an emoji sequence has to have them too. Text for which our
  * choice may not be `TextLine`'s is refused: text with a right-to-left part, a grapheme no one font or script has the
  * whole of, and a mark on a tab.
  */
private[skia] object GraphemeRuns:

  def of(text: String, base: Font, fallbacks: FallbackFonts): Option[GraphemeRuns] =
    if BidiShaping.readsRightToLeft(text) || marksATab(text) then None
    else
      val boundaries = boundariesOf(text)
      val scripts    = scriptRuns(text)
      val levels     = BidiShaping.levels(text)
      val cut        = (scripts.map(_._1) ++ levels.map(_._1)).exists(java.util.Arrays.binarySearch(boundaries, _) < 0)
      if cut || levels.exists((_, level) => level % 2 == 1) then None
      else fontRuns(text, boundaries, base, fallbacks).map(GraphemeRuns(boundaries, _, scripts, levels))

  private def marksATab(text: String): Boolean =
    text.indexOf('\t') >= 0 && (1 until text.length).exists { index =>
      text.charAt(index - 1) == '\t' && UScript.getScript(text.codePointAt(index)) == UScript.INHERITED
    }

  private def boundariesOf(text: String): Array[Int] =
    val breaks = BreakIterator.getCharacterInstance(java.util.Locale.ROOT)
    breaks.setText(text)
    Iterator.iterate(breaks.first())(_ => breaks.next()).takeWhile(_ != BreakIterator.DONE).toArray

  /** A space or punctuation mark goes with the run before it when its font has it; anything else prefers the base font,
    * then the last fallback, then the one the system chooses.
    */
  private def fontRuns(
    text: String,
    boundaries: Array[Int],
    base: Font,
    fallbacks: FallbackFonts
  ): Option[Vector[(Int, Font)]] =
    // `TextLine` would draw the emoji from other fonts, so text with any is not left to it for a character no font has:
    // that one alone is drawn as missing.
    lazy val holdsEmoji =
      fallbacks.bundledEmojiFirst && BundledEmoji.clustersIn(text, base.getTypeface.isBold).nonEmpty
    @annotation.tailrec
    def walk(index: Int, current: Font, last: Option[Font], runs: Vector[(Int, Font)]): Option[Vector[(Int, Font)]] =
      if index + 1 >= boundaries.length then Some(runs)
      else
        val from                       = boundaries(index)
        val until                      = boundaries(index + 1)
        val shown                      = text.substring(from, until).codePoints().toArray
        def draws(font: Font): Boolean = shown.forall(font.getTypeface.getUTF32Glyph(_) != 0)
        val isTab                      = text.charAt(from) == '\t'
        val emoji = Option.when(fallbacks.bundledEmojiFirst)(BundledEmoji.fontFor(base, text, from, until)).flatten
        val chosen =
          // As in FallbackRuns: a tab keeps the base font's advance (#3123).
          if isTab then Some(base)
          else if emoji.isDefined then emoji
          else if FallbackRuns.staysInRun(text.charAt(from)) && draws(current) then Some(current)
          else if draws(base) then Some(base)
          else last.filter(draws).orElse(shown.iterator.flatMap(fallbacks.fontFor(base, _)).find(draws))
        chosen.orElse(Option.when(holdsEmoji)(base)) match
          case None => None
          case Some(font) =>
            val grown = runs.lastOption match
              case Some((_, previous)) if previous eq font => runs.dropRight(1) :+ ((until, font))
              case _                                       => runs :+ ((until, font))
            val remembered =
              if isTab then None else if (font eq base) || emoji.isDefined then last else Some(font)
            // The emoji face sets a space as wide as an emoji, so a space after one is not left in it.
            walk(index + 1, if emoji.isDefined then base else font, remembered, grown)
    walk(0, base, None, Vector.empty)

  /** Characters several scripts share go with the script before them, or after them at the start of the text. */
  private def scriptRuns(text: String): Vector[(Int, String)] =
    @annotation.tailrec
    def walk(index: Int, script: Int, runs: Vector[(Int, String)]): Vector[(Int, String)] =
      if index >= text.length then runs :+ ((text.length, UScript.getShortName(script)))
      else
        val codePoint = text.codePointAt(index)
        val own       = UScript.getScript(codePoint)
        val next      = index + Character.charCount(codePoint)
        if own == script || isShared(own) then walk(next, script, runs)
        else if isShared(script) then walk(next, own, runs)
        else walk(next, own, runs :+ ((index, UScript.getShortName(script))))
    if text.isEmpty then Vector.empty else walk(0, UScript.getScript(text.codePointAt(0)), Vector.empty)

  private def isShared(script: Int): Boolean = script == UScript.COMMON || script == UScript.INHERITED
