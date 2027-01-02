package com.serenity.ui.skia

import org.jetbrains.skia.Font
import org.jetbrains.skia.shaper.{BidiRun, FontRun, ScriptRun}

/** The runs Skia's shaper is given for text that reads right to left somewhere: the bidi level of each stretch of it
  * and the script of each, so the shaper reorders the runs into visual order and shapes each in its direction. The
  * glyphs the draw path paints and the glyphs the measurer measures are both shaped from these runs.
  */
private[skia] object BidiShaping:

  /** Whether `text` has a right-to-left character and no character outside the basic plane but in emoji the bundled
    * face draws, which the runs here keep whole.
    */
  def shapesAsRuns(text: String): Boolean =
    readsRightToLeft(text) && (!text.exists(Character.isSurrogate) || {
      val emoji = BundledEmoji.clustersIn(text, bold = false)
      text.indices.forall(index =>
        !Character.isSurrogate(text.charAt(index)) || emoji.exists((from, until) => from <= index && index < until)
      )
    })

  def readsRightToLeft(text: String): Boolean =
    text
      .codePoints()
      .anyMatch(codePoint =>
        Character.getDirectionality(codePoint) match
          case Character.DIRECTIONALITY_RIGHT_TO_LEFT | Character.DIRECTIONALITY_RIGHT_TO_LEFT_ARABIC => true
          case _                                                                                      => false
      )

  /** The font of each stretch of `text`: the base font for the characters it has, the fallback font the system chooses
    * for the ones it lacks; a single base-font run when some character has no font at all. Emoji are in the bundled
    * face.
    */
  def fontRuns(text: String, base: Font, fallbacks: FallbackFonts): Vector[(Int, Font)] =
    def between(from: Int, until: Int): Vector[(Int, Font)] =
      if from >= until then Vector.empty
      else
        FallbackRuns
          .runsFor(text.substring(from, until), base, fallbacks, spacesJoinRun = false)
          .getOrElse(Vector((until - from, base)))
    val emoji = BundledEmoji.clustersIn(text, base.getTypeface.isBold)
    emoji
      .foldLeft((Vector.empty[(Int, Font)], 0)) {
        case ((runs, done), (from, until)) =>
          val font = BundledEmoji.fontFor(base, text, from, until).getOrElse(base)
          (runs ++ between(done, from) :+ ((until - from, font)), until)
      } match
      case (runs, done) => runs ++ between(done, text.length)

  /** The font of every character, from the runs [[fontRuns]] gives. */
  def fontsOf(runs: Vector[(Int, Font)]): Vector[Font] = runs.flatMap((count, font) => Vector.fill(count)(font))

  def skiaFontRuns(runs: Vector[(Int, Font)]): Vector[FontRun] =
    runs.scanLeft(0)(_ + _._1).drop(1).zip(runs).map((end, run) => FontRun(end, run._2))

  def levelRuns(text: String): Vector[BidiRun] = levels(text).map((end, level) => BidiRun(end, level))

  /** Each bidi run's end and level. */
  def levels(text: String): Vector[(Int, Int)] =
    val bidi = java.text.Bidi(text, java.text.Bidi.DIRECTION_DEFAULT_LEFT_TO_RIGHT)
    Vector.tabulate(bidi.getRunCount)(run => (bidi.getRunLimit(run), bidi.getRunLevel(run)))

  /** A script run for each stretch of one script; what has no script of its own (spaces, digits, punctuation) takes the
    * script before it, or the one after it at the start of the text.
    */
  def scriptRuns(text: String): Vector[ScriptRun] =
    val own: Vector[Option[String]] = text.indices.toVector.map { index =>
      val char = text.charAt(index)
      val codePoint =
        if Character.isLowSurrogate(char) && index > 0 then text.codePointAt(index - 1) else text.codePointAt(index)
      Character.UnicodeScript.of(codePoint) match
        case Character.UnicodeScript.HEBREW                                     => Some("Hebr")
        case Character.UnicodeScript.ARABIC                                     => Some("Arab")
        case Character.UnicodeScript.COMMON | Character.UnicodeScript.INHERITED => None
        case _                                                                  => Some("Latn")
    }
    val first = own.flatten.headOption.getOrElse("Latn")
    val tags  = own.scanLeft(first)((previous, tag) => tag.getOrElse(previous)).drop(1)
    tags.indices
      .filter(index => index == tags.length - 1 || tags(index + 1) != tags(index))
      .toVector
      .map(index => ScriptRun(index + 1, tags(index)))
