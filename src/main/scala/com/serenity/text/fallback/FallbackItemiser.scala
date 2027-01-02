package com.serenity.text.fallback

import com.ibm.icu.lang.{UCharacter, UProperty, UScript}
import com.serenity.text.TextEditing

/** UTF-16 range `[from, until)` of a line drawn with one slot of the fallback chain. */
final case class FallbackRun(from: Int, until: Int, slot: FontSlot)

/** Cuts a line into runs by font coverage. Slots are chosen per grapheme cluster, so a cluster is never split:
  *   - a cluster asking for emoji presentation (VS16, Emoji_Presentation, or a pictographic ZWJ sequence) takes the
  *     emoji slot when that slot covers it;
  *   - a Common or Inherited cluster (spaces, punctuation, digits) stays on the previous cluster's slot when that slot
  *     covers it, so neutrals inside CJK or Arabic text do not flap back to the primary font, unless `stickyNeutrals`
  *     is off, as on a monospaced grid where every neutral the primary covers belongs in its cell. The emoji slot keeps
  *     none: its face sets a space and a digit as wide as an emoji;
  *   - otherwise the first slot covering every codepoint, ignoring default-ignorables such as ZWJ and selectors, then
  *     the first slot covering the base, with the emoji slot tried last unless the cluster asks for emoji presentation;
  *   - a cluster no slot covers stays in the primary, whose missing glyph then does not split the run.
  */
object FallbackItemiser:

  private val ZeroWidthJoiner           = 0x200d
  private val TextPresentationSelector  = 0xfe0e
  private val EmojiPresentationSelector = 0xfe0f

  private enum Presentation:
    case Text, Emoji, Unspecified

  def itemise(
    text: String,
    from: Int,
    until: Int,
    coverage: GlyphCoverage,
    stickyNeutrals: Boolean = true
  ): Vector[FallbackRun] =
    val start = math.max(0, from)
    val end   = math.min(until, text.length)
    if start >= end then Vector.empty
    else if primaryCoversPlainly(text, start, end, coverage) then Vector(FallbackRun(start, end, FontSlot.Primary))
    else itemiseClusters(text, start, end, coverage, stickyNeutrals)

  /** The common case, checked per codepoint without walking clusters so it allocates nothing beyond the one run. */
  @annotation.tailrec
  private def primaryCoversPlainly(text: String, index: Int, end: Int, coverage: GlyphCoverage): Boolean =
    if index >= end then true
    else
      val codePoint = text.codePointAt(index)
      val plain =
        codePoint != ZeroWidthJoiner && codePoint != EmojiPresentationSelector &&
          !UCharacter.hasBinaryProperty(codePoint, UProperty.EMOJI_PRESENTATION) &&
          (isDefaultIgnorable(codePoint) || coverage.covers(FontSlot.Primary, codePoint))
      plain && primaryCoversPlainly(text, index + Character.charCount(codePoint), end, coverage)

  private def itemiseClusters(
    text: String,
    start: Int,
    end: Int,
    coverage: GlyphCoverage,
    stickyNeutrals: Boolean
  ): Vector[FallbackRun] =
    val source = TextEditing.StringCharacterSource(text)
    val emoji  = coverage.emojiSlot.fold(NoSlot)(_.index)
    val runs   = Vector.newBuilder[FallbackRun]
    @annotation.tailrec
    def loop(clusterStart: Int, runStart: Int, runSlot: Int): Unit =
      if clusterStart >= end then runs += FallbackRun(runStart, end, FontSlot(runSlot))
      else
        val clusterEnd = math.min(end, TextEditing.nextGraphemeBoundary(source, clusterStart))
        val slot       = slotFor(text, clusterStart, clusterEnd, runSlot, emoji, coverage, stickyNeutrals)
        if slot == runSlot then loop(clusterEnd, runStart, runSlot)
        else
          if runSlot != NoSlot then runs += FallbackRun(runStart, clusterStart, FontSlot(runSlot))
          loop(clusterEnd, clusterStart, slot)
    loop(start, start, NoSlot)
    runs.result()

  private val NoSlot = -1

  /** Slots are bare indexes here, [[NoSlot]] for none: this runs for every character of a line with any fallback. */
  private def slotFor(
    text: String,
    start: Int,
    end: Int,
    previous: Int,
    emoji: Int,
    coverage: GlyphCoverage,
    stickyNeutrals: Boolean
  ): Int =
    val base                              = text.codePointAt(start)
    val asksForEmoji                      = presentationOf(text, start, end, base) == Presentation.Emoji
    val emojiLast                         = emoji != NoSlot && !asksForEmoji
    def coversCluster(slot: Int): Boolean = coversAll(text, start, end, FontSlot(slot), coverage)
    def covers(slot: Int, wholeCluster: Boolean): Boolean =
      if wholeCluster then coversCluster(slot) else coverage.covers(FontSlot(slot), base)

    @annotation.tailrec
    def first(slot: Int, wholeCluster: Boolean): Int =
      if slot >= coverage.slotCount then if emojiLast && covers(emoji, wholeCluster) then emoji else NoSlot
      else if !(emojiLast && slot == emoji) && covers(slot, wholeCluster) then slot
      else first(slot + 1, wholeCluster)

    def keepsPrevious: Boolean =
      stickyNeutrals && previous != NoSlot && previous != emoji && isNeutral(base) && coversCluster(previous)

    if asksForEmoji && emoji != NoSlot && coversCluster(emoji) then emoji
    else if !asksForEmoji && keepsPrevious then previous
    else
      val whole = first(0, wholeCluster = true)
      if whole != NoSlot then whole
      else
        val ofBase = first(0, wholeCluster = false)
        if ofBase != NoSlot then ofBase else FontSlot.Primary.index

  /** Whether the cluster at `[start, end)` is to be drawn by the emoji slot ahead of any other. */
  private[serenity] def asksForEmoji(text: String, start: Int, end: Int): Boolean =
    presentationOf(text, start, end, text.codePointAt(start)) == Presentation.Emoji

  private def presentationOf(text: String, start: Int, end: Int, base: Int): Presentation =
    def has(codePoint: Int): Boolean = text.indexOf(codePoint, start, end) >= 0
    if has(TextPresentationSelector) then Presentation.Text
    else if has(EmojiPresentationSelector) then Presentation.Emoji
    else if UCharacter.hasBinaryProperty(base, UProperty.EMOJI_PRESENTATION) then Presentation.Emoji
    else if has(ZeroWidthJoiner) && UCharacter.hasBinaryProperty(base, UProperty.EXTENDED_PICTOGRAPHIC)
    then Presentation.Emoji
    else Presentation.Unspecified

  @annotation.tailrec
  private def coversAll(text: String, index: Int, end: Int, slot: FontSlot, coverage: GlyphCoverage): Boolean =
    if index >= end then true
    else
      val codePoint = text.codePointAt(index)
      (isDefaultIgnorable(codePoint) || coverage.covers(slot, codePoint)) &&
      coversAll(text, index + Character.charCount(codePoint), end, slot, coverage)

  private[serenity] def isDefaultIgnorable(codePoint: Int): Boolean =
    UCharacter.hasBinaryProperty(codePoint, UProperty.DEFAULT_IGNORABLE_CODE_POINT)

  private def isNeutral(codePoint: Int): Boolean =
    val script = UScript.getScript(codePoint)
    script == UScript.COMMON || script == UScript.INHERITED
