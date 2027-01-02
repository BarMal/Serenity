package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.{CompletableFuture, Executors}

import scala.util.Try

import org.jetbrains.skia.Font

/** What a font's shaping makes of printable ASCII, read off it once: each character's advance, and for each pair of
  * characters whether the first is set in a glyph of its own and how far the second pulls it. A paragraph of such text
  * in a font that sets it glyph for glyph is then measured by reading the table, where shaping it would tell no more:
  * the table is read off the very shaping and pair measures a stretch is measured by, over every pair of characters.
  * Text with a character or a pair the font does not set that way is left to the stretch's own measure, and so is text
  * holding one of the font's `triggers`: a sequence its shaping reads across three or more characters, which no pair
  * shows.
  */
final private[skia] class AsciiAdvanceTable private[skia] (
    advance: Array[Float],
    alone: Array[Boolean],
    pairMeasurable: Array[Boolean],
    pairKern: Array[Float],
    triggers: AsciiTriggers
):

  /** Fills the measure of `chars` and says so, or leaves the arrays as they are when a character or a pair of them is
    * not measurable from the table, or a trigger is among them.
    */
  def measure(
    chars: String,
    offset: Int,
    advances: Array[Float],
    kernAfter: Array[Float],
    measurable: Array[Boolean]
  ): Boolean =
    val last = chars.length - 1

    def pairAt(index: Int): Int =
      (chars.charAt(index) - AsciiAdvanceTable.First) * AsciiAdvanceTable.Span +
        (chars.charAt(index + 1) - AsciiAdvanceTable.First)

    @annotation.tailrec
    def allMeasurable(index: Int): Boolean =
      index > last ||
        ((if index == last then alone(chars.charAt(index) - AsciiAdvanceTable.First)
          else pairMeasurable(pairAt(index))) &&
          allMeasurable(index + 1))

    @annotation.tailrec
    def fill(index: Int): Unit =
      if index <= last then
        advances(offset + index) = advance(chars.charAt(index) - AsciiAdvanceTable.First)
        measurable(offset + index) = true
        if index < last then kernAfter(offset + index) = pairKern(pairAt(index))
        fill(index + 1)

    val fits = allMeasurable(0) && !triggers.matchesIn(chars)
    if fits then fill(0)
    fits

private[skia] object AsciiAdvanceTable:

  private val First = ' '.toInt
  private val Last  = '~'.toInt
  private val Span  = Last - First + 1

  /** Below this a stretch does not count towards reading a font's table: a font that only ever measures a few
    * characters at a time (a label) does not repay the read. Once a table is read it answers stretches of any length,
    * since reading it costs a lookup per character where shaping even a short stretch costs a shaper run (#2489).
    */
  val SmallestStretch = 24

  /** The characters of ASCII a font measures before its table is read: a table costs tens of milliseconds, which a
    * document of a few dozen paragraphs repays and a text laid out once does not.
    */
  val WorthReadingAfter = 16384L

  /** Tables are read here, one at a time: the measure that first takes a font past [[WorthReadingAfter]] is usually a
    * keystroke's layout, which would otherwise wait the whole read (#2489).
    */
  private lazy val reads = Executors.newSingleThreadExecutor { runnable =>
    val thread = new Thread(runnable, "serenity-ascii-tables")
    thread.setDaemon(true)
    thread
  }

  /** Runs `work` on the thread tables are read on, after whatever is already waiting there. */
  def onReadingThread(work: () => Unit): Unit = reads.execute(() => work())

  /** The font's table once it has been read. Once the font has measured enough ASCII for reading it to pay, the read
    * starts on its own thread, once per font, and until it lands the caller measures as it would without one. A read
    * that fails leaves the font measured that way. The read's future in `memos.asciiReads` completes once the table is
    * in `memos.asciiTables`.
    */
  def measuredBy(memos: ShapingMemos, font: ShapingMemos.FontKey, length: Int)(
    read: => AsciiAdvanceTable
  ): Option[AsciiAdvanceTable] =
    Option(memos.asciiTables.get(font)).orElse {
      if length >= SmallestStretch then countTowardsRead(memos, font, length)(read)
      None
    }

  private def countTowardsRead(memos: ShapingMemos, font: ShapingMemos.FontKey, length: Int)(
    read: => AsciiAdvanceTable
  ): Unit =
    val seen = memos.asciiChars.computeIfAbsent(font, _ => new AtomicLong(0L))
    if seen.addAndGet(length.toLong) >= WorthReadingAfter then
      val reading = new CompletableFuture[AsciiAdvanceTable]()
      if Option(memos.asciiReads.putIfAbsent(font, reading)).isEmpty then
        reads.execute(() =>
          Try(read).fold(
            failure => reading.completeExceptionally(failure): Unit,
            table =>
              memos.asciiTables.putIfAbsent(font, table): Unit
              reading.complete(table): Unit
          )
        )

  def isPrintableAscii(chars: String): Boolean =
    @annotation.tailrec
    def scan(index: Int): Boolean =
      index >= chars.length || (chars.charAt(index) >= First && chars.charAt(index) <= Last && scan(index + 1))
    scan(0)

  /** A table that answers no stretch, so every stretch is shaped: what a face gets whose layout tables say pairs cannot
    * answer for its ASCII with certainty ([[AsciiTriggerDerivation]]). Kept as the face's table, it ends the face's
    * reads as a table would, where a failed read would be the same refusal reached by an exception.
    */
  val Refusing: AsciiAdvanceTable =
    new AsciiAdvanceTable(
      Array.fill(Span)(0f),
      Array.fill(Span)(false),
      Array.fill(Span * Span)(false),
      Array.fill(Span * Span)(0f),
      AsciiTriggers.none
    )

  /** The font's table, or [[Refusing]] for a face its layout tables refuse; the triggers are found first, so a refused
    * face costs no shaping. `ligatures` is the font's spec, which says which features its shaping applies.
    */
  def read(
    font: Font,
    ligatures: Boolean,
    shapeOf: (String, Font) => ShapedGlyphs,
    pairKerning: (Font, Char, Char) => Float
  ): AsciiAdvanceTable =
    Option(font.getTypeface)
      .flatMap(AsciiTriggerDerivation.ofTypeface(_, ligatures).toOption)
      .fold(Refusing)(triggers => readPairs(font, triggers, shapeOf, pairKerning))

  private def readPairs(
    font: Font,
    triggers: AsciiTriggers,
    shapeOf: (String, Font) => ShapedGlyphs,
    pairKerning: (Font, Char, Char) => Float
  ): AsciiAdvanceTable =
    val characters = (First to Last).map(_.toChar)
    val probe      = characters.flatMap(first => characters.map(second => s"$first$second")).mkString
    val advances   = new Array[Float](probe.length)
    val kernAfter  = new Array[Float](probe.length)
    val measurable = new Array[Boolean](probe.length)
    StretchAdvances.measure(probe, font, 0, advances, kernAfter, measurable, shapeOf, pairKerning, skipRuns = true)
    val firstOf = (index: Int) => index * Span * 2
    new AsciiAdvanceTable(
      Array.tabulate(Span)(index => advances(firstOf(index))),
      Array.tabulate(Span)(index => measuredAlone(characters(index).toString, font, shapeOf, pairKerning)),
      Array.tabulate(Span * Span)(pair => measurable(pair * 2)),
      Array.tabulate(Span * Span)(pair => kernAfter(pair * 2)),
      triggers
    )

  private def measuredAlone(
    text: String,
    font: Font,
    shapeOf: (String, Font) => ShapedGlyphs,
    pairKerning: (Font, Char, Char) => Float
  ): Boolean =
    val advances   = new Array[Float](1)
    val kernAfter  = new Array[Float](1)
    val measurable = new Array[Boolean](1)
    StretchAdvances.measure(text, font, 0, advances, kernAfter, measurable, shapeOf, pairKerning, skipRuns = true)
    measurable(0)
