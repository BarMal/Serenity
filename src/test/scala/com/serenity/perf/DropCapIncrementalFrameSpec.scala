package com.serenity.perf

import com.serenity.keystroke.events.{InsertChar, MoveDown, MoveUp, PageDown, PageUp, ScrollDown, ScrollUp}
import com.serenity.richtext.{ParagraphRole, RichTextDocument, RichTextParagraph, RichTextRun}
import com.serenity.spellcheck.{DictionaryLoader, SpellChecker}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A drop cap's glyph is one opaque box over several rows, painted by its first row only. Every frame that changes a
  * row under the box must therefore repaint all of them, or the glyph is wiped, or left standing over text that moved.
  * Frames are compared with cold ones as [[ColdFrameHarness]] describes.
  */
class DropCapIncrementalFrameSpec extends AnyFlatSpec with Matchers with ColdFrameHarness:

  private def words(count: Int, seed: String): String =
    (1 to count).map(n => s"${seed}word$n").mkString(" ")

  private def dropCapParagraph(lines: Int, wordCount: Int, seed: String): RichTextParagraph =
    RichTextParagraph(List(RichTextRun(words(wordCount, seed))), role = ParagraphRole.dropCap(lines))

  private def bodyParagraph(wordCount: Int, seed: String): RichTextParagraph =
    RichTextParagraph(List(RichTextRun(words(wordCount, seed))))

  /** Drop cap paragraphs of `wordCount` words, each followed by two body paragraphs. */
  private def novel(lines: Int, wordCount: Int, chapters: Int = 30): RichTextDocument =
    RichTextDocument(
      (1 to chapters).toList.flatMap { chapter =>
        List(
          dropCapParagraph(lines, wordCount, s"c$chapter"),
          bodyParagraph(70, s"b$chapter"),
          bodyParagraph(30, s"d$chapter")
        )
      }
    )

  private val scales = List(1.0, 2.0)

  for
    lines <- List(2, 3, 4, 6)
    scale <- scales
  do
    s"Scrolling past a $lines-line drop cap shorter than its glyph at ${scale}x" should
      "draw what a cold frame draws at every step" in {
        val session = Session(novel(lines, wordCount = 9), scale)
        (1 to 14).foreach(n => session(ScrollDown(1), s"down $n"))
        (1 to 16).foreach(n => session(ScrollUp(1), s"up $n"))
        (1 to 6).foreach(n => session(ScrollDown(3), s"down by three $n"))
        (1 to 6).foreach(n => session(ScrollUp(3), s"up by three $n"))
        (1 to 4).foreach(n => session(PageDown, s"page down $n"))
        (1 to 4).foreach(n => session(PageUp, s"page up $n"))
        session.mismatches shouldBe empty
      }

  for
    lines <- List(2, 3, 4, 6)
    scale <- scales
  do
    s"Scrolling past a $lines-line drop cap that wraps beyond its glyph at ${scale}x" should
      "draw what a cold frame draws at every step" in {
        val session = Session(novel(lines, wordCount = 70), scale)
        (1 to 25).foreach(n => session(ScrollDown(1), s"down $n"))
        (1 to 25).foreach(n => session(ScrollUp(1), s"up $n"))
        (1 to 4).foreach(n => session(PageDown, s"page down $n"))
        (1 to 4).foreach(n => session(PageUp, s"page up $n"))
        session.mismatches shouldBe empty
      }

  for
    lines <- List(2, 3, 4, 6)
    scale <- scales
  do
    s"Typing on the later rows of a $lines-line drop cap paragraph at ${scale}x" should
      "draw what a cold frame draws at every step" in {
        val session = Session(novel(lines, wordCount = 90), scale)
        List(100, 220, 330).foreach { column =>
          session.placeCursor(0, column)
          "ab".foreach(char => session(InsertChar(char), s"type '$char' at column $column"))
        }
        session.mismatches shouldBe empty
      }

  for
    lines <- List(2, 3, 4, 6)
    scale <- scales
  do
    s"Moving the cursor between the rows of a $lines-line drop cap paragraph at ${scale}x" should
      "draw what a cold frame draws at every step" in {
        val session = Session(novel(lines, wordCount = 90), scale)
        session.placeCursor(0, 20)
        (1 to 8).foreach(n => session(MoveDown, s"down $n"))
        (1 to 8).foreach(n => session(MoveUp, s"up $n"))
        session.mismatches shouldBe empty
      }

  private def withoutDropCaps(document: RichTextDocument): RichTextDocument =
    RichTextDocument(document.paragraphs.map(_.copy(role = ParagraphRole.Body)))

  /** What one typed key's frame drew: the rows it counted, how many rows show other text after it (the typed row, and
    * every row a word moved onto when it rewrapped the paragraph, which any layout must redraw) and, for a failure's
    * clue, what its plan made dirty.
    */
  final private case class TypedFrame(rows: Long, rewritten: Int, clue: String):
    def beyondText: Long = rows - rewritten

  private def typedFrame(document: RichTextDocument, line: Int, column: Int, spellLands: Boolean = false): TypedFrame =
    val session = Session(document, scale = 1.0)
    session.markModified()
    session.placeCursor(line, column)
    val before = session.rowTexts
    if spellLands then
      session.landingBefore(InsertChar('x'), s"a spell check lands, then type at line $line, column $column")(
        SpellChecker.refreshDiagnostics(_, spellSnapshot)
      )
    else session(InsertChar('x'), s"type at line $line, column $column")
    session.mismatches shouldBe empty
    val plan = session.planOfLastFrame
    val dirty =
      plan.fold("no plan")(_.dirtyRowsByPane.toList.map((pane, rows) => s"$pane: ${rows.toList.sorted}").mkString("; "))
    val ink       = plan.fold("")(_.inkModes.toList.map((pane, mode) => s"$pane: $mode").mkString("; "))
    val counts    = session.lastFrameCounts.values.filter(_._2 != 0).toList.map((counter, n) => s"$counter=$n").sorted
    val after     = session.rowTexts
    val rewritten = after.indices.count(row => !before.lift(row).contains(after(row)))
    TypedFrame(
      session.rowsDrawnByLastFrame,
      rewritten,
      s"${session.rowsDrawnByLastFrame} rows drawn, $rewritten rewritten; dirty $dirty; ink $ink; counts ${counts.mkString(" ")}"
    )

  private def rowsDrawnTyping(document: RichTextDocument, line: Int, column: Int, spellLands: Boolean = false): Long =
    typedFrame(document, line, column, spellLands).rows

  private lazy val spellSnapshot =
    DictionaryLoader.loadSnapshot(baseConfig.languageToolsConfig.spellCheck, WarmDictionary.cacheFor(baseConfig))

  for lines <- List(2, 3, 6) do
    s"Typing in a $lines-line drop cap paragraph" should
      "draw no more than the glyph's rows beyond what the same paragraph without the cap draws, past the rows whose text changed" in {
        val capped   = novel(lines, wordCount = 90)
        val uncapped = withoutDropCaps(capped)
        List(20, 100, 220, 330, 500).foreach { column =>
          val (withCap, withoutCap) = (typedFrame(capped, 0, column), typedFrame(uncapped, 0, column))
          val extra                 = withCap.beyondText - withoutCap.beyondText
          withClue(s"typing at column $column (capped: ${withCap.clue}; uncapped: ${withoutCap.clue}): ")(
            extra should be <= lines.toLong
          )
        }
      }

  for lines <- List(2, 3, 6) do
    s"Typing in a $lines-line drop cap paragraph as a spell check lands" should
      "draw no more than the glyph's rows beyond what the same paragraph without the cap draws, past the rows whose text changed" in {
        val capped   = novel(lines, wordCount = 90)
        val uncapped = withoutDropCaps(capped)
        List(20, 100, 220, 330, 500).foreach { column =>
          val (withCap, withoutCap) =
            (typedFrame(capped, 0, column, spellLands = true), typedFrame(uncapped, 0, column, spellLands = true))
          val extra = withCap.beyondText - withoutCap.beyondText
          withClue(s"typing at column $column (capped: ${withCap.clue}; uncapped: ${withoutCap.clue}): ")(
            extra should be <= lines.toLong
          )
        }
      }

  "Typing in a body paragraph away from every drop cap" should "draw as many rows as with no drop caps at all" in {
    val capped = novel(3, wordCount = 90)

    rowsDrawnTyping(capped, 1, 300) shouldBe rowsDrawnTyping(withoutDropCaps(capped), 1, 300)
  }
