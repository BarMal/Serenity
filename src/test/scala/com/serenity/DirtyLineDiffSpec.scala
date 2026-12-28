package com.serenity

import com.serenity.richtext.{
  InlineMark,
  ParagraphRole,
  RichTextDocument,
  RichTextParagraph,
  RichTextPosition,
  RichTextRange
}
import com.serenity.state.models.{TextCaretStop, TextVisualLine}
import com.serenity.ui.layout.{DirtyLineDiff, DropCapSnapshots, TextLayoutSnapshot}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The dirty-line diff is the safety-critical half of dirty-region rendering: a row it reports clean keeps the pixels
  * an earlier frame left behind, so every input that can change a row's pixels has to make it dirty.
  */
class DirtyLineDiffSpec extends AnyFlatSpec with Matchers:

  private def visualLine(bufferLine: Int, text: String, startColumn: Int = 0): TextVisualLine =
    TextVisualLine(
      bufferLine = bufferLine,
      startColumn = startColumn,
      endColumn = startColumn + text.length,
      text = text,
      widthPx = text.length * 8.0f,
      caretStops = (0 to text.length).toVector.map(offset => TextCaretStop(startColumn + offset, offset * 8.0f))
    )

  private def snapshot(lines: Vector[TextVisualLine], panelWidthPx: Int = 320): TextLayoutSnapshot =
    TextLayoutSnapshot(
      visualLines = lines,
      panelWidthPx = panelWidthPx,
      lineHeightPx = 16,
      ascentPx = 13
    )

  private val threeLines = snapshot(
    Vector(
      visualLine(0, "alpha"),
      visualLine(1, "beta"),
      visualLine(2, "gamma")
    )
  )

  "DirtyLineDiff" should "mark every row dirty when there is no previous frame" in {
    DirtyLineDiff.dirtyRows(None, threeLines) shouldBe Set(0, 1, 2)
  }

  it should "report no dirty rows when nothing changed" in {
    DirtyLineDiff.dirtyRows(Some(threeLines), threeLines) shouldBe Set.empty[Int]
  }

  it should "report no dirty rows for an equal but distinct snapshot" in {
    val equalCopy = snapshot(
      Vector(
        visualLine(0, "alpha"),
        visualLine(1, "beta"),
        visualLine(2, "gamma")
      )
    )
    DirtyLineDiff.dirtyRows(Some(threeLines), equalCopy) shouldBe Set.empty[Int]
  }

  it should "mark only the edited row dirty when a character is typed mid-line" in {
    val edited = snapshot(
      Vector(
        visualLine(0, "alpha"),
        visualLine(1, "beXta"),
        visualLine(2, "gamma")
      )
    )
    DirtyLineDiff.dirtyRows(Some(threeLines), edited) shouldBe Set(1)
  }

  it should "mark every row dirty when the view scrolled down one line" in {
    val scrolled = snapshot(
      Vector(
        visualLine(1, "beta"),
        visualLine(2, "gamma"),
        visualLine(3, "delta")
      )
    )
    DirtyLineDiff.dirtyRows(Some(threeLines), scrolled) shouldBe Set(0, 1, 2)
  }

  it should "mark only the rows scrolled into view dirty when the pane grew" in {
    val taller = snapshot(
      Vector(
        visualLine(0, "alpha"),
        visualLine(1, "beta"),
        visualLine(2, "gamma"),
        visualLine(3, "delta"),
        visualLine(4, "epsilon")
      )
    )
    DirtyLineDiff.dirtyRows(Some(threeLines), taller) shouldBe Set(3, 4)
  }

  it should "report no dirty rows when the pane shrank but the surviving rows are unchanged" in {
    val shorter = snapshot(Vector(visualLine(0, "alpha"), visualLine(1, "beta")))
    DirtyLineDiff.dirtyRows(Some(threeLines), shorter) shouldBe Set.empty[Int]
  }

  it should "mark every row dirty when the pane width changed" in {
    val narrower = snapshot(threeLines.visualLines, panelWidthPx = 240)
    DirtyLineDiff.dirtyRows(Some(threeLines), narrower) shouldBe Set(0, 1, 2)
  }

  it should "mark every row dirty when the row metrics changed" in {
    val taller = threeLines.copy(lineHeightPx = 20)
    DirtyLineDiff.dirtyRows(Some(threeLines), taller) shouldBe Set(0, 1, 2)
  }

  it should "mark every row dirty when the layout mode changed" in {
    val measured = threeLines.copy(usesMeasuredLayout = true)
    DirtyLineDiff.dirtyRows(Some(threeLines), measured) shouldBe Set(0, 1, 2)
  }

  it should "mark rows dirty when their horizontal offset changed but the text did not" in {
    val shifted = snapshot(
      threeLines.visualLines.updated(1, threeLines.visualLines(1).copy(xOffsetPx = 12.0f))
    )
    DirtyLineDiff.dirtyRows(Some(threeLines), shifted) shouldBe Set(1)
  }

  it should "keep a row clean that moved along its buffer line but draws what it drew" in {
    // Typing earlier in a paragraph moves the rest of it along the line without changing what those rows draw.
    val moved = snapshot(threeLines.visualLines.updated(1, visualLine(1, "beta", startColumn = 7)))
    DirtyLineDiff.dirtyRows(Some(threeLines), moved) shouldBe Set.empty[Int]
  }

  it should "mark a row dirty that holds the same text with its glyphs placed elsewhere" in {
    // A kerning pair or ligature formed across an edit moves glyphs without changing the row's text.
    val line   = threeLines.visualLines(1)
    val kerned = line.copy(row = line.row.copy(caretXs = IArray(0.0f, 7.0f, 15.0f, 23.0f, 32.0f)))
    DirtyLineDiff.dirtyRows(Some(threeLines), snapshot(threeLines.visualLines.updated(1, kerned))) shouldBe Set(1)
  }

  it should "mark a row dirty that draws the same text from another buffer line" in {
    val other = snapshot(threeLines.visualLines.updated(1, visualLine(5, "beta")))
    DirtyLineDiff.dirtyRows(Some(threeLines), other) shouldBe Set(1)
  }

  "DirtyLineDiff with row style keys" should "report no dirty rows when neither layout nor style changed" in {
    val keys = Vector("plain", "plain", "plain")
    DirtyLineDiff.dirtyRows(Some(threeLines), threeLines, keys, keys) shouldBe Set.empty[Int]
  }

  it should "mark only the row whose style key changed when the cursor moved" in {
    val before = Vector("no-cursor", "cursor@2", "no-cursor")
    val after  = Vector("no-cursor", "no-cursor", "cursor@4")
    DirtyLineDiff.dirtyRows(Some(threeLines), threeLines, before, after) shouldBe Set(1, 2)
  }

  it should "union layout dirt and style dirt" in {
    val edited = snapshot(
      Vector(
        visualLine(0, "alpha!"),
        visualLine(1, "beta"),
        visualLine(2, "gamma")
      )
    )
    val before = Vector("plain", "plain", "plain")
    val after  = Vector("plain", "plain", "selected")
    DirtyLineDiff.dirtyRows(Some(threeLines), edited, before, after) shouldBe Set(0, 2)
  }

  it should "mark every row dirty when the style keys do not line up with the rows" in {
    val before = Vector("plain", "plain")
    val after  = Vector("plain", "plain", "plain")
    DirtyLineDiff.dirtyRows(Some(threeLines), threeLines, before, after) shouldBe Set(0, 1, 2)
  }

  it should "mark every row dirty when there is no previous frame even with matching style keys" in {
    val keys = Vector("plain", "plain", "plain")
    DirtyLineDiff.dirtyRows(None, threeLines, Vector.empty, keys) shouldBe Set(0, 1, 2)
  }

  "DirtyLineDiff.dilate" should "grow the dirty set by one row in each direction" in {
    DirtyLineDiff.dilate(Set(2), rowCount = 5) shouldBe Set(1, 2, 3)
  }

  it should "clamp dilation to the available rows" in {
    DirtyLineDiff.dilate(Set(0, 4), rowCount = 5) shouldBe Set(0, 1, 3, 4)
  }

  it should "leave an empty dirty set empty" in {
    DirtyLineDiff.dilate(Set.empty, rowCount = 5) shouldBe Set.empty[Int]
  }

  private def richDocument(texts: String*): RichTextDocument =
    RichTextDocument(texts.toList.map(text => RichTextParagraph.plain(text)))

  private def richSnapshot(document: RichTextDocument, lines: Vector[TextVisualLine]): TextLayoutSnapshot =
    snapshot(lines).copy(richTextDocument = Some(document))

  private def richLines(texts: String*): Vector[TextVisualLine] =
    texts.zipWithIndex.map((text, line) => visualLine(line, text)).toVector

  private def atStartOfParagraph(index: Int): RichTextRange =
    RichTextRange(RichTextPosition(index, 0), RichTextPosition(index, 0))

  "DirtyLineDiff with rich text" should "mark only the edited paragraph's row dirty (#1855)" in {
    val document = richDocument("alpha", "beta", "gamma")
    val before   = richSnapshot(document, richLines("alpha", "beta", "gamma"))
    val after    = richSnapshot(document.replaceRange(atStartOfParagraph(1), "x"), richLines("alpha", "xbeta", "gamma"))

    DirtyLineDiff.dirtyRows(Some(before), after) shouldBe Set(1)
  }

  private def wrapped(texts: String*): Vector[TextVisualLine] =
    texts
      .foldLeft((Vector.empty[TextVisualLine], 0)) {
        case ((rows, column), text) =>
          (rows :+ visualLine(0, text, startColumn = column), column + text.length)
      }
      ._1

  it should "keep the rows of an edited paragraph clean that draw what they drew, with their styling" in {
    // A key typed into a paragraph that wraps changes its row and moves the rest along; those keep their text and style.
    val document = richDocument("alpha beta gamma delta epsilon")
    val before   = richSnapshot(document, wrapped("alpha beta ", "gamma delta ", "epsilon"))
    val typed    = document.replaceRange(RichTextRange(RichTextPosition(0, 12), RichTextPosition(0, 12)), "x")
    val after    = richSnapshot(typed, wrapped("alpha beta ", "gxamma delta ", "epsilon"))

    DirtyLineDiff.dirtyRows(Some(before), after) shouldBe Set(1)
  }

  it should "mark a row of an edited paragraph dirty whose styling changed though its text only moved" in {
    val document = richDocument("alpha beta gamma delta epsilon")
    val before   = richSnapshot(document, wrapped("alpha beta ", "gamma delta ", "epsilon"))
    val typed    = document.replaceRange(RichTextRange(RichTextPosition(0, 12), RichTextPosition(0, 12)), "x")
    val bold     = typed.applyMark(RichTextRange(RichTextPosition(0, 25), RichTextPosition(0, 28)), InlineMark.Bold)
    val after    = richSnapshot(bold, wrapped("alpha beta ", "gxamma delta ", "epsilon"))

    DirtyLineDiff.dirtyRows(Some(before), after) shouldBe Set(1, 2)
  }

  it should "mark a restyled paragraph's row dirty although its text and layout are unchanged" in {
    val document = richDocument("alpha", "beta", "gamma")
    val before   = richSnapshot(document, richLines("alpha", "beta", "gamma"))
    val bold =
      document.applyMark(RichTextRange(RichTextPosition(1, 0), RichTextPosition(1, 4)), InlineMark.Bold)
    val after = richSnapshot(bold, richLines("alpha", "beta", "gamma"))

    DirtyLineDiff.dirtyRows(Some(before), after) shouldBe Set(1)
  }

  it should "report no dirty rows for an equal document that is a different instance" in {
    val before = richSnapshot(richDocument("alpha", "beta"), richLines("alpha", "beta"))
    val after  = richSnapshot(richDocument("alpha", "beta"), richLines("alpha", "beta"))

    DirtyLineDiff.dirtyRows(Some(before), after) shouldBe Set.empty[Int]
  }

  it should "mark every row dirty when the paragraph count changes" in {
    val before = richSnapshot(richDocument("alpha", "beta"), richLines("alpha", "beta"))
    val after  = richSnapshot(richDocument("alpha", "beta", "gamma"), richLines("alpha", "beta", "gamma"))

    DirtyLineDiff.dirtyRows(Some(before), after) shouldBe Set(0, 1, 2)
  }

  it should "mark the rows from a changed paragraph role down, since a heading size moves what follows" in {
    val document = richDocument("alpha", "beta", "gamma")
    val before   = richSnapshot(document, richLines("alpha", "beta", "gamma"))
    val heading  = document.setParagraphRole(atStartOfParagraph(1), ParagraphRole.Heading(1))
    val after    = richSnapshot(heading, richLines("alpha", "beta", "gamma"))

    DirtyLineDiff.dirtyRows(Some(before), after) shouldBe Set(1, 2)
  }

  it should "mark the rows below a row whose measured height changed" in {
    val document = richDocument("alpha", "beta", "gamma")
    val before   = richSnapshot(document, richLines("alpha", "beta", "gamma"))
    val tallLine = visualLine(0, "alpha")
    val taller   = richLines("alpha", "beta", "gamma").updated(0, tallLine.copy(row = tallLine.row.copy(heightPx = 30)))
    val bold =
      document.applyMark(RichTextRange(RichTextPosition(0, 0), RichTextPosition(0, 5)), InlineMark.Bold)
    val after = richSnapshot(bold, taller)

    DirtyLineDiff.dirtyRows(Some(before), after) shouldBe Set(0, 1, 2)
  }

  "DirtyLineDiff with a drop cap" should "repaint the whole glyph span when only a later row of it changed" in {
    val before = DropCapSnapshots.snapshot(DropCapSnapshots.dropCap(3, rows = 5), DropCapSnapshots.body(2))
    val after = before.copy(visualLines =
      before.visualLines.updated(2, before.visualLines(2).copy(row = before.visualLines(2).row.copy(text = "edited")))
    )

    DirtyLineDiff.dirtyRows(Some(before), after) shouldBe Set(0, 1, 2)
  }

  it should "leave the rows beneath the glyph alone when nothing in the span changed" in {
    val before = DropCapSnapshots.snapshot(DropCapSnapshots.dropCap(3, rows = 5), DropCapSnapshots.body(2))
    val after = before.copy(visualLines =
      before.visualLines.updated(4, before.visualLines(4).copy(row = before.visualLines(4).row.copy(text = "edited")))
    )

    DirtyLineDiff.dirtyRows(Some(before), after) shouldBe Set(4)
  }

  it should "repaint the span a row's key change falls in" in {
    val snapshot = DropCapSnapshots.snapshot(DropCapSnapshots.dropCap(3, rows = 5), DropCapSnapshots.body(2))
    val before   = Vector.fill(7)("plain")

    DirtyLineDiff.dirtyRows(Some(snapshot), snapshot, before, before.updated(1, "selected")) shouldBe Set(0, 1, 2)
  }
