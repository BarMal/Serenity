package com.serenity.ui.layout

import scala.util.Random

import com.serenity.state.models.MeasuredRow
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.layout.WrapFixtures.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** In proportional text a tab advances to the next tab stop, as it does in a code font's cells: stops sit every
  * `tabSize` spaces of the base font, counted from the start of the visual row (owner, #2618 comment 8096414696).
  */
class MeasuredTabStopsSpec extends AnyFlatSpec with Matchers:

  private val serif   = layouts.find(_.name == "serif").getOrElse(fail("WrapFixtures has no serif layout"))
  private val spacePx = TestMeasure.measurer.glyphWidthPx(AwtFonts.spec(serif.font), " ")

  private def keyWith(text: String, tabSize: Int, widthPx: Int): WrappedLineKey =
    val key = keyFor(text, serif, widthPx)
    key.copy(resolver = key.resolver.copy(tabSize = tabSize))

  private def rowAt(text: String, tabSize: Int, widthPx: Int, start: Int, exact: Boolean): WrappedRow =
    val spec      = keyWith(text, tabSize, widthPx)
    val memos     = TestMeasure.layoutMemos()
    val measuring = memos.measuring(spec.measuredLayout)
    val window =
      if exact then ParagraphMeasurement.assembled(spec, None, measuring, memos.boundaries)
      else ParagraphMeasurement(spec, 0, Int.MaxValue, measuring, memos.boundaries)
    TextLayoutSnapshot.wrapRow(spec, window, start, 0, memos)

  private def caretAt(row: MeasuredRow, offset: Int): Float =
    val index = row.caretOffsets.indexOf(offset)
    if index < 0 then fail(s"no caret at $offset in ${row.text}") else row.caretXs(index)

  private def nextStop(xPx: Float, stopPx: Float): Float =
    (math.floor(xPx / stopPx + 1e-4).toFloat + 1.0f) * stopPx

  /** Every tab in `row` whose caret after it is not the next stop after its caret before it. */
  private def offStop(row: MeasuredRow, tabSize: Int): Vector[(Int, Float, Float)] =
    val stopPx = tabSize * spacePx
    row.text.indices.toVector.filter(row.text(_) == '\t').flatMap { tab =>
      val before   = caretAt(row, tab)
      val after    = caretAt(row, tab + 1)
      val expected = nextStop(before, stopPx)
      Option.when(math.abs(after - expected) > 0.01f)((tab, after, expected))
    }

  private val texts = Vector("a\tb", "wide words\tb", "ab\tc\td\te", "\tindented", "x\t\ty")

  "a tab in a measured row" should "end at the next tab stop, by the advances and by the exact search" in {
    val misses = for
      text    <- texts
      tabSize <- Vector(2, 4, 8)
      exact   <- Vector(false, true)
      row = rowAt(text, tabSize, 4000, 0, exact).row
      miss <- offStop(row, tabSize)
    yield (text, tabSize, exact, miss)
    misses shouldBe Vector.empty
  }

  it should "count its stops from the start of its own visual row on a wrapped continuation row" in {
    val text  = ("lorem ipsum dolor " * 12) + "a\tb\tc " + ("sit amet " * 8)
    val first = rowAt(text, 4, 400, 0, exact = false)
    val rows = Iterator
      .iterate(first)(previous => rowAt(text, 4, 400, previous.endColumn, exact = false))
      .takeWhile(_.row.text.nonEmpty)
      .take(40)
      .toVector
    val tabbed = rows.filter(row => row.row.startColumn > 0 && row.row.text.contains('\t'))
    tabbed should not be empty
    tabbed.flatMap(row => offStop(row.row, 4)) shouldBe Vector.empty
  }

  "the exact search" should "end every row with tabs where the advances do" in {
    val random = new Random(3150L)
    val words  = Vector("the", "a\tb", "office", "\tx", "waffle", "fi", "quiet", "jy", "Ta", "x\t\ty")
    val disagreements = (0 until 200).flatMap { n =>
      val width      = 180 + random.nextInt(700)
      val tabSize    = Vector(2, 4, 8)(n % 3)
      val text       = Iterator.continually(words(random.nextInt(words.length))).take(80).mkString(" ")
      val byAdvances = rowAt(text, tabSize, width, 0, exact = false).endColumn
      val byExact    = rowAt(text, tabSize, width, 0, exact = true).endColumn
      Option.when(byAdvances != byExact)((width, tabSize, text.take(byAdvances + 4), byAdvances, byExact))
    }
    disagreements shouldBe Nil
  }

  "an unwrapped line scrolled past its start" should "keep its tab stops where they are along the line" in {
    val line     = "abcd\tef\tgh\tij"
    val font     = AwtFonts.spec(serif.font)
    val cells    = TestMeasure.cellMetrics(serif.font)
    val richText = RichTextContext.plain.copy(tabSize = 4)
    def stopsFrom(leftColumn: Int): Map[Int, Float] =
      LineLayout
        .unwrappedLine(
          0,
          line,
          com.serenity.state.models.Viewport(leftColumn = leftColumn, visibleLines = 10, visibleColumns = 80),
          4000,
          font,
          measuredLayout = true,
          cells,
          richText,
          TestMeasure.wrapCache()
        )
        .flatMap(_.caretStops.map(stop => stop.column -> stop.xPx))
        .toMap
    val whole    = stopsFrom(0)
    val scrolled = stopsFrom(2)
    val moved = scrolled.toVector.sortBy(_._1).flatMap { (column, x) =>
      val expected = whole(column) - whole(2)
      Option.when(math.abs(x - expected) > 0.05f)((column, x, expected))
    }
    moved shouldBe Vector.empty
  }
