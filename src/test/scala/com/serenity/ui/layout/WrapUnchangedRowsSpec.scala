package com.serenity.ui.layout

import scala.util.Random

import com.serenity.state.models.TextVisualLine
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.layout.WrapFixtures.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How many leading rows of a line's last wrap an edit cannot change (#3134): column paging keeps a column that closed
  * on one of those rows instead of re-paging from the start of the edited paragraph.
  */
class WrapUnchangedRowsSpec extends AnyFlatSpec with Matchers:

  final private case class Placing(layout: Layout, widthPx: Int):
    private val memos  = TestMeasure.layoutMemos()
    val font           = AwtFonts.spec(layout.font)
    val cellMetrics    = layout.cellMetrics.getOrElse(TestMeasure.cellMetrics(layout.font))
    val measuredLayout = LineLayout.measuredLayoutFor(font, layout.forceCellLayout, RichTextContext.plain, memos)

    def rows(text: String, cache: WrappedLineCache, maxRows: Int = Int.MaxValue): Vector[TextVisualLine] =
      LineLayout.placedWrappedLine(
        0,
        text,
        widthPx,
        font,
        measuredLayout,
        cellMetrics,
        maxRows,
        RichTextContext.plain,
        cache
      )

    def unchanged(text: String, cache: WrappedLineCache, editStart: Int): Option[Int] =
      LineLayout.unchangedRowsBefore(
        0,
        text,
        widthPx,
        font,
        measuredLayout,
        cellMetrics,
        RichTextContext.plain,
        cache,
        editStart
      )

  private def placing(rnd: Random, layout: Layout): Placing =
    Placing(layout, layout.charWidthPx * (8 + rnd.nextInt(80)))

  /** An edit of `text` wrapped as `rows`: half of them where an edit matters to wrapping (a row boundary, a space
    * beside one, a row's first word), half replacing up to 200 characters anywhere with up to 200 others, past what an
    * incremental rewrap resumes from.
    */
  private def anEdit(rnd: Random, text: String, rows: Vector[TextVisualLine]): Edit =
    if rnd.nextBoolean() then edit(rnd, text, rows)
    else
      val at       = rnd.nextInt(text.length + 1)
      val removed  = rnd.nextInt(math.min(text.length - at, 200) + 1)
      val inserted = if rnd.nextBoolean() then "" else paragraph(rnd, 1 + rnd.nextInt(200)).take(1 + rnd.nextInt(200))
      Edit(at, removed, inserted)

  "The rows an edit leaves unchanged" should "equal the edited text's wrap, row-limited or not, in every layout" in {
    info(s"$Cases edits across ${layouts.length} layouts")
    val rnd = Random(20261226L)
    val counted = (0 until Cases).map { _ =>
      val layout    = layouts(rnd.nextInt(layouts.length))
      val place     = placing(rnd, layout)
      val text      = paragraph(rnd, 40 + rnd.nextInt(1500))
      val cache     = TestMeasure.wrapCache()
      val old       = place.rows(text, cache)
      val change    = anEdit(rnd, text, old)
      val editStart = change.start
      val after     = change.applyTo(text)
      val kept      = place.unchanged(text, cache, editStart).getOrElse(fail(s"${layout.name}: no count for $text"))
      val maxRows   = 1 + rnd.nextInt(old.length)
      val limited   = math.min(kept, maxRows)
      withClue(s"${layout.name} width=${place.widthPx} editStart=$editStart kept=$kept text=$text after=$after: ") {
        bitwise(place.rows(after, TestMeasure.wrapCache()).take(kept)) shouldBe bitwise(old.take(kept))
        bitwise(place.rows(after, TestMeasure.wrapCache(), maxRows).take(limited)) shouldBe bitwise(old.take(limited))
      }
      layout.name -> kept
    }
    counted.groupMap(_._1)(_._2).foreach((name, kept) => withClue(s"$name: ")(kept.exists(_ > 1) shouldBe true))
  }

  they should "be counted, as after a whole-line wrap, for a line a pager placed row-limited that finished under its limit" in {
    val rnd = Random(20261227L)
    (0 until Cases / 4).foreach { _ =>
      val layout    = layouts(rnd.nextInt(layouts.length))
      val place     = placing(rnd, layout)
      val text      = paragraph(rnd, 40 + rnd.nextInt(1500))
      val whole     = TestMeasure.wrapCache()
      val rowCount  = place.rows(text, whole).length
      val paged     = TestMeasure.wrapCache()
      val editStart = rnd.nextInt(text.length + 1)
      place.rows(text, paged, maxRows = rowCount + 1 + rnd.nextInt(5)).length shouldBe rowCount
      withClue(s"${layout.name} width=${place.widthPx} editStart=$editStart text=$text: ")(
        place.unchanged(text, paged, editStart) shouldBe place.unchanged(text, whole, editStart)
      )
    }
  }

  they should "be counted for none of a line whose wrap was only ever cut short at a row limit" in {
    val place = Placing(layouts.head, layouts.head.charWidthPx * 20)
    val text  = paragraph(Random(7L), 600)
    val cache = TestMeasure.wrapCache()
    place.rows(text, cache, maxRows = 2).length shouldBe 2
    place.unchanged(text, cache, text.length) shouldBe None
  }

  they should "be counted for none of a line never wrapped, or one an incremental rewrap cannot resume" in {
    val place = Placing(layouts.head, layouts.head.charWidthPx * 20)
    val cache = TestMeasure.wrapCache()
    place.unchanged("never wrapped here", cache, 0) shouldBe None
    val dictionarySegmented = "日本語のテキストを長く続けて折り返させる" * 4
    place.rows(dictionarySegmented, cache)
    place.unchanged(dictionarySegmented, cache, dictionarySegmented.length) shouldBe None
  }
