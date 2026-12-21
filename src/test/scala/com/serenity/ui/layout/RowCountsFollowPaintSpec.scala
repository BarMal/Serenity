package com.serenity.ui.layout

import com.serenity.config.MarkdownViewMode
import com.serenity.lsp.config.LanguageId
import com.serenity.richtext.{
  InlineMark,
  ParagraphRole,
  RichTextDocument,
  RichTextParagraph,
  RichTextRun,
  RichTextStyle
}
import com.serenity.rope.Balance
import com.serenity.state.models.{Buffer, BufferId, RichTextState, Viewport}
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.theme.RichTextStyling
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Regression coverage for #1917 (a), fixed by #2040: the rows centring and scrolling count are the rows the snapshot
  * paints, wrapped once -- counting reads the cache entries painting left and adds none of its own.
  */
class RowCountsFollowPaintSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(1)

  private val sentence =
    "lorem ipsum dolor sit amet consectetur adipiscing elit sed do eiusmod tempor incididunt ut labore et dolore magna"

  private val large  = RichTextStyle.empty.withFontSize(30.0f).withMark(InlineMark.Bold)
  private val serif  = RichTextStyle.empty.withFontFamily("Serif").withFontSize(22.0f)
  private val italic = RichTextStyle.empty.withMark(InlineMark.Italic)

  private val paragraphCount = 20

  /** Paragraph `index` takes a different shape in turn: plain, large, mixed-run, drop cap, heading. Each starts with
    * its own index, so no two share a wrap.
    */
  private def paragraph(index: Int): RichTextParagraph =
    val text = s"$index $sentence $sentence"
    index % 5 match
      case 0 => RichTextParagraph.plain(text)
      case 1 => RichTextParagraph(List(RichTextRun(text, large)))
      case 2 => RichTextParagraph(List(RichTextRun(s"$index $sentence", italic), RichTextRun(" " + sentence, serif)))
      case 3 => RichTextParagraph.plain(text, role = ParagraphRole.dropCap(lines = 3))
      case _ => RichTextParagraph.plain(s"$index $sentence", role = ParagraphRole.Heading(2))

  private val document = RichTextDocument(List.tabulate(paragraphCount)(paragraph))

  private def paintedRows(snapshot: TextLayoutSnapshot): Map[Int, Int] =
    snapshot.visualLines.groupBy(_.bufferLine).view.mapValues(_.length).toMap

  private val font = AwtFonts.spec(AwtFonts.previewTextFont(FontLoader.FontConfig()))

  "Row counts of a rich document" should "be the rows the snapshot paints, from the wraps painting cached" in {
    for width <- List(300, 400, 600) do
      val cache = TestMeasure.wrapCache()
      val buffer = Buffer
        .fromString(bufferId, document.plainText)
        .copy(
          richText = RichTextState().withSyncedDocument(Some(document), 0L),
          viewport = Viewport(topLine = 0, leftColumn = 0, visibleColumns = 60, visibleLines = 100000)
        )
      val snapshot = TextLayoutSnapshot.fromBuffer(
        buffer,
        width,
        font,
        proseScale = RichTextStyling.proseZoom(font.sizePt),
        wrapCache = cache
      )
      val painted = paintedRows(snapshot)
      val entries = cache.size
      val counts  = VisualRowCounts.forBuffer(buffer, width, font, None, false, cache)
      withClue(s"width=$width: ") {
        (0 until paragraphCount).map(line => line -> counts.rowsIn(line)).toMap shouldBe painted
        cache.size shouldBe entries
        entries shouldBe paragraphCount
      }
  }

  private val markdown = (0 until 12)
    .map { n =>
      n % 4 match
        case 0 => s"# Heading $n with **strong** words"
        case 1 => s"Body $n with *emphasis*, `code` and ~~struck~~ text. " + sentence
        case 2 => s"| col a $n | col **b** | c |"
        case _ => s"| ${"x" * 30} $n | y | ${"z" * 20} |"
    }
    .mkString("\n")

  "Row counts of Markdown on a cell grid" should "be the rows the snapshot paints, from the wraps painting cached" in {
    val cell = Some(CellMetrics.cellUnit)
    for
      width <- List(20, 40, 70)
      live  <- List(false, true)
      mode  <- List(MarkdownViewMode.Read, MarkdownViewMode.LivePreview)
    do
      val plain = Buffer.fromString(bufferId, markdown)
      val buffer = plain.copy(
        document = plain.document.copy(language = Some(LanguageId.Markdown)),
        viewport = Viewport(topLine = 0, leftColumn = 0, visibleColumns = width, visibleLines = 100000)
      )
      val cache = TestMeasure.wrapCache()
      val snapshot = TextLayoutSnapshot.fromBuffer(
        buffer,
        width,
        font,
        cellMetricsOverride = cell,
        forceCellLayout = true,
        wrapCache = cache,
        markdownViewMode = mode,
        markdownLiveOnCells = live
      )
      val painted = paintedRows(snapshot)
      val entries = cache.size
      val counts =
        VisualRowCounts.forBuffer(
          buffer,
          width,
          font,
          cell,
          true,
          cache,
          markdownViewMode = mode,
          markdownLiveOnCells = live
        )
      withClue(s"width=$width mode=$mode live=$live: ") {
        (0 until 12).map(line => line -> counts.rowsIn(line)).toMap shouldBe painted
        cache.size shouldBe entries
      }
  }
