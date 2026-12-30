package com.serenity

import com.serenity.config.{AppConfig, WrapColumn}
import com.serenity.lsp.config.LanguageId
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.{TextRowMetrics, VisualRowCounts}
import com.serenity.ui.theme.HeadingSettings
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Highlighted Markdown source sets headings, list markers, quotes and code in a bold or slanted face, which is wider
  * or narrower than the text's own. The caret is drawn at the measured end of a row, so the ink has to end there too
  * (#3261).
  */
class HighlightedMarkdownCaretSpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  private val scale = 2.0

  /** How far a glyph's ink stops short of its advance, or a slanted one's reaches past it. */
  private val bearingPx = 3.0

  private val lines = List(
    "a heading"                  -> "## If something goes wrong while the mill is flooded",
    "a heading of another level" -> "##### Weeding and mending and millwork undid",
    "a list item"                -> "- mill",
    "a numbered item"            -> "1234567890. mill",
    "a quotation"                -> "> The miller would not have minded being remembered",
    "code at the end"            -> "The miller ran `mill wheel and flood and wheel and flood`",
    "code in a heading"          -> "# The `mill wheel and flood and wheel` flooded",
    "plain text"                 -> "The miller would not have minded being remembered"
  )

  private def state(text: String, configured: AppConfig => AppConfig = identity): AppState =
    val base = stateOf(text, CursorPosition(0, 0), language = Some(LanguageId.Markdown))
    base.copy(persisted =
      base.persisted.copy(config =
        configured(
          withMargins(AppConfig.conventional.withoutStatusLine.withSyntaxHighlighting(true)).withWordWrap(true)
        )
      )
    )

  /** The row, where its ink ends and where the caret after its last character is drawn, in logical pixels. */
  private def rowEnds(state: AppState): Vector[(TextVisualLine, Double, Double)] =
    val (frame, planned) = coldWithPlan(state, scale)
    val plan             = planned.getOrElse(fail("expected an editor frame"))
    val snapshot         = plan.snapshots(paneId)
    val content          = plan.paneLayouts(paneId).contentRect
    val metrics = TextRowMetrics.forSnapshot(content, cellMetrics, snapshot, measured = snapshot.usesMeasuredLayout)
    val pixels  = frame.rgbPixels
    val left    = cellMetrics.toPixelX(content.x)
    val right   = math.min(frame.widthPx - 1, (cellMetrics.toPixelX(content.right) * scale).toInt - 1)

    snapshot.usesMeasuredLayout shouldBe true
    snapshot.visualLines.zipWithIndex.map { (row, index) =>
      val top    = math.ceil(metrics.lineTopPx(index) * scale).toInt
      val bottom = math.floor((metrics.lineTopPx(index) + metrics.rowHeightPx(index)) * scale).toInt
      val inkEnd = (right to (left * scale).toInt by -1)
        .find(x => (top until bottom).exists(y => pixels(y * frame.widthPx + x) != pixels(y * frame.widthPx + right)))
        .fold(0.0)(x => (x + 1) / scale)
      (row, inkEnd, left + row.xForColumn(row.endColumn).getOrElse(row.widthPx).toDouble)
    }

  private def caretsEndWithInk(state: AppState): Unit =
    rowEnds(state).filter(_._1.text.trim.nonEmpty).foreach { (row, inkEnd, caret) =>
      // The space a wrapped row ends in has an advance and no ink.
      if !row.text.last.isWhitespace then withClue(s"'${row.text}': ")(caret shouldBe inkEnd +- bearingPx)
    }

  lines.foreach { (name, line) =>
    s"The caret after $name" should "be drawn where the painted text ends" in
      caretsEndWithInk(state(line))
  }

  private val longHeading = "## " + "The miller and the wheel and the flood and the field " * 4 + "end"
  private val longQuote   = "> " + "The miller and the wheel and the flood and the field " * 4 + "end"

  private val narrow = (config: AppConfig) => config.withWrapColumn(WrapColumn.Cells(40))

  List("heading" -> longHeading, "quotation" -> longQuote).foreach { (name, text) =>
    s"A $name that wraps" should "be drawn as measured on every row" in {
      val wrapped = state(text, narrow)
      val rows    = rowEnds(wrapped)
      rows.length should be > 2
      caretsEndWithInk(wrapped)
      // A row ending in a space ends its ink one space before the caret, never past it.
      rows.foreach((row, inkEnd, caret) => withClue(s"'${row.text}': ")(inkEnd should be <= caret + bearingPx))
    }
  }

  "The rows a line counts as" should "be the rows it paints, whichever faces it is set in" in {
    // Lines of every length near the wrap width, so some are one row in the text's own face and two in the heading's.
    val differ = (60 to 140).count { length =>
      val shown    = state("## " + ("mill and wheel and flood " * 6).take(length).trim)
      val snapshot = coldWithPlan(shown)._2.getOrElse(fail("expected an editor frame")).snapshots(paneId)
      def counted(headings: HeadingSettings): Int =
        VisualRowCounts
          .forBuffer(
            shown.persisted.buffers(bufferId),
            snapshot.panelWidthPx,
            textFont,
            Some(cellMetrics),
            forceCellLayout = false,
            TestMeasure.wrapCache(),
            headings = headings
          )
          .rowsIn(0)
      withClue(s"$length characters: ")(counted(shown.layoutHeadingSettings) shouldBe snapshot.visualLines.length)
      counted(shown.effectiveHeadingSettings) != snapshot.visualLines.length
    }
    differ should be > 0
  }

  "Markdown that is not highlighted" should "be drawn as measured too" in
    caretsEndWithInk(state(lines.map(_._2).mkString("\n"), _.withSyntaxHighlighting(false)))
