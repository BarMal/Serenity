package com.serenity.ui.layout

import com.serenity.rope.Balance
import com.serenity.state.models.{Buffer, BufferId, Viewport}
import com.serenity.testkit.{AwtFonts, TestMeasure}
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.theme.RichTextStyling
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A plain buffer's line heights are read off its row counts where its rows are a base line each, and off a wrap where
  * a fallback font may paint them taller; either way they are the pixels the snapshot's rows stack to (#1917).
  */
class PaneHeightsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val font = AwtFonts.spec(AwtFonts.previewTextFont(FontLoader.FontConfig()))

  private val text = Vector(
    "plain ascii " * 20,
    "",
    "short",
    "na\u00efve caf\u00e9 r\u00e9sum\u00e9 " * 10,
    "\u4f60\u597d\u4e16\u754c " * 30,
    "emoji \ud83d\ude00 in a line " * 8
  ).mkString("\n")

  "The pixel heights of a plain buffer" should "be the pixels its painted rows stack to" in {
    for width <- List(200, 400, 800) do
      val cache = TestMeasure.wrapCache()
      val buffer = Buffer
        .fromString(BufferId(1), text)
        .copy(viewport = Viewport(topLine = 0, leftColumn = 0, visibleColumns = 80, visibleLines = 100000))
      val snapshot = TextLayoutSnapshot.fromBuffer(
        buffer,
        width,
        font,
        proseScale = RichTextStyling.proseZoom(font.sizePt),
        wrapCache = cache
      )
      val stacking = com.serenity.state.models.RowStacking(snapshot.lineHeightPx, snapshot.usesMeasuredLayout)
      val painted  = snapshot.visualLines.groupBy(_.bufferLine).view.mapValues(_.map(stacking.bandPx).sum).toMap
      val rows     = VisualRowCounts.forBuffer(buffer, width, font, None, false, cache)
      val heights = PaneHeights.forBuffer(
        buffer,
        width,
        font,
        None,
        false,
        RichTextContext.forBuffer(buffer, font, true),
        cache,
        rows
      )
      withClue(s"width=$width: ") {
        (0 until buffer.document.content.lineCount).map(line => line -> heights.linePx.rowsIn(line)).toMap shouldBe
          painted
      }
  }
