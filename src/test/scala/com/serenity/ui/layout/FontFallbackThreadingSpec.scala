package com.serenity.ui.layout

import com.serenity.rope.Balance
import com.serenity.state.models.{Buffer, BufferId}
import com.serenity.testkit.{BundledFontSpecs, TestMeasure}
import com.serenity.ui.fonts.FontFallback
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #1866: the configured fallback families reach every layout entry point, so rows are counted, wrapped and cached for
  * the fonts that will draw them.
  */
class FontFallbackThreadingSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val sizePx = 14.0f

  private val fallback = FontFallback(Vector(BundledFontSpecs.fallbackTest(sizePx).family))
  private val font     = BundledFontSpecs.proseTest(sizePx)
  private val buffer   = Buffer.fromString(BufferId(1), "中中中中中中中中")

  // Four fixture 中 (one em each) fit a row of 4 * 14 = 56 px, so eight take two rows.
  private val panelPx = 56

  "Counting rows with a fallback chain" should "wrap on the fallback font's advances" in {
    val rows = VisualRowCounts.forBuffer(
      buffer,
      panelPx,
      font,
      None,
      false,
      TestMeasure.wrapCache(),
      fallback = fallback
    )
    rows.rowsIn(0) shouldBe 2
  }

  "A snapshot built with a fallback chain" should "lay the fallback glyphs out in the fallback font" in {
    val snapshot = TextLayoutSnapshot.fromBuffer(
      buffer,
      panelPx,
      font,
      wordWrapEnabled = true,
      wrapCache = TestMeasure.wrapCache(),
      fallback = fallback
    )
    snapshot.visualLines.map(_.text) shouldBe Vector("中中中中", "中中中中")
    snapshot.visualLines.foreach(line => line.widthPx shouldBe (4 * sizePx) +- 0.01f)
  }

  "The row-count key" should "differ when the fallback chain does" in {
    def key(chain: FontFallback) =
      VisualRowKey(
        BufferId(1),
        panelPx,
        font,
        None,
        forceCellLayout = false,
        dropCapsEnabled = true,
        chain
      )
    key(fallback) should not be key(FontFallback.Default)
    key(fallback) shouldBe key(FontFallback(fallback.families))
  }
