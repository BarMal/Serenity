package com.serenity.ui.skia

import java.awt.Font

import com.serenity.ui.layout.TextMeasurer.LineFonts
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The cap is a property of the memo, so the million characters go to the memo itself: shaping them through `TextLine`
  * took minutes on a CI runner (#2849). The measurer is only asked for the few lines that cross the cap.
  */
class SkiaDrawnOriginsCapSpec extends AnyFlatSpec with Matchers:

  private val faces     = new SkiaFontCache()
  private val stretches = new SkiaShapedTextCache(ligaturesOf = faces.ligaturesOf)
  private val fonts     = LineFonts(FontSpec.fromAwt(Font(Font.SANS_SERIF, Font.PLAIN, 14)), Vector.empty)

  private val MaxDrawnChars = 1_048_576L

  private val lineLength = 4000

  private def drawnChars(memos: ShapingMemos): Long =
    memos.drawn.keySet.toArray.toVector.map(_.asInstanceOf[ShapingMemos.ShapedKey].text.length.toLong).sum

  private def line(index: Int, length: Int): String =
    val head = s"$index "
    head + "日" * (length - head.length)

  /** Without the entry cap the measurer passes, so only the characters can bound what is kept. */
  private def remember(memos: ShapingMemos, text: String): Unit =
    val font =
      ShapingMemos.FontKey(typeface = 0, size = 14f, skewX = 0f, scaleX = 1f, emboldened = false, ligatures = false)
    memos.rememberDrawn(ShapingMemos.ShapedKey(text, font, 0.toByte), (Array.empty[Float], 0f), Int.MaxValue)

  "The drawn-origins memo" should "keep at most a million characters of text however many distinct lines are remembered" in {
    val memos = new ShapingMemos()
    (0 until 300).foreach { index =>
      remember(memos, line(index, lineLength))
      withClue(s"after line $index: ")(drawnChars(memos) should be <= MaxDrawnChars)
    }
    memos.drawn.size should be > 0
  }

  it should "keep at most a million characters of text however many distinct lines are measured" in {
    val memos    = new ShapingMemos()
    val measurer = new SkiaTextMeasurer(faces, stretches, memos = memos)
    val filled   = (MaxDrawnChars / lineLength).toInt
    (0 until filled).foreach(index => remember(memos, line(index, lineLength)))
    val beforeMeasuring = drawnChars(memos)
    beforeMeasuring should be > MaxDrawnChars - lineLength

    val measuredLength = 200
    val first          = measurer.exactCaretXs(line(filled, measuredLength), 0, fonts)
    first.length shouldBe measuredLength + 1
    drawnChars(memos) shouldBe beforeMeasuring + measuredLength

    (filled + 1 until filled + 20).foreach { index =>
      val _ = measurer.exactCaretXs(line(index, measuredLength), 0, fonts)
      withClue(s"after line $index: ")(drawnChars(memos) should be <= MaxDrawnChars)
    }
    memos.drawn.size should (be > 0 and be < filled)
  }
