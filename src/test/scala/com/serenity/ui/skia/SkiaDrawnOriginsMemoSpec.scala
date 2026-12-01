package com.serenity.ui.skia

import java.awt.Font

import com.serenity.ui.layout.TextMeasurer.LineFonts
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SkiaDrawnOriginsMemoSpec extends AnyFlatSpec with Matchers:

  private val faces     = new SkiaFontCache()
  private val stretches = new SkiaShapedTextCache(ligaturesOf = faces.ligaturesOf)
  private val memos     = new ShapingMemos()
  private val measurer  = new SkiaTextMeasurer(faces, stretches, memos = memos)
  private val fonts     = LineFonts(FontSpec.fromAwt(Font(Font.SANS_SERIF, Font.PLAIN, 14)), Vector.empty)

  private val MaxDrawnChars = 1_048_576L

  private def drawnChars: Long =
    memos.drawn.keySet.toArray.toVector.map(_.asInstanceOf[ShapingMemos.ShapedKey].text.length.toLong).sum

  "The drawn-origins memo" should "keep at most a million characters of text however many distinct lines are measured" in {
    val lineLength = 4000
    (0 until 300).foreach { index =>
      val head = s"$index "
      val _    = measurer.exactCaretXs(head + "日" * (lineLength - head.length), 0, fonts)
      withClue(s"after line $index: ")(drawnChars should be <= MaxDrawnChars)
    }
    memos.drawn.size should be > 0
  }
