package com.serenity.ui.layout

import com.serenity.testkit.{TestFonts, TestMeasure}
import com.serenity.ui.layout.TextMeasurer.LineFonts
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.skia.TestBundledTypefaces
import org.jetbrains.skia.shaper.ShapingOptions
import org.jetbrains.skia.{FontFeature, TextLine}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A row fits the panel when the row itself does: its trailing edge, which no character of the next row pulls on, and
  * not the caret of the character that starts the next row, which carries that character's kerning with this row's
  * last. The measurer kerns every face (#2660 item 2, step D2).
  */
class RowFitsPanelSpec extends AnyFlatSpec with Matchers:

  private val skiaFaces = TestBundledTypefaces.cacheWithInter()

  private val withoutLigatures = ShapingOptions.Companion
    .getDEFAULT()
    .withFeatures(Array("liga", "clig", "calt").map(tag => new FontFeature(tag, false)))

  /** The width Skia itself shapes `text` to: the oracle is Skia's shaper, not the measurer under test. */
  private def shapedAdvance(text: String, face: FontSpec): Float =
    val line = TextLine.Companion.make(text, skiaFaces.faceFor(face).font, withoutLigatures)
    try line.getWidth
    finally line.close()

  private val faces = List(
    "kerned Inter"      -> BundledInterFont.spec(13f),
    "kerned serif"      -> TestFonts.serif(15f),
    "kerned Liberation" -> WrapFixtures.LiberationSerif
  )

  private val prose =
    ("Tales of AVAST waves: Ty and Yo went To Wayne, Va. for War and Peace, while Tom's Tyrannosaurus yawned. " +
      "Wavering voices sang Away, away, over Typhoon Tracks. ") * 4

  "A wrapped row" should "never be wider than the panel, unless a single character is" in
    faces.foreach {
      case (name, face) =>
        (60 to 330).foreach { widthPx =>
          TextLayoutSnapshot
            .boundedVisualLinesForText(prose, 3, widthPx, face, wrapCache = TestMeasure.wrapCache())
            .foreach { row =>
              withClue(s"$name at $widthPx px, '${row.text}': ") {
                if row.caretStops.length > 2 then row.widthPx should be <= widthPx.toFloat + 0.01f
                else succeed
              }
            }
        }
    }

  "A trailing edge" should "be the width of the characters before it shaped on their own" in
    faces.foreach {
      case (name, face) =>
        val text  = "Hello, wide world: AVAWAY To WWWW Ty Yo iiii"
        val fonts = LineFonts(face, Vector.empty)
        val edges = TestMeasure.measurer.exactCaretsAndEdges(text, 0, fonts)._2

        (1 to text.length).foreach { count =>
          withClue(s"$name, ${text.take(count)}: ") {
            edges(count) shouldBe shapedAdvance(text.take(count), face) +- 0.01f
          }
        }
    }
