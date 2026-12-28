package com.serenity.perf

import com.serenity.config.AppConfig
import com.serenity.keystroke.events.{DeleteBackward, InsertChar, PageDown, ScrollDown}
import com.serenity.richtext.RichTextDocument
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Prose in a typewriter font, with ligatures off, whose letters are wider than the code font's cells. */
class FixedWidthProseFramesSpec extends AnyFlatSpec with Matchers with ColdFrameHarness:

  private val fonts = FontConfig(
    codeFontFamily = codeFont.family,
    fontSize = codeFont.sizePt,
    enableLigatures = false,
    textFontFamily = "Courier Prime",
    textFontSize = 15f,
    textLigatures = false
  )

  override protected val textFont: FontSpec = FontLoader.previewTextSpec(fonts)

  private val config: AppConfig = baseConfig.withFontConfig(fonts)

  private val Misspelt = "watchd"

  private val prose =
    List.fill(40)(s"the mage said nothing and $Misspelt the rain fall over the harbour wall").mkString("\n")

  private def session(scale: Double): Session = Session(RichTextDocument.fromPlainText(prose), scale, config)

  "The text font" should "have letters of another width than the code font's cells" in {
    TestMeasure.cellMetrics(textFont).charWidth should not be cellMetrics.charWidth
  }

  "A typed key" should "leave the frame as one drawn from scratch" in
    List(1.0, 1.25, 2.0).foreach { scale =>
      val typed = session(scale)
      typed.markModified()
      typed.placeCursor(4, 20)
      "words".foreach(letter => typed.apply(InsertChar(letter), s"$letter typed"))
      typed.apply(DeleteBackward, "one taken back")
      typed.apply(InsertChar('\n'), "a line broken")
      typed.apply(ScrollDown(3), "scrolled")
      typed.apply(PageDown, "paged")
      withClue(s"scale $scale: ")(typed.mismatches shouldBe Nil)
    }

  "A misspelling's mark" should "be under the word it marks" in {
    val shown = session(1.0)
    shown.markModified()
    val state  = shown.currentState
    val pane   = state.persisted.layout.editorPanes.keys.head
    val scene  = TestMeasure.renderCaches().authoritativeScene.forState(state, viewport, codeFont, textFont)
    val rect   = scene.paneLayouts(pane).contentRect
    val line   = scene.textSnapshots(pane).visualLines.head
    val word   = line.text.indexOf(Misspelt)
    val left   = cellMetrics.toPixelX(rect.x)
    val from   = left + line.xForColumn(word).getOrElse(fail("the word is not on the first row"))
    val until  = left + line.xForColumn(word + Misspelt.length).getOrElse(fail("the word is not on the first row"))
    val top    = cellMetrics.toPixelY(rect.y)
    val error  = state.persisted.theme.error.foreground
    val screen = shown.coldFrame()
    val marked = for
      y <- top until top + line.heightPx
      x <- 0 until windowWidth
      if (screen.rgbAt(x, y) & 0xffffff) == (error.argb & 0xffffff)
    yield x

    marked should not be empty
    (marked.min, marked.max) shouldBe (from.round, until.round - 1)
  }
