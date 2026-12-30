package com.serenity.perf

import com.serenity.config.{AppConfig, DockedCornerStyle}
import com.serenity.keystroke.events.{
  DeleteBackward,
  ExtendSelectionDown,
  InsertChar,
  MoveDown,
  PageDown,
  ScrollDown,
  ScrollUp
}
import com.serenity.richtext.RichTextDocument
import com.serenity.state.manager.RenderCaches
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.skia.SkiaTestFonts
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Glyphs whose ink reaches past their row, into the row below, above or both, as the box-drawing verticals of the
  * fonts macOS and Windows fall back to do (#2634). A frame that redraws some rows must leave what a frame drawn from
  * scratch shows: whichever of the two rows it redraws, and at a pane's edge and beside the line numbers too.
  *
  * The bars are drawn in a font of the suite's own, so the overhang is the same on every machine.
  */
class OverhangingRowsFramesSpec extends AnyFlatSpec with Matchers with ColdFrameHarness:

  private val Family = "Serenity Overhang Test"

  override protected val textFont: FontSpec = TestFontSpecs.logical(Family, 18f)

  override protected def newCaches(): RenderCaches =
    val caches = super.newCaches()
    SkiaTestFonts.install(caches.backendCaches, "/fonts/SerenityOverhangTest.ttf") shouldBe Right(Family)
    caches

  private def inBars(config: AppConfig): AppConfig =
    config.withFontConfig(config.editorConfig.fontConfig.copy(textFontFamily = Family, textFontSize = textFont.sizePt))

  private val Down = '\u2502'
  private val Up   = '\u2503'
  private val Both = '\u2551'
  private val Hair = '\u250a'

  private val bars   = List("below" -> Down, "above" -> Up, "both ways" -> Both, "a fraction of a pixel below" -> Hair)
  private val scales = List(1.0, 1.25, 2.0)

  "The document" should "be laid out and drawn in the font whose bars hang over" in {
    val metrics = TestMeasure.cellMetrics(FontLoader.previewTextSpec(inBars(baseConfig).editorConfig.fontConfig))
    metrics shouldBe TestMeasure.cellMetrics(textFont)
    TestMeasure.skiaInk(textFont, Down.toString).getBottom should be > (metrics.lineHeight - metrics.ascent + 1f)
  }

  /** A line of bars, one of letters, and so on: a row beside another that overhangs it, and one that does not. */
  private val alternating: Char => String = bar =>
    (1 to 60)
      .map(line => if line % 2 == 0 then s"$bar$bar $bar line $line" else s"letters on line $line")
      .mkString("\n")

  private val solid: Char => String = bar => (1 to 60).map(line => bar.toString * (6 + line % 5)).mkString("\n")

  private def eachCase(document: Char => String, config: AppConfig = baseConfig)(steps: Session => Unit): Unit =
    for
      (name, bar) <- bars
      scale       <- scales
    do
      val session = Session(RichTextDocument.fromPlainText(document(bar)), scale, inBars(config))
      steps(session)
      withClue(s"ink $name, scale $scale: ")(session.mismatches shouldBe Nil)

  "A row whose ink reaches past it" should "look as in a frame from scratch while only it is redrawn" in
    eachCase(alternating) { session =>
      session.markModified()
      session.placeCursor(5, 1)
      session.apply(InsertChar('a'), "a letter beside the bars")
      session.apply(InsertChar('b'), "another")
      session.apply(DeleteBackward, "one taken back")
    }

  it should "keep its ink in the row beside it while only that one is redrawn" in
    eachCase(alternating) { session =>
      session.markModified()
      List(4, 6).foreach { line =>
        session.placeCursor(line, 1)
        session.apply(InsertChar('a'), s"a letter on line $line")
        session.apply(DeleteBackward, s"taken back on line $line")
      }
    }

  it should "keep what the last row hangs into the empty part of a pane its document does not fill" in {
    val short: Char => String = bar => alternating(bar).linesIterator.take(8).mkString("\n")
    eachCase(short) { session =>
      session.markModified()
      session.placeCursor(3, 1)
      session.apply(InsertChar('a'), "a letter further up")
      session.placeCursor(7, 1)
      session.apply(InsertChar(Down), "a bar in the last row")
      session.apply(DeleteBackward, "and taken away")
      session.apply(InsertChar('\n'), "a row more")
      session.apply(DeleteBackward, "and one less")
    }
  }

  it should "come and go with the bar itself" in
    bars.foreach { (name, bar) =>
      scales.foreach { scale =>
        val session = Session(RichTextDocument.fromPlainText(alternating('x')), scale, inBars(baseConfig))
        session.markModified()
        session.placeCursor(5, 2)
        session.apply(InsertChar(bar), "a bar typed")
        session.apply(InsertChar(bar), "another beside it")
        session.placeCursor(6, 2)
        session.apply(InsertChar(bar), "one in the row below")
        session.apply(DeleteBackward, "that one taken away")
        session.placeCursor(5, 4)
        session.apply(DeleteBackward, "one of the two taken away")
        session.apply(DeleteBackward, "the other")
        withClue(s"ink $name, scale $scale: ")(session.mismatches shouldBe Nil)
      }
    }

  it should "follow the rows of a wrapped paragraph as typing moves them along" in {
    val wrapped: Char => String =
      bar => List.fill(3)((1 to 60).map(n => s"$bar$bar word$n").mkString(" ")).mkString("\n")
    eachCase(wrapped) { session =>
      session.placeCursor(0, 4)
      "abcdefghijkl".foreach(letter => session.apply(InsertChar(letter), s"$letter typed"))
      session.apply(InsertChar(Down), "a bar typed")
      (1 to 6).foreach(n => session.apply(DeleteBackward, s"deleted $n"))
    }
  }

  it should "look as in a frame from scratch when both rows are redrawn, and when every row moves" in
    eachCase(solid) { session =>
      session.markModified()
      session.placeCursor(8, 3)
      session.apply(InsertChar('\n'), "a line broken")
      session.apply(DeleteBackward, "and joined")
      session.apply(ScrollDown(1), "a row down")
      session.apply(ScrollDown(3), "three rows down")
      session.apply(ScrollUp(2), "two rows up")
      session.apply(PageDown, "a page down")
    }

  // Two panes' line numbers stand on either side of the first pane's text, which is what a check on where the frame has
  // painted at all, rather than on what it painted here, takes for the text having been painted over.
  it should "do so at the edges of panes with line numbers, side by side and stacked" in
    List(false, true).foreach { stacked =>
      List(alternating, solid).foreach { document =>
        eachCase(document, AppConfig.conventional) { session =>
          session.markModified()
          session.split(document(Both), stacked, "a second pane")
          session.apply(InsertChar(Down), "a bar in the second pane")
          session.apply(ScrollDown(1), "the second pane scrolled")
          session.focusPane(0, "back to the first")
          session.apply(InsertChar(Down), "a bar in the first pane")
          session.apply(DeleteBackward, "and taken away")
          session.apply(InsertChar('a'), "a letter there")
          session.apply(MoveDown, "the row below")
          session.apply(InsertChar(Both), "a bar in it")
          session.apply(ScrollDown(2), "the first pane scrolled")
        }
      }
    }

  it should "do so beside line numbers, under a pane header and over a selected row" in
    bars.foreach { (name, bar) =>
      scales.foreach { scale =>
        val config  = inBars(baseConfig.withLineNumbers(true).withPaneHeaders(true))
        val session = Session(RichTextDocument.fromPlainText(solid(bar)), scale, config)
        session.markModified()
        session.placeCursor(0, 1)
        session.apply(InsertChar(bar), "a bar in the first row")
        session.apply(ExtendSelectionDown, "the row below selected")
        session.apply(MoveDown, "the selection dropped")
        session.apply(ScrollDown(1), "a row down")
        withClue(s"ink $name, scale $scale: ")(session.mismatches shouldBe Nil)
      }
    }

  private val underMargin = baseConfig.withDockedCornerStyle(DockedCornerStyle.Floating)

  "A pane with a margin over its text" should "have its first row below the top of the window" in {
    val session = Session(RichTextDocument.fromPlainText(solid(Up)), 1.0, inBars(underMargin))
    session.markModified()
    session.apply(InsertChar('a'), "a letter")
    val kept = session.planOfLastFrame.toList.flatMap(_.preserved).filter(rect => rect.widthPx > 0 && rect.heightPx > 0)
    kept.map(_.yPx).minOption.getOrElse(0) should be > 0
  }

  it should "keep what its first row hangs there while other rows are redrawn or every row moves" in
    eachCase(solid, underMargin) { session =>
      session.markModified()
      session.placeCursor(8, 3)
      session.apply(InsertChar('\n'), "a line broken")
      session.apply(DeleteBackward, "and joined")
      session.apply(ScrollDown(1), "a row down")
      session.apply(ScrollDown(3), "three rows down")
      session.apply(ScrollUp(2), "two rows up")
      session.apply(PageDown, "a page down")
    }

  it should "gain and lose that ink with the bar that hangs it" in
    eachCase(alternating, underMargin) { session =>
      session.markModified()
      session.placeCursor(0, 1)
      session.apply(InsertChar(Up), "a bar in the first row")
      session.placeCursor(4, 1)
      session.apply(InsertChar('a'), "a letter further down")
      session.placeCursor(0, 2)
      session.apply(DeleteBackward, "the bar taken away")
      session.apply(InsertChar('a'), "a letter in its place")
    }

  it should "do so in panes side by side and stacked" in
    List(false, true).foreach { stacked =>
      eachCase(solid, underMargin) { session =>
        session.markModified()
        session.split(solid(Both), stacked, "a second pane")
        session.apply(InsertChar(Up), "a bar in its first row")
        session.apply(DeleteBackward, "and taken away")
        session.placeCursor(3, 1)
        session.apply(InsertChar('a'), "a letter in one pane")
        session.apply(ScrollDown(1), "a pane scrolled")
        session.focusPane(0, "back to the first")
        session.apply(InsertChar('a'), "a letter there")
        session.apply(DeleteBackward, "and taken away")
      }
    }
