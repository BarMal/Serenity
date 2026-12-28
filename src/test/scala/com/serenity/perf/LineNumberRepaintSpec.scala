package com.serenity.perf

import com.serenity.config.SpellCheckConfig
import com.serenity.diagnostics.FrameCounter
import com.serenity.keystroke.events.{Enter, InsertChar, ScrollRight}
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.richtext.{RichTextDocument, RichTextParagraph, RichTextRun}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.{AppState, LineDiagnostics, PaneId}
import com.serenity.ui.renderer.Repaint
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A line number is repainted when what it shows changes -- its number or continuation mark, where its row sits, the
  * diagnostic beside it -- not whenever its row is redrawn (#2445, D1). Every step is compared with a frame drawn from
  * scratch through the window's two images, as [[ColdFrameHarness]] describes.
  */
class LineNumberRepaintSpec extends AnyFlatSpec with Matchers with ColdFrameHarness:

  /** Spell checking is off: its marks arrive a frame or two after a key, and a number repaints when they do. */
  private val numbered = baseConfig.withLineNumbers(true).withSpellCheck(SpellCheckConfig(enabled = false))

  /** Without the status row, whose caret position changes with every key, a key need change no chrome at all. */
  private val numbersAlone = numbered.withoutStatusLine

  private def document(paragraphs: Seq[String]): RichTextDocument =
    RichTextDocument(paragraphs.toList.map(text => RichTextParagraph(List(RichTextRun(text)))))

  private val wrappedProse: RichTextDocument =
    document((1 to 8).map(n => (1 to 40 + 7 * n).map(w => s"p${n}word$w").mkString(" ")))

  private val shortLines: RichTextDocument = document((1 to 60).map(n => s"line $n"))

  private def paneOf(state: AppState): PaneId = state.persisted.layout.editorPanes.keys.head

  private def numberRows(session: Session): Repaint[Int] =
    session.planOfLastFrame.fold(Repaint.all[Int])(_.chrome.numberRows(paneOf(session.currentState)))

  private def topRows(rows: Int): Set[Int] = (0 until rows).toSet

  private def diagnosticOn(line: Int): Diagnostic =
    Diagnostic(
      range = LspRange(LspPosition(line, 0), LspPosition(line, 4)),
      severity = Some(DiagnosticSeverity.Warning),
      message = "Possible spelling issue",
      source = Some(SpellChecker.Source),
      code = Some("unknown-word")
    )

  private def withDiagnostics(lines: List[Int])(state: AppState): AppState =
    state.persisted.layout.editorPanes.values.headOption
      .flatMap(_.bufferId)
      .flatMap(state.persisted.buffers.get)
      .fold(state) { buffer =>
        val service = state.runtime.languageService
        val held    = service.diagnosticsState
        val marked  = LineDiagnostics.of(lines.map(diagnosticOn))
        state.copy(runtime =
          state.runtime.copy(languageService =
            service.copy(diagnosticsState =
              held.copy(diagnostics = held.diagnostics.updated(SpellChecker.diagnosticsUri(buffer), marked))
            )
          )
        )
      }

  "A key that changes no line number" should "repaint no number and paint no chrome" in {
    val session = Session(shortLines, 1.0, numbersAlone)
    session.markModified()
    session.placeCursor(5, 3)

    session(InsertChar('x'), "type in a short line")

    withClue(s"chrome ${session.planOfLastFrame.map(_.chrome)}: ")(numberRows(session).nonEmpty shouldBe false)
    withClue(s"chrome ${session.planOfLastFrame.map(_.chrome)}: ") {
      session.lastFrameCounts(FrameCounter.ChromePainted) shouldBe 0L
    }
    session.mismatches shouldBe empty
  }

  it should "keep every number while a wrapped paragraph takes a letter without rewrapping" in {
    val session = Session(wrappedProse, 1.0, numbersAlone)
    session.markModified()
    session.placeCursor(1, 0)

    session(InsertChar('x'), "type at a paragraph's start")

    numberRows(session).nonEmpty shouldBe false
    withClue(s"chrome ${session.planOfLastFrame.map(_.chrome)}: ") {
      session.lastFrameCounts(FrameCounter.ChromePainted) shouldBe 0L
    }
    session.mismatches shouldBe empty
  }

  "Enter in a wrapped paragraph" should "repaint the numbers below it that moved, and none above" in {
    val session = Session(wrappedProse, 1.0, numbered)
    session.markModified()
    session.placeCursor(2, 60)

    session(Enter, "split the third paragraph")

    val repainted = numberRows(session)
    repainted.everything shouldBe false
    repainted.parts should not be empty
    repainted.parts.intersect(topRows(4)) shouldBe empty
    session.mismatches shouldBe empty
  }

  "Typing that rewraps a paragraph" should "repaint the numbers whose rows changed and match a cold frame" in {
    val session = Session(wrappedProse, 1.0, numbered)
    session.markModified()
    session.placeCursor(1, 0)

    (1 to 40).foreach(n => session(InsertChar('W'), s"type W $n at the second paragraph's start"))

    session.mismatches shouldBe empty
  }

  "Enter that takes a document from 99 lines to 100" should "repaint the widened counter whole" in {
    val session = Session(document((1 to 99).map(n => s"line $n")), 1.0, numbered)
    session.markModified()
    session.placeCursor(98, 7)

    session(Enter, "the hundredth line")

    numberRows(session).everything shouldBe true
    session.mismatches shouldBe empty
  }

  "A diagnostic coming and going on a line" should "repaint that line's number on each image that showed it" in {
    val session = Session(shortLines, 1.0, numbered)
    session.markModified()

    session.change("a diagnostic on line 7")(withDiagnostics(List(6)))
    withClue(s"chrome ${session.planOfLastFrame.map(_.chrome)}: ")(numberRows(session).includes(6) shouldBe true)

    // Each of the window's two images remembers its own numbers, so the one that drew the marker repaints it when it
    // comes round again, whichever of the next two frames that is.
    session.change("the diagnostic gone")(withDiagnostics(Nil))
    val first = numberRows(session)
    session.change("the other image shown")(identity)
    val second = numberRows(session)
    withClue(s"first $first, second $second: ")((first.includes(6) || second.includes(6)) shouldBe true)

    session.mismatches shouldBe empty
  }

  "A theme switch and a text-size step" should "repaint every number and match a cold frame" in {
    val session = Session(wrappedProse, 1.0, numbered)
    session.markModified()

    session.command("toggle-theme", "switch theme")
    numberRows(session).everything shouldBe true
    session.command("increase-text-size", "one text size up")
    numberRows(session).everything shouldBe true
    session(InsertChar('x'), "type after both")

    session.mismatches shouldBe empty
  }

  for scale <- List(1.0, 2.0) do
    s"Typing, Enter, scrolling sideways and splitting a pane at ${scale}x" should
      "draw what a cold frame draws at every step" in {
        val long    = document((1 to 30).map(n => s"line $n " + "wide " * 60))
        val session = Session(long, scale, numbered.withWordWrap(false))
        session.markModified()
        session.placeCursor(4, 10)
        session(InsertChar('x'), "type")
        session(Enter, "Enter")
        session(ScrollRight(12), "scroll right")
        session(InsertChar('y'), "type while scrolled")
        session.split("other pane\nsecond line", stacked = false, "split beside")
        session.focusPane(0, "back to the first pane")
        session(InsertChar('z'), "type beside the split")
        session.mismatches shouldBe empty
      }
