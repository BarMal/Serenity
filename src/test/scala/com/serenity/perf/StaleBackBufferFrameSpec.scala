package com.serenity.perf

import scala.util.Random

import com.serenity.config.SpellCheckConfig
import com.serenity.keystroke.events.{DeleteBackward, Enter, InsertChar}
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.richtext.{RichTextDocument, RichTextParagraph, RichTextRun}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.AppState
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The window alternates between two images, so the screen shows the frame before the one a surface preserves pixels
  * from. An edit that goes to a state B and back to A must repaint the rows B changed, even though A differs from the
  * image's own previous frame only by the edit that took it back. Frames are compared with cold ones as
  * [[ColdFrameHarness]] describes.
  */
class StaleBackBufferFrameSpec extends AnyFlatSpec with Matchers with StaleBackBufferScenarios:

  for scale <- scales do
    s"Typing two characters then deleting one across a paragraph at ${scale}x" should
      "draw what a cold frame draws at every step" in {
        val session = Session(prose, scale)
        session.markModified()
        (1 to 60).foreach { position =>
          session.placeCursor(0, position * 5)
          session(InsertChar('W'), s"type W at $position")
          session(InsertChar('W'), s"type W again at $position")
          session(DeleteBackward, s"delete at $position")
        }
        session.mismatches shouldBe empty
      }

  for scale <- scales do
    s"Splitting a paragraph with two Enters then deleting both at ${scale}x" should
      "draw what a cold frame draws at every step" in {
        val session = Session(prose, scale)
        session.markModified()
        List(0, 1, 2).foreach { line =>
          List(30, 120, 210, 300).foreach { column =>
            session.placeCursor(line, column)
            session(Enter, s"first Enter at $line:$column")
            session(Enter, s"second Enter at $line:$column")
            session(DeleteBackward, s"first delete at $line:$column")
            session(DeleteBackward, s"second delete at $line:$column")
          }
        }
        session.mismatches shouldBe empty
      }

  // #3182: a mark landing just before an Enter sits on the line the Enter pushes down; the delete that follows joins the
  // lines and moves it back up by a line, onto the row the image two frames old shows with the same text and no mark.
  private val shiftConfig = baseConfig.withSpellCheck(SpellCheckConfig(enabled = false))

  private def markedLine(line: Int)(state: AppState): AppState =
    state.activeBuffer.fold(state) { buffer =>
      val mark = Diagnostic(
        LspRange(LspPosition(line, 0), LspPosition(line, 3)),
        Some(DiagnosticSeverity.Information),
        "Possible spelling issue",
        source = Some(SpellChecker.Source),
        code = Some(SpellChecker.UnknownWordCode)
      )
      val held = state.runtime.languageService.diagnosticsState
      state.copy(runtime =
        state.runtime.copy(languageService =
          state.runtime.languageService
            .copy(diagnosticsState = held.published(SpellChecker.diagnosticsUri(buffer), List(mark)))
        )
      )
    }

  "A mark landing before an Enter, then a delete that joins the lines back," should
    "draw what a cold frame draws at every step" in {
      val lines = List("one", "two", "three", "Mm word", "Mm word", "six", "seven")
      val session = Session(
        RichTextDocument(lines.map(line => RichTextParagraph(List(RichTextRun(line))))),
        1.0,
        shiftConfig
      )
      session.markModified()
      session.placeCursor(0, 0)
      session.landingBefore(Enter, "a mark lands on line 3, then Enter")(markedLine(3))
      session(DeleteBackward, "delete, joining the lines")
      session(InsertChar(' '), "type a space")
      session.mismatches shouldBe empty
    }

  "Seed 5's edits at 1.0x with a mark landing before the 90th" should "draw what a cold frame draws at every step" in {
    val random  = Random(5)
    val session = Session(prose, 1.0, shiftConfig)
    session.markModified()
    (1 to 12).foldLeft(0) { (edits, round) =>
      session.placeCursor(0, 20 + random.nextInt(260))
      (1 to 8).foldLeft(edits) { (count, _) =>
        val (event, label) = randomEdit(random)
        if count + 1 == 90 then session.landingBefore(event, s"round $round: a mark lands, then $label")(markedLine(3))
        else session(event, s"round $round: $label")
        count + 1
      }
    }
    session.mismatches shouldBe empty
  }

  "Spell-check results landing frame after frame, each on an image two frames old," should
    "draw what a cold frame draws at every step" in {
      val lines = List("one", "two Mm", "three", "Mm word", "Mm word", "six Mm", "seven")
      val session = Session(
        RichTextDocument(lines.map(line => RichTextParagraph(List(RichTextRun(line))))),
        1.0,
        shiftConfig
      )
      session.markModified()
      session.change("a mark lands on line 3")(markedLine(3))
      session.change("it goes, and one lands on line 4")(markedLine(4))
      session.change("that goes, and one lands on line 1")(markedLine(1))
      session.change("that goes too, and line 3's comes back")(markedLine(3))
      session.mismatches shouldBe empty
    }
