package com.serenity.perf

import com.serenity.keystroke.events.{DeleteBackward, InsertChar}
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.richtext.{RichTextDocument, RichTextParagraph, RichTextRun}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.{AppState, LineDiagnostics}
import com.serenity.ui.renderer.RowInkMode
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A key typed into a paragraph of proportional text changes the rows it lands on and those its rewrap moves, not the
  * whole paragraph: the rows before it and the rows after the rewrap settles draw what they drew. Every frame must
  * still equal a cold one, through the window's two images and the rects each frame names ([[ColdFrameHarness]]),
  * however the edit reshapes the text around it: a word pulled up or pushed down a row, a ligature or kerning pair the
  * caret splits or joins, a right-to-left run.
  */
class TypedRowsFrameSpec extends AnyFlatSpec with Matchers with ColdFrameHarness:

  private def words(count: Int, seed: String): String = (1 to count).map(n => s"$seed$n").mkString(" ")

  private def paragraph(text: String): RichTextParagraph = RichTextParagraph(List(RichTextRun(text)))

  /** Paragraphs of several rows each, the ones the keys go into first. */
  private def prose(extra: List[String] = Nil): RichTextDocument =
    RichTextDocument(
      (extra ++ (1 to 12).map(n => words(70, s"w$n."))).map(paragraph)
    )

  private val scales = List(1.0, 2.0)

  private def typed(session: Session, text: String, label: String): Unit =
    text.foreach(char => session(InsertChar(char), s"$label: type '$char'"))

  for scale <- scales do
    s"Typing into the middle of a wrapped paragraph at ${scale}x" should "draw what a cold frame draws at every step" in {
      val session = Session(prose(), scale)
      session.markModified()
      session.placeCursor(0, 150)
      typed(session, "the quick brown fox jumps over the lazy dog", "mid-paragraph")
      session.mismatches shouldBe empty
    }

    it should "pull a word up a row, and push one down, as a cold frame draws them" in {
      val session = Session(prose(), scale)
      session.markModified()
      (40 to 200 by 9).foreach { column =>
        session.placeCursor(0, column)
        session(DeleteBackward, s"delete before column $column")
        session(DeleteBackward, s"delete again before column ${column - 1}")
      }
      (60 to 220 by 23).foreach { column =>
        session.placeCursor(1, column)
        typed(session, "extraordinarily", s"long word at column $column")
      }
      session.mismatches shouldBe empty
    }

    it should "join and split ligatures and kerning pairs at the caret as a cold frame draws them" in {
      val session = Session(prose(List("office affix fjord To Ty AVATAR Wave " * 6)), scale)
      session.markModified()
      List(2, 3, 12, 13, 26, 27, 32, 35).foreach { column =>
        session.placeCursor(0, column)
        typed(session, "fi", s"ligature at column $column")
        session(DeleteBackward, s"split the ligature at column $column")
        typed(session, "AV", s"kerning pair at column $column")
      }
      session.mismatches shouldBe empty
    }

    it should "type into right-to-left and mixed paragraphs as a cold frame draws them" in {
      val hebrew  = "שלום עולם זהו משפט ארוך בעברית שנועד להתפרש על פני כמה שורות " * 4
      val mixed   = "English words and עברית בתוך אותה שורה then English again and more עברית " * 4
      val session = Session(prose(List(hebrew, mixed)), scale)
      session.markModified()
      List(5, 40, 90).foreach { column =>
        session.placeCursor(0, column)
        typed(session, "אבג ד", s"right-to-left at column $column")
        session.placeCursor(1, column)
        typed(session, "xy אב", s"mixed at column $column")
      }
      session.mismatches shouldBe empty
    }

  "A letter typed into the middle of a wrapped paragraph" should
    "draw only the rows whose text it changed, not the whole paragraph" in {
      val session = Session(prose(), 1.0)
      session.markModified()
      session.placeCursor(0, 150)
      val drawn = "abcdefghijklmnopqrst".map { char =>
        session(InsertChar(char), s"type '$char'")
        session.rowsDrawnByLastFrame
      }
      session.mismatches shouldBe empty
      // A key that gives the paragraph a row moves every row below it, so those keys draw the pane.
      withClue(s"rows drawn per key: ${drawn.mkString(", ")}: ") {
        drawn.sorted.apply(drawn.size / 2) should be <= 2L
      }
    }

  it should "keep the pane's row ink off the full path, as the rows it keeps were painted inside their bands" in {
    val session = Session(prose(), 1.0)
    session.markModified()
    session.placeCursor(0, 150)
    typed(session, "warm", "warm-up")
    val modes = "abcdefghij".map { char =>
      session(InsertChar(char), s"type '$char'")
      session.planOfLastFrame.flatMap(_.inkModes.values.headOption)
    }
    session.mismatches shouldBe empty
    modes.flatten should not be empty
    modes.flatten should not contain RowInkMode.Reaching
  }

  /** `state` with a spell-check mark on every word of the first buffer line, as prose full of unknown words shows. */
  private def markedFirstLine(state: AppState): AppState =
    state.persisted.buffers.values.headOption.fold(state) { buffer =>
      val text = buffer.document.content.getLine(0).getOrElse("")
      val marks = "[A-Za-z0-9.]+".r
        .findAllMatchIn(text)
        .map(word =>
          Diagnostic(
            LspRange(LspPosition(0, word.start), LspPosition(0, word.end)),
            Some(DiagnosticSeverity.Information),
            "Possible spelling issue",
            source = Some(SpellChecker.Source),
            code = Some(SpellChecker.UnknownWordCode)
          )
        )
        .toList
      val held = state.runtime.languageService.diagnosticsState
      state.copy(runtime =
        state.runtime.copy(languageService =
          state.runtime.languageService.copy(diagnosticsState =
            held.copy(diagnostics = Map(SpellChecker.diagnosticsUri(buffer) -> LineDiagnostics.of(marks)))
          )
        )
      )
    }

  "A key typed into a paragraph full of spell-check marks" should "draw the rows it changed, not the paragraph" in
    scales.foreach { scale =>
      val session = Session(prose(), scale)
      session.markModified()
      session.change("mark every word of the first paragraph")(markedFirstLine)
      session.placeCursor(0, 150)
      val drawn = "abcdefghijklmnopqrst".map { char =>
        session(InsertChar(char), s"type '$char' among marked words")
        session.rowsDrawnByLastFrame
      }
      session.mismatches shouldBe empty
      withClue(s"rows drawn per key at $scale: ${drawn.mkString(", ")}: ") {
        drawn.sorted.apply(drawn.size / 2) should be <= 2L
      }
    }

  "A row whose ink reaches out of its band, shifted by a key typed earlier in its paragraph," should
    "keep the pane on the full path and draw what a cold frame draws" in {
      // A stack of combining acutes inks above its row, into the one before. Typed text earlier in the paragraph moves
      // the stack's row along the buffer without changing what it draws, so the frame keeps that row, and the spill it
      // was painted with must keep the pane off the quiet path.
      val stacked = words(12, "a.") + " e\u0301\u0301\u0301\u0301\u0301\u0301 " + words(50, "b.")
      val session = Session(prose(List(stacked)), 2.0)
      session.markModified()
      session.placeCursor(0, 3)
      val modes = "xyz".map { char =>
        session(InsertChar(char), s"type '$char' before the stacked accents")
        session.planOfLastFrame.flatMap(_.inkModes.values.headOption)
      }
      session.mismatches shouldBe empty
      modes.flatten should contain(RowInkMode.Reaching)
    }
