package com.serenity.perf

import com.serenity.keystroke.events.{DeleteBackward, InsertChar}
import com.serenity.lsp.config.LanguageId
import com.serenity.richtext.RichTextDocument
import com.serenity.state.models.RichTextState
import com.serenity.testkit.FrameDiff
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A key typed on one row of highlighted Markdown can change the face of every row its line wraps onto: a heading made
  * or unmade, a quotation, a code span closed rows below where it opened. Every frame must still equal a cold one.
  */
abstract class HighlightedMarkdownFrames extends AnyFlatSpec with Matchers with ColdFrameHarness:

  private def words(count: Int, seed: String): String = (1 to count).map(n => s"$seed$n").mkString(" ")

  private val text = List(
    s"## ${words(60, "heading")}",
    s"> ${words(60, "quote")}",
    s"${words(30, "before")} `${words(30, "code")}` ${words(30, "after")}",
    s"- ${words(60, "item")}",
    words(60, "plain")
  ).mkString("\n")

  private def highlighted(focusMode: Boolean): Session =
    val session = Session(RichTextDocument.fromPlainText(text), 2.0)
    session.change("read it as highlighted Markdown") { state =>
      state.copy(persisted =
        state.persisted.copy(
          buffers = state.persisted.buffers.view
            .mapValues(buffer =>
              buffer.copy(
                document = buffer.document.copy(language = Some(LanguageId.Markdown)),
                richText = RichTextState()
              )
            )
            .toMap,
          config = state.persisted.config.withSyntaxHighlighting(true).withFocusedTextBody(focusMode)
        )
      )
    }
    session.markModified()
    session

  private def typedAndDeleted(session: Session, line: Int, column: Int, char: Char): Unit =
    session.placeCursor(line, column)
    session(InsertChar(char), s"type '$char' at $line:$column")
    session(DeleteBackward, s"take back '$char' at $line:$column")

  for focusMode <- List(false, true) do
    s"Typing in highlighted Markdown with focus mode ${if focusMode then "on" else "off"}" should
      "draw what a cold frame draws at every step" in {
        val session = highlighted(focusMode)
        typedAndDeleted(session, 0, 2, 'x')
        typedAndDeleted(session, 0, 200, 'x')
        typedAndDeleted(session, 1, 0, 'x')
        List(20, 200, 400, 560).foreach(typedAndDeleted(session, 2, _, '`'))
        typedAndDeleted(session, 3, 1, 'x')
        typedAndDeleted(session, 4, 0, '#')
        typedAndDeleted(session, 4, 0, '>')
        session.placeCursor(4, 0)
        session(InsertChar('#'), "a hash")
        session(InsertChar(' '), "a heading made")
        session(DeleteBackward, "a heading unmade")
        session.mismatches shouldBe empty

        val lit = session.screen
        session.change("highlighting off")(state =>
          state.copy(persisted = state.persisted.copy(config = state.persisted.config.withSyntaxHighlighting(false)))
        )
        FrameDiff.differing(lit, session.screen) should not be empty
        session.mismatches shouldBe empty
      }

class HighlightedMarkdownFramesSpec extends HighlightedMarkdownFrames

/** In a monospaced face a row restyled from another row keeps every caret where it was, so nothing in its layout says
  * it changed.
  */
class MonospacedHighlightedMarkdownFramesSpec extends HighlightedMarkdownFrames:
  override protected val textFont: FontSpec = codeFont
