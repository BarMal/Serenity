package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.document.KeywordHighlights
import com.serenity.keystroke.events.InsertChar
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.richtext.{InlineMark, RichTextDocument, RichTextParagraph, RichTextPosition, RichTextRange}
import com.serenity.rope.Balance
import com.serenity.setCursorPosition
import com.serenity.state.manager.StateManagerTestFacade.updateState
import com.serenity.state.models.{AppState, BufferId, CursorPosition, DocumentComment, LineDiagnostics}
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A key typed before a decorated word leaves the decoration on that word in the very next state a frame draws, for
  * every decoration that holds a place in the text rather than being worked out from it each frame: so a row the key
  * only moved along its line draws its decorations where it drew them. Syntax colours, Markdown styling and line-level
  * marks (chapter ghosts, focus dimming) hold no place: each frame works them out from the row's own text.
  */
class DecorationsFollowTheirTextSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val text = "hello wrold and more words"

  final private case class Typed(before: AppState, after: AppState, bufferId: BufferId)

  /** `decorate`d state, then 'x' typed at the start of the line, through the state manager as a key is. */
  private def typedBefore(decorate: (AppState, BufferId) => AppState): Typed =
    val (stateManager, bufferId) = LaptopFrameBenchmarks.stateManagerHolding(text)
    stateManager.updateState(state => decorate(state, bufferId)).unsafeRunSync()
    val paneId = stateManager.getCurrentState
      .unsafeRunSync()
      .persisted
      .layout
      .editorPanes
      .keys
      .headOption
      .getOrElse(fail("no editor pane"))
    stateManager.setCursorPosition(paneId, 0, 0).unsafeRunSync()
    val before = stateManager.getCurrentState.unsafeRunSync()
    stateManager.applyEvent(InsertChar('x')).unsafeRunSync()
    Typed(before, stateManager.getCurrentState.unsafeRunSync(), bufferId)

  private def textAt(state: AppState, bufferId: BufferId, from: CursorPosition, to: CursorPosition): String =
    state.persisted.buffers
      .get(bufferId)
      .flatMap(_.document.content.getLine(from.line))
      .fold("")(line => line.substring(from.column, to.column))

  "A document comment" should "stay on its word when a key is typed before it" in {
    val typed = typedBefore { (state, bufferId) =>
      state.copy(persisted =
        state.persisted.copy(buffers =
          state.persisted.buffers.updatedWith(bufferId)(
            _.map(buffer =>
              buffer.copy(annotations =
                buffer.annotations.copy(documentComments =
                  List(DocumentComment(CursorPosition(0, 6), CursorPosition(0, 11), "check"))
                )
              )
            )
          )
        )
      )
    }
    val comments = typed.after.persisted.buffers.get(typed.bufferId).toList.flatMap(_.annotations.documentComments)
    comments.map(comment => textAt(typed.after, typed.bufferId, comment.anchor, comment.focus)) shouldBe List("wrold")
  }

  "A diagnostic" should "stay on its word when a key is typed before it" in {
    val typed = typedBefore { (state, bufferId) =>
      val uri = state.runtime.bufferIndexMemos.uriFor(state.persisted.buffers(bufferId))
      val flagged = Diagnostic(
        LspRange(LspPosition(0, 6), LspPosition(0, 11)),
        Some(DiagnosticSeverity.Warning),
        "unknown word",
        Some("spell-check")
      )
      state.copy(runtime =
        state.runtime.copy(languageService =
          state.runtime.languageService.copy(diagnosticsState =
            state.runtime.languageService.diagnosticsState
              .copy(diagnostics = Map(uri -> LineDiagnostics.of(List(flagged))))
          )
        )
      )
    }
    val uri   = typed.after.runtime.bufferIndexMemos.uriFor(typed.after.persisted.buffers(typed.bufferId))
    val found = typed.after.runtime.languageService.diagnosticsState.diagnostics.get(uri).toList.flatMap(_.all)
    found.map(diagnostic =>
      textAt(
        typed.after,
        typed.bufferId,
        CursorPosition(diagnostic.range.start.line, diagnostic.range.start.character),
        CursorPosition(diagnostic.range.end.line, diagnostic.range.end.character)
      )
    ) shouldBe List("wrold")
  }

  "A keyword highlight" should "stay on its word when a key is typed before it" in {
    val typed   = typedBefore((state, _) => state)
    val content = typed.after.persisted.buffers(typed.bufferId).document.content
    KeywordHighlights
      .onLines(content, Set("wrold"), Set(0))
      .getOrElse(0, Nil)
      .map(highlight => textAt(typed.after, typed.bufferId, highlight.start, highlight.end)) shouldBe List("wrold")
  }

  "A rich-text mark" should "stay on its text when text is typed before it" in {
    val document = RichTextDocument(List(RichTextParagraph.plain(text)))
      .applyMark(RichTextRange(RichTextPosition(0, 6), RichTextPosition(0, 11)), InlineMark.Bold)
    val typed = document.replaceRange(RichTextRange(RichTextPosition(0, 0), RichTextPosition(0, 0)), "x")
    val runs  = typed.paragraphAt(0).toList.flatMap(_.runs)
    val plain = runs.headOption.map(_.style)
    runs.filterNot(run => plain.contains(run.style)).map(_.text) shouldBe List("wrold")
  }
