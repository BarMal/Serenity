package com.serenity.state.manager

import com.serenity.lsp.config.LanguageId
import com.serenity.lsp.model.{Diagnostic as LspDiagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.Balance
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.core.EditorState
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R1: what the readout can say about where the caret rests, most useful first, as the design language's priority
  * table orders it -- prose and code each their own.
  */
class ReadoutItemsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def editing(text: String, language: Option[LanguageId], cursor: CursorPosition): AppState =
    val (opened, bufferId) = EditorState.createNewEmptyBuffer(AppState.initial)
    val fresh              = Buffer.fromString(bufferId, text)
    val buffer = fresh.copy(
      document = fresh.document.copy(language = language),
      editing = EditingState(List(cursor))
    )
    EditorState.rebalancePanes(
      opened.copy(persisted = opened.persisted.copy(buffers = opened.persisted.buffers.updated(bufferId, buffer))),
      Some(bufferId)
    )

  private def selecting(state: AppState, from: CursorPosition, to: CursorPosition): AppState =
    val buffer   = state.activeBuffer.getOrElse(fail("no buffer"))
    val selected = buffer.copy(editing = EditingState.fromCursors(List(Cursor(to, selectionAnchor = Some(from)))))
    state.copy(persisted = state.persisted.copy(buffers = state.persisted.buffers.updated(buffer.id, selected)))

  private def withDiagnostics(state: AppState, diagnostics: LspDiagnostic*): AppState =
    val buffer          = state.activeBuffer.getOrElse(fail("no buffer"))
    val uri             = SpellChecker.diagnosticsUri(buffer)
    val languageService = state.runtime.languageService
    state.copy(runtime =
      state.runtime.copy(languageService =
        languageService.copy(diagnosticsState =
          languageService.diagnosticsState.copy(diagnostics = Map(uri -> LineDiagnostics.of(diagnostics.toList)))
        )
      )
    )

  private def on(line: Int, from: Int, to: Int, severity: DiagnosticSeverity, message: String, source: Option[String]) =
    LspDiagnostic(
      LspRange(LspPosition(line, from), LspPosition(line, to)),
      Some(severity),
      message,
      source,
      source.map(_ => SpellChecker.UnknownWordCode)
    )

  private val prose = Some(LanguageId.Markdown)

  "In prose" should "name the heading the caret is under, then the misspellings on its line" in {
    val state = withDiagnostics(
      editing("# Arrival\nteh cat sat\n", prose, CursorPosition(1, 5)),
      on(1, 0, 3, DiagnosticSeverity.Information, "Unknown word", Some(SpellChecker.Source))
    )

    ReadoutItems.ranked(state) shouldBe List(ReadoutItem.Enclosing("Arrival"), ReadoutItem.Spelling(List("teh")))
  }

  it should "count a selection first" in {
    val state = selecting(
      editing("# Arrival\none two three\n", prose, CursorPosition(1, 0)),
      CursorPosition(1, 0),
      CursorPosition(1, 7)
    )

    ReadoutItems.ranked(state).headOption shouldBe Some(ReadoutItem.Selection(words = 2, characters = 7))
  }

  it should "say nothing where there is nothing to say" in {
    ReadoutItems.ranked(editing("plain words\n", None, CursorPosition(0, 2))) shouldBe Nil
  }

  "In code" should "give the problem on the caret's line, an error before a warning" in {
    val state = withDiagnostics(
      editing("val x = y\nval z = 1\n", Some(LanguageId.Scala), CursorPosition(0, 2)),
      on(0, 4, 5, DiagnosticSeverity.Warning, "unused value", None),
      on(0, 8, 9, DiagnosticSeverity.Error, "not found: y\nsecond line", None),
      on(1, 4, 5, DiagnosticSeverity.Error, "elsewhere", None)
    )

    ReadoutItems.ranked(state) shouldBe List(ReadoutItem.Problem(DiagnosticSeverity.Error, "not found: y"))
  }

  it should "give a selection's lines and characters first" in {
    val state = selecting(
      editing("val x = 1\nval y = 2\n", Some(LanguageId.Scala), CursorPosition(0, 0)),
      CursorPosition(0, 0),
      CursorPosition(1, 3)
    )

    ReadoutItems.ranked(state).headOption shouldBe Some(ReadoutItem.SelectionLines(lines = 2, characters = 13))
  }

  "The readout" should "show the first item, and how many more there are" in {
    val readout = CursorReadout.of(
      ReadoutAnchor(BufferId(0), 0L, CursorPosition(0, 0), None),
      List(ReadoutItem.Enclosing("Arrival"), ReadoutItem.Spelling(List("teh", "sat")))
    )

    readout.map(_.text) shouldBe Some("Arrival · +1")
    CursorReadout.of(ReadoutAnchor(BufferId(0), 0L, CursorPosition(0, 0), None), Nil) shouldBe None
  }

  "Each item" should "read as one quiet line" in {
    ReadoutItem.Selection(2, 7).text shouldBe "2 words, 7 characters"
    ReadoutItem.Selection(1, 3).text shouldBe "1 word, 3 characters"
    ReadoutItem.SelectionLines(2, 13).text shouldBe "2 lines, 13 characters"
    ReadoutItem.Spelling(List("teh", "sat")).text shouldBe "Spelling: teh, sat"
    ReadoutItem.Problem(DiagnosticSeverity.Warning, "unused value").text shouldBe "Warning: unused value"
  }
