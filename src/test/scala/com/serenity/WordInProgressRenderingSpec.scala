package com.serenity

import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.Balance
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.RendererEntryPoints
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/** A word still being typed shows no spell-check mark -- no squiggle, no gutter marker -- until the caret leaves it;
  * every other diagnostic, and every other word's mark, is drawn as before.
  */
class WordInProgressRenderingSpec extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks:

  given Balance = Balance.default

  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)

  private def spellMark(line: Int, start: Int, end: Int) = Diagnostic(
    range = LspRange(LspPosition(line, start), LspPosition(line, end)),
    severity = Some(DiagnosticSeverity.Warning),
    message = "Possible spelling issue",
    source = Some(SpellChecker.Source),
    code = Some(SpellChecker.UnknownWordCode)
  )

  private def otherMark(line: Int, start: Int, end: Int) =
    spellMark(line, start, end).copy(source = Some("other"), code = None)

  private def stateWith(text: String, marks: List[Diagnostic], caret: CursorPosition, word: WordInProgress): AppState =
    val buffer = Buffer.fromString(bufferId, text).copy(editing = EditingState(List(caret)))
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId),
        config = com.serenity.config.AppConfig.default.withSyntaxHighlighting(false)
      ),
      runtime = AppState.initial.runtime.copy(
        languageService = LanguageServiceState(
          diagnosticsState =
            DiagnosticsState(diagnostics = Map(SpellChecker.diagnosticsUri(buffer) -> LineDiagnostics.of(marks)))
        ),
        wordInProgress = word
      )
    )

  private def squiggles(state: AppState): Int =
    val surface = new MockRenderSurface(100, 30)
    RendererEntryPoints.render(
      state,
      cursorVisible = false,
      surface,
      ViewportSize(100, 30),
      com.serenity.testkit.TestMeasure.renderCaches()
    )
    surface.fillPixelRectCalls.count(_.color == state.persisted.theme.error.foreground)

  private val typing = WordInProgress.Held(HeldWord(bufferId, 0, 6, 10))

  "The word being typed" should "show no squiggle while the caret is on it" in {
    squiggles(stateWith("alpha beta gamma", List(spellMark(0, 6, 10)), CursorPosition(0, 10), typing)) shouldBe 0
  }

  it should "show its squiggle once it is no longer held" in {
    squiggles(
      stateWith("alpha beta gamma", List(spellMark(0, 6, 10)), CursorPosition(0, 11), WordInProgress.Idle)
    ) should be > 0
  }

  it should "leave the squiggles of the other words on its line" in {
    val marks = List(spellMark(0, 0, 5), spellMark(0, 6, 10))
    val held  = squiggles(stateWith("alpha beta gamma", marks, CursorPosition(0, 10), typing))
    val shown = squiggles(stateWith("alpha beta gamma", marks, CursorPosition(0, 10), WordInProgress.Idle))
    held should be > 0
    held should be < shown
  }

  private val marks: Gen[List[Diagnostic]] =
    Gen.listOf(
      for
        line   <- Gen.choose(0, 3)
        start  <- Gen.choose(0, 20)
        length <- Gen.choose(1, 6)
        spell  <- Gen.oneOf(true, false)
      yield if spell then spellMark(line, start, start + length) else otherMark(line, start, start + length)
    )

  private val held: Gen[HeldWord] =
    for
      line   <- Gen.choose(0, 3)
      start  <- Gen.choose(0, 20)
      length <- Gen.choose(1, 6)
    yield HeldWord(bufferId, line, start, start + length)

  "Holding back the word being typed" should "drop exactly the spell-check marks on that word" in
    forAll(marks, held) { (marks, word) =>
      val state  = stateWith("text", marks, CursorPosition(word.line, word.end), WordInProgress.Held(word))
      val byLine = marks.groupBy(_.range.start.line)
      def onWord(mark: Diagnostic): Boolean =
        mark.source.contains(SpellChecker.Source) && mark.range.start.line == word.line &&
          mark.range.start.character < word.end && mark.range.end.character > word.start
      SpellChecker.withoutWordInProgress(state, bufferId, byLine) shouldBe
        byLine.view.mapValues(_.filterNot(onWord)).filter(_._2.nonEmpty).toMap
    }

  it should "drop nothing in another buffer or when no word is held" in
    forAll(marks, held) { (marks, word) =>
      val byLine = marks.groupBy(_.range.start.line)
      val idle   = stateWith("text", marks, CursorPosition(0, 0), WordInProgress.Idle)
      val other = stateWith("text", marks, CursorPosition(0, 0), WordInProgress.Held(word.copy(bufferId = BufferId(9))))
      SpellChecker.withoutWordInProgress(idle, bufferId, byLine) should be theSameInstanceAs byLine
      SpellChecker.withoutWordInProgress(other, bufferId, byLine) should be theSameInstanceAs byLine
    }
