package com.serenity.state.manager

import com.serenity.rope.{Balance, Rope}
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Holding a word back from its spell-check mark, or letting it go, changes how its line is drawn without changing the
  * text or the marks, so the line is repainted whichever row of a wrapped paragraph the word sits on.
  */
class WordInProgressDamageSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(0)

  private val base: AppState =
    val initial = AppState.initial(com.serenity.config.AppConfig.conventional)
    val buffer  = initial.persisted.buffers(bufferId)
    initial.copy(persisted =
      initial.persisted.copy(buffers =
        initial.persisted.buffers.updated(
          bufferId,
          buffer.copy(document = buffer.document.copy(content = Rope(List.fill(10)("teh cat sat").mkString("\n"))))
        )
      )
    )

  private def holding(word: WordInProgress): AppState = base.copy(runtime = base.runtime.copy(wordInProgress = word))

  "Letting go of a held word" should "repaint its line" in {
    val held = WordInProgress.Held(HeldWord(bufferId, 4, 0, 3))
    Damage.coarsenToRows(bufferId, DamageProducer.forTransition(holding(held), holding(WordInProgress.Idle))) should
      contain(4)
  }

  "Holding a word" should "repaint its line" in {
    val held = WordInProgress.Held(HeldWord(bufferId, 7, 4, 7))
    Damage.coarsenToRows(bufferId, DamageProducer.forTransition(holding(WordInProgress.Idle), holding(held))) should
      contain(7)
  }

  "Moving the hold to another line" should "repaint both lines" in {
    val from = WordInProgress.Held(HeldWord(bufferId, 2, 0, 3))
    val to   = WordInProgress.Held(HeldWord(bufferId, 6, 0, 3))
    Damage.coarsenToRows(bufferId, DamageProducer.forTransition(holding(from), holding(to))) should
      contain allOf (2, 6)
  }

  "A hold that grows as its word is typed" should "repaint the word's cells, not its whole line" in {
    val typing = WordInProgress.Held(HeldWord(bufferId, 4, 4, 6))
    val grown  = WordInProgress.Held(HeldWord(bufferId, 4, 4, 7))
    val damage = DamageProducer.forTransition(holding(typing), holding(grown))
    val spans  = Damage.damagedSpans(bufferId, damage)
    def covered(column: Int): Boolean =
      spans.exists(span => span.row == 4 && span.fromColumn <= column && span.toColumn.forall(column < _))
    Damage.damagedLines(bufferId, damage) shouldBe empty
    (4 until 7).forall(covered) shouldBe true
    covered(8) shouldBe false
  }

  "A spell mark reaching past the held word" should "have its cells repainted as the hold starts and ends" in {
    val mark = com.serenity.lsp.model.Diagnostic(
      com.serenity.lsp.model
        .LspRange(com.serenity.lsp.model.LspPosition(4, 0), com.serenity.lsp.model.LspPosition(4, 7)),
      Some(com.serenity.lsp.model.DiagnosticSeverity.Information),
      "Possible spelling issue",
      source = Some(com.serenity.spellcheck.SpellChecker.Source),
      code = Some(com.serenity.spellcheck.SpellChecker.UnknownWordCode)
    )
    def marked(state: AppState): AppState =
      val uri = com.serenity.spellcheck.SpellChecker.diagnosticsUri(state.persisted.buffers(bufferId))
      state.copy(runtime =
        state.runtime.copy(languageService =
          state.runtime.languageService
            .copy(diagnosticsState = DiagnosticsState(diagnostics = Map(uri -> LineDiagnostics.of(List(mark)))))
        )
      )
    val held   = WordInProgress.Held(HeldWord(bufferId, 4, 4, 7))
    val damage = DamageProducer.forTransition(marked(holding(WordInProgress.Idle)), marked(holding(held)))
    val spans  = Damage.damagedSpans(bufferId, damage)
    (0 until 7).forall(column =>
      spans.exists(span => span.row == 4 && span.fromColumn <= column && span.toColumn.forall(column < _))
    ) shouldBe true
  }

  "An unchanged hold" should "repaint nothing" in {
    val held = WordInProgress.Held(HeldWord(bufferId, 4, 0, 3))
    DamageProducer.forTransition(holding(held), holding(held)) shouldBe Damage.Nothing
  }
