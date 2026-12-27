package com.serenity.state.manager

import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.{Balance, ChangeSet, Rope}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** An edit carries a line's diagnostics with its text. A mark that only moved along with the text it marks draws where
  * it did against that text, so the rows the frame keeps still show it and the rows it redraws draw it again; only the
  * marks the edit itself reshaped, cut or removed damage the cells they were and are on, not the whole line, which in
  * prose is a paragraph of many rows.
  */
class DiagnosticEditDamageSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(0)
  private val text     = "the cat teh sat on teh mat and wrld went home"

  private def mark(start: Int, end: Int): Diagnostic =
    Diagnostic(
      LspRange(LspPosition(0, start), LspPosition(0, end)),
      Some(DiagnosticSeverity.Information),
      "Possible spelling issue",
      source = Some(SpellChecker.Source),
      code = Some(SpellChecker.UnknownWordCode)
    )

  private val marks = List(mark(8, 11), mark(19, 22), mark(31, 35))

  private val marked: AppState =
    val initial = AppState.initial(com.serenity.config.AppConfig.conventional)
    val buffer  = initial.persisted.buffers(bufferId)
    val written = buffer.copy(document = buffer.document.copy(content = Rope(text)))
    initial.copy(
      persisted = initial.persisted.copy(buffers = initial.persisted.buffers.updated(bufferId, written)),
      runtime = initial.runtime.copy(languageService =
        initial.runtime.languageService.copy(diagnosticsState =
          DiagnosticsState(diagnostics = Map(SpellChecker.diagnosticsUri(written) -> LineDiagnostics.of(marks)))
        )
      )
    )

  /** `marked` with `inserted` typed over `removed` characters at `at`, its diagnostics carried as a commit carries
    * them.
    */
  private def edited(at: Int, removed: Int, inserted: String): AppState =
    val buffer  = marked.persisted.buffers(bufferId)
    val content = buffer.document.content
    val next    = Rope(content.sliceString(0, at) + inserted + content.sliceString(at + removed, content.weight))
    val change  = ChangeSet.single(content.weight, at, at + removed, inserted)
    DiagnosticsEditRemap.carried(
      marked,
      marked.copy(persisted =
        marked.persisted.copy(buffers =
          marked.persisted.buffers.updated(bufferId, buffer.copy(document = buffer.document.edited(next, change)))
        )
      )
    )

  private def damageOf(after: AppState): Damage = DamageProducer.forTransition(marked, after)

  "A key typed before marked words on its line" should "damage its own cell and no whole line" in {
    val after = edited(1, 0, "x")
    after.runtime.languageService.diagnosticsState.lastMoves should not be empty
    Damage.damagedLines(bufferId, damageOf(after)) shouldBe empty
    Damage.damagedSpans(bufferId, damageOf(after)) shouldBe Set(Damage.BufferCells(bufferId, 0, 1, Some(2)))
  }

  "A key typed inside a marked word" should "damage that word's cells, as they were and are, and no whole line" in {
    val after   = edited(9, 0, "x")
    val damaged = Damage.damagedSpans(bufferId, damageOf(after))
    def covered(column: Int): Boolean =
      damaged.exists(span => span.row == 0 && span.fromColumn <= column && span.toColumn.forall(column < _))
    Damage.damagedLines(bufferId, damageOf(after)) shouldBe empty
    (8 until 12).forall(covered) shouldBe true
    (12 until text.length + 1).exists(covered) shouldBe false
  }

  "Deleting a marked word" should "damage the cells its mark was on" in {
    val after = edited(8, 3, "")
    Damage.damagedLines(bufferId, damageOf(after)) shouldBe empty
    Damage.damagedSpans(bufferId, damageOf(after)) should contain(Damage.BufferCells(bufferId, 0, 8, Some(11)))
  }

  "Marks changed by anything but an edit" should "damage the cells of the marks that came or went" in {
    val held = marked.runtime.languageService.diagnosticsState
    val uri  = SpellChecker.diagnosticsUri(marked.persisted.buffers(bufferId))
    val published = marked.copy(runtime =
      marked.runtime.copy(languageService =
        marked.runtime.languageService.copy(diagnosticsState = held.published(uri, marks.drop(1)))
      )
    )
    DamageProducer.forTransition(marked, published) shouldBe Damage.BufferCells(bufferId, 0, 8, Some(11))
  }
