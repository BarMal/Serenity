package com.serenity.state.manager

import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.{Balance, ChangeSet, Rope}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** An edit that adds or removes a line moves the marks below it onto other lines (#3182). A row keeps its pixels when
  * its line and text look as they did, which another line's identical text can make true, so the lines a mark left and
  * the line it now sits on are damaged, as the marks on them are not what they were.
  */
class ShiftedMarksDamageSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(0)
  private val text     = List("one", "two", "three", "Mm word", "Mm word", "six").mkString("\n")

  private def mark(line: Int): Diagnostic =
    Diagnostic(
      LspRange(LspPosition(line, 0), LspPosition(line, 2)),
      Some(DiagnosticSeverity.Information),
      "Possible spelling issue",
      source = Some(SpellChecker.Source),
      code = Some(SpellChecker.UnknownWordCode)
    )

  private def marked(line: Int): AppState =
    val initial = AppState.initial(com.serenity.config.AppConfig.conventional)
    val buffer  = initial.persisted.buffers(bufferId)
    val written = buffer.copy(document = buffer.document.copy(content = Rope(text)))
    initial.copy(
      persisted = initial.persisted.copy(buffers = initial.persisted.buffers.updated(bufferId, written)),
      runtime = initial.runtime.copy(languageService =
        initial.runtime.languageService.copy(diagnosticsState =
          DiagnosticsState(diagnostics =
            Map(SpellChecker.diagnosticsUri(written) -> LineDiagnostics.of(List(mark(line))))
          )
        )
      )
    )

  /** `before` with `inserted` typed over `removed` characters at `at`, its diagnostics carried as a commit carries
    * them.
    */
  private def edited(before: AppState, at: Int, removed: Int, inserted: String): AppState =
    val buffer  = before.persisted.buffers(bufferId)
    val content = buffer.document.content
    val next    = Rope(content.sliceString(0, at) + inserted + content.sliceString(at + removed, content.weight))
    val change  = ChangeSet.single(content.weight, at, at + removed, inserted)
    DiagnosticsEditRemap.carried(
      before,
      before.copy(persisted =
        before.persisted.copy(buffers =
          before.persisted.buffers.updated(bufferId, buffer.copy(document = buffer.document.edited(next, change)))
        )
      )
    )

  private def marksOf(state: AppState): List[Int] =
    state.runtime.languageService.diagnosticsState.diagnostics.values.flatMap(_.all).map(_.range.start.line).toList

  "Joining two lines above a mark" should "damage both the line the mark left and the line it moved to" in {
    val before = marked(4)
    val after  = edited(before, "one".length, 1, "")
    marksOf(after) shouldBe List(3)
    val damage = DamageProducer.forTransition(before, after)
    Damage.damagesLine(bufferId, damage, 3) shouldBe true
    Damage.damagesLine(bufferId, damage, 4) shouldBe true
  }

  "An Enter above a mark" should "damage both the line the mark left and the line it moved to" in {
    val before = marked(3)
    val after  = edited(before, "one".length, 0, "\n")
    marksOf(after) shouldBe List(4)
    val damage = DamageProducer.forTransition(before, after)
    Damage.damagesLine(bufferId, damage, 3) shouldBe true
    Damage.damagesLine(bufferId, damage, 4) shouldBe true
  }
