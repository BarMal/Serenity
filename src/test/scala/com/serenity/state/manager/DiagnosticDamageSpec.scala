package com.serenity.state.manager

import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.{Balance, Rope}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.*
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/** Finishing one misspelled word marks one line, so one line is repainted, however many others are marked. */
class DiagnosticDamageSpec extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks:

  given Balance = Balance.default

  private val bufferId = BufferId(0)

  private def mark(line: Int, from: Int = 0, lines: Int = 1): Diagnostic =
    Diagnostic(
      LspRange(LspPosition(line, from), LspPosition(line + lines - 1, from + 3)),
      Some(DiagnosticSeverity.Warning),
      "w",
      Some("spell-check")
    )

  private val unmarked: AppState =
    val initial = AppState.initial(com.serenity.config.AppConfig.conventional)
    val buffer  = initial.persisted.buffers(bufferId)
    initial.copy(persisted =
      initial.persisted.copy(buffers =
        initial.persisted.buffers.updated(
          bufferId,
          buffer.copy(document = buffer.document.copy(content = Rope(List.fill(40)("teh cat sat").mkString("\n"))))
        )
      )
    )

  private def marked(marks: List[Diagnostic]): AppState =
    val service = unmarked.runtime.languageService
    val uri     = SpellChecker.diagnosticsUri(unmarked.persisted.buffers(bufferId))
    unmarked.copy(runtime =
      unmarked.runtime.copy(languageService =
        service.copy(diagnosticsState =
          service.diagnosticsState.copy(diagnostics = Map(uri -> LineDiagnostics.of(marks)))
        )
      )
    )

  private def damage(before: List[Diagnostic], after: List[Diagnostic]): Damage =
    DamageProducer.forTransition(marked(before), marked(after))

  private val everyLine = (0 until 40).toList.map(mark(_))

  "A mark added among many" should "repaint its own line alone" in {
    damage(everyLine, everyLine.take(21) ++ (mark(20, from = 8) :: everyLine.drop(21))) shouldBe
      Damage.BufferRows(bufferId, Set(20))
  }

  "A mark removed among many" should "repaint its own line alone" in {
    damage(everyLine, everyLine.patch(20, Nil, 1)) shouldBe Damage.BufferRows(bufferId, Set(20))
  }

  "One mark added and another removed" should "repaint their two lines, not those between" in {
    val added = everyLine.take(6) ++ (mark(5, from = 8) :: everyLine.drop(6))
    damage(everyLine, added.filterNot(_ == mark(30))) shouldBe Damage.BufferRows(bufferId, Set(5, 30))
  }

  "A mark over several lines" should "repaint each of them when it goes" in {
    damage(mark(3, lines = 3) :: everyLine, everyLine) shouldBe Damage.BufferRows(bufferId, Set(3, 4, 5))
  }

  "The same marks found again" should "repaint nothing" in {
    damage(everyLine, everyLine.map(_.copy())) shouldBe Damage.Nothing
  }

  private val marks: Gen[List[Diagnostic]] =
    Gen.listOf(
      for
        line  <- Gen.choose(0, 9)
        from  <- Gen.choose(0, 2)
        lines <- Gen.choose(1, 3)
      yield mark(line, from, lines)
    )

  "Any change of marks" should "repaint exactly the lines whose marks differ, and carry the index to the new ones" in
    forAll(marks, marks, marks, marks) { (start, before, after, end) =>
      val was      = start ++ before ++ end
      val now      = start ++ after ++ end
      val wasMarks = AnnotationLineIndex.from(Nil, LineDiagnostics.of(was)).diagnosticsByLine
      val nowMarks = AnnotationLineIndex.from(Nil, LineDiagnostics.of(now)).diagnosticsByLine
      val differ   = (0 to 12).filter(line => wasMarks.get(line) != nowMarks.get(line)).toSet

      damage(was, now) shouldBe (if differ.isEmpty then Damage.Nothing else Damage.BufferRows(bufferId, differ))
      AnnotationLineIndex
        .from(Nil, LineDiagnostics.of(was))
        .carriedTo(Nil, LineDiagnostics.of(now))
        .diagnosticsByLine shouldBe nowMarks
    }
