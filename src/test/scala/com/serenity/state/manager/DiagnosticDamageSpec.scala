package com.serenity.state.manager

import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.{Balance, Rope}
import com.serenity.spellcheck.SpellChecker
import com.serenity.state.models.*
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/** Finishing one misspelled word marks one word, so the cells it covers are repainted, however many others are marked;
  * a mark over several lines repaints those lines.
  */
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

  "A mark added among many" should "repaint its own cells alone" in {
    damage(everyLine, everyLine.take(21) ++ (mark(20, from = 8) :: everyLine.drop(21))) shouldBe
      Damage.BufferCells(bufferId, 20, 8, Some(11))
  }

  "A mark removed among many" should "repaint its own cells alone" in {
    damage(everyLine, everyLine.patch(20, Nil, 1)) shouldBe Damage.BufferCells(bufferId, 20, 0, Some(3))
  }

  "One mark added and another removed" should "repaint the cells of the two, not the lines between" in {
    val added = everyLine.take(6) ++ (mark(5, from = 8) :: everyLine.drop(6))
    damage(everyLine, added.filterNot(_ == mark(30))) shouldBe
      Damage.Combined(Set(Damage.BufferCells(bufferId, 5, 8, Some(11)), Damage.BufferCells(bufferId, 30, 0, Some(3))))
  }

  "A mark over several lines" should "repaint each of them when it goes" in {
    damage(mark(3, lines = 3) :: everyLine, everyLine) shouldBe Damage.BufferRows(bufferId, Set(3, 4, 5))
  }

  "The same marks found again" should "repaint nothing" in {
    damage(everyLine, everyLine.map(_.copy())) shouldBe Damage.Nothing
  }

  private val shownRows = unmarked.persisted.buffers(bufferId).viewport.visibleLines

  "A publish marking as many lines as the pane shows rows" should "repaint each mark's cells" in {
    damage(Nil, everyLine.take(shownRows)) shouldBe
      Damage.Combined(
        everyLine.take(shownRows).map(m => Damage.BufferCells(bufferId, m.range.start.line, 0, Some(3))).toSet
      )
  }

  "A publish marking more lines than the pane shows rows" should "repaint those lines, as a publish of the whole document does" in {
    damage(Nil, everyLine) shouldBe Damage.BufferRows(bufferId, (0 until 40).toSet)
  }

  private val marks: Gen[List[Diagnostic]] =
    Gen.listOf(
      for
        line  <- Gen.choose(0, 9)
        from  <- Gen.choose(0, 2)
        lines <- Gen.choose(1, 3)
      yield mark(line, from, lines)
    )

  /** Whether `damage` repaints the cell at `line`, `column`: a cell span over it, or its whole line. */
  private def repaints(damage: Damage, line: Int, column: Int): Boolean =
    Damage.damagedLines(bufferId, damage).contains(line) ||
      Damage
        .damagedSpans(bufferId, damage)
        .exists(span => span.row == line && span.fromColumn <= column && span.toColumn.forall(column < _))

  private def cellsOf(diagnostic: Diagnostic): List[(Int, Int)] =
    val range = diagnostic.range
    if range.start.line == range.end.line then
      (range.start.character until range.end.character.max(range.start.character + 1)).map(range.start.line -> _).toList
    else (range.start.line to range.end.line).map(_ -> 0).toList

  "Any change of marks" should
    "repaint every cell of each mark that came or went, nothing of the marks that stayed, and carry the index; past the pane's rows' worth of lines, those lines" in
    forAll(marks, marks, marks, marks) { (start, before, after, end) =>
      val was                  = start ++ before ++ end
      val now                  = start ++ after ++ end
      val nowMarks             = AnnotationLineIndex.from(Nil, LineDiagnostics.of(now)).diagnosticsByLine
      val counts               = (marks: List[Diagnostic]) => marks.groupMapReduce(identity)(_ => 1)(_ + _)
      val (wasCount, nowCount) = (counts(was), counts(now))
      val changed   = (wasCount.keySet ++ nowCount.keySet).filter(mark => wasCount.get(mark) != nowCount.get(mark))
      val repainted = damage(was, now)

      if changed.isEmpty then repainted shouldBe Damage.Nothing
      changed.foreach(mark =>
        withClue(s"changed $mark: ")(
          cellsOf(mark).forall((line, column) => repaints(repainted, line, column)) shouldBe true
        )
      )
      val changedLines = changed.toList.flatMap(mark => mark.range.start.line to mark.range.end.line).toSet
      val asRows =
        Damage.damagedSpans(bufferId, repainted).isEmpty &&
          changed.exists(mark => mark.range.start.line == mark.range.end.line)
      if changedLines.size > shownRows then asRows shouldBe true
      if asRows then
        changedLines.diff(Damage.damagedLines(bufferId, repainted)) shouldBe empty
        Damage
          .damagedLines(bufferId, repainted)
          .filterNot(line => (was ++ now).exists(mark => mark.range.start.line <= line && line <= mark.range.end.line))
          .shouldBe(empty)
      val changedCells = changed.toList.flatMap(cellsOf).toSet
      Damage.damagedSpans(bufferId, repainted).foreach { span =>
        withClue(s"repainted $span: ")(
          (span.fromColumn until span.toColumn.getOrElse(span.fromColumn + 1))
            .forall(column => changedCells.contains(span.row -> column)) shouldBe true
        )
      }
      val multiLineChanged = changed.filter(mark => mark.range.start.line != mark.range.end.line)
      if !asRows then
        Damage
          .damagedLines(bufferId, repainted)
          .foreach(line =>
            withClue(s"repainted line $line: ")(
              multiLineChanged
                .exists(mark => mark.range.start.line <= line && line <= mark.range.end.line) shouldBe true
            )
          )
      AnnotationLineIndex
        .from(Nil, LineDiagnostics.of(was))
        .carriedTo(Nil, LineDiagnostics.of(now))
        .diagnosticsByLine shouldBe nowMarks
    }
