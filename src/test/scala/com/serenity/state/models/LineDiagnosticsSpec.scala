package com.serenity.state.models

import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.{Balance, ChangeSet, Rope}
import org.scalacheck.Gen
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/** A document's diagnostics kept by line, so an edit moves the ones it touches and the lines below it move as a whole
  * (#1924): carried through any edit, they are the diagnostics [[DiagnosticsEditRemap.through]] gives, line for line.
  */
class LineDiagnosticsSpec extends AnyPropSpec with ScalaCheckPropertyChecks with Matchers:

  given Balance = Balance.default

  private given PropertyCheckConfiguration = PropertyCheckConfiguration(minSuccessful = 300)

  private def diagnostic(from: LspPosition, to: LspPosition, message: String): Diagnostic =
    Diagnostic(LspRange(from, to), Some(DiagnosticSeverity.Warning), message, Some("spell-check"), None)

  private val lineGen: Gen[String] =
    Gen.choose(0, 12).flatMap(n => Gen.listOfN(n, Gen.oneOf('a', 'b', ' ', 'c')).map(_.mkString))

  private val textGen: Gen[Vector[String]] = Gen.choose(1, 40).flatMap(n => Gen.listOfN(n, lineGen).map(_.toVector))

  private def positionGen(lines: Vector[String]): Gen[LspPosition] =
    for
      line   <- Gen.choose(0, lines.size - 1)
      column <- Gen.choose(0, lines(line).length)
    yield LspPosition(line, column)

  private def diagnosticsGen(lines: Vector[String]): Gen[List[Diagnostic]] =
    Gen.choose(0, 30).flatMap { n =>
      Gen
        .listOfN(
          n,
          for
            a       <- positionGen(lines)
            b       <- positionGen(lines)
            message <- Gen.oneOf("w", "x", "y")
          yield
            val (from, to) =
              if a.line < b.line || (a.line == b.line && a.character <= b.character) then (a, b) else (b, a)
            diagnostic(from, to, message)
        )
        .map(_.filterNot(found => found.range.start == found.range.end))
    }

  final private case class Edit(from: Int, to: Int, insert: String)

  private def editGen(text: Rope): Gen[Edit] =
    for
      a    <- Gen.choose(0, text.weight)
      span <- Gen.frequency(4 -> Gen.const(0), 2 -> Gen.choose(0, 6), 1 -> Gen.choose(0, text.weight))
      insert <- Gen.frequency(
        4 -> Gen.oneOf("x", "ab", " "),
        3 -> Gen.oneOf("\n", "a\nb", "\n\n\n"),
        2 -> Gen.const("")
      )
    yield Edit(a, (a + span).min(text.weight), insert)

  private def ordered(diagnostics: Iterable[Diagnostic]): List[Diagnostic] =
    diagnostics.toList.sortBy(d =>
      (d.range.start.line, d.range.start.character, d.range.end.line, d.range.end.character, d.message)
    )

  property("carried through any edit, they are the diagnostics the list carry gives, line for line") {
    forAll(textGen.flatMap(lines => diagnosticsGen(lines).map(lines -> _)), Gen.choose(1, 5)) {
      case ((lines, diagnostics), blockLines) =>
        val before = Rope(lines.mkString("\n"))
        forAll(editGen(before)) { edit =>
          val change = ChangeSet.single(before.weight, edit.from, edit.to, edit.insert)
          val after  = Rope(before.sliceString(0, edit.from) + edit.insert + before.sliceString(edit.to, before.weight))
          val listed = DiagnosticsEditRemap.through(diagnostics, change, before, after)
          val kept   = LineDiagnostics.of(diagnostics, blockLines).carried(change, before, after).diagnostics

          ordered(kept.all) shouldBe ordered(listed)
          kept.size shouldBe listed.size
          val byLine = AnnotationLineIndex.diagnosticsBySpannedLine(listed)
          (0 to after.newlineCount + 1).foreach { line =>
            withClue(s"line $line: ")(ordered(kept.onLine(line)) shouldBe ordered(byLine.getOrElse(line, Nil)))
          }
        }
    }
  }

  property("carried through several edits in a row, they stay the diagnostics the list carry gives") {
    forAll(textGen.flatMap(lines => diagnosticsGen(lines).map(lines -> _)), Gen.choose(1, 5)) {
      case ((lines, diagnostics), blockLines) =>
        val start = Rope(lines.mkString("\n"))
        val steps = Gen.listOfN(6, Gen.choose(0, 1000)).sample.getOrElse(Nil)
        steps.foldLeft((start, diagnostics, LineDiagnostics.of(diagnostics, blockLines))) {
          case ((before, listedBefore, keptBefore), seed) =>
            val edit =
              editGen(before).sample.getOrElse(Edit(seed % (before.weight + 1), seed % (before.weight + 1), "\n"))
            val change = ChangeSet.single(before.weight, edit.from, edit.to, edit.insert)
            val after =
              Rope(before.sliceString(0, edit.from) + edit.insert + before.sliceString(edit.to, before.weight))
            val listed = DiagnosticsEditRemap.through(listedBefore, change, before, after)
            val kept   = keptBefore.carried(change, before, after).diagnostics
            ordered(kept.all) shouldBe ordered(listed)
            (after, listed, kept)
        }
    }
  }

  property("an Enter near the top of a long document moves no diagnostic below it one by one") {
    val lines       = (0 until 100000).map(i => s"teh line $i")
    val before      = Rope(lines.mkString("\n"))
    val diagnostics = lines.indices.toList.map(i => diagnostic(LspPosition(i, 0), LspPosition(i, 3), "w"))
    val offset      = before.lineColumnToOffset(5, 6)
    val change      = ChangeSet.single(before.weight, offset, offset, "\n")
    val after       = Rope(before.sliceString(0, offset) + "\n" + before.sliceString(offset, before.weight))

    val carry = LineDiagnostics.of(diagnostics).carried(change, before, after)

    carry.remapped shouldBe 0
    carry.diagnostics.onLine(7) shouldBe List(diagnostic(LspPosition(7, 0), LspPosition(7, 3), "w"))
    carry.diagnostics.onLine(100000) shouldBe List(diagnostic(LspPosition(100000, 0), LspPosition(100000, 3), "w"))
    carry.diagnostics.size shouldBe 100000
  }

  property("a key typed into a line of prose reads only that line's marks, not the rest of their block") {
    // 100 marks to a line over 100 lines: 10,000, all in the blocks of 64 lines the edit reaches.
    val lines  = (0 until 100).map(line => (0 until 100).map(word => s"wor$word").mkString(" "))
    val before = Rope(lines.mkString("\n"))
    val diagnostics = for
      line  <- lines.indices.toList
      start <- lines(line).indices.filter(column => column == 0 || lines(line)(column - 1) == ' ').toList
    yield diagnostic(LspPosition(line, start), LspPosition(line, start + 3), "w")
    val offset = before.lineColumnToOffset(40, 50)
    val change = ChangeSet.single(before.weight, offset, offset, "x")
    val after  = Rope(before.sliceString(0, offset) + "x" + before.sliceString(offset, before.weight))

    val carry = LineDiagnostics.of(diagnostics).carried(change, before, after)

    diagnostics.size shouldBe 10000
    carry.examined shouldBe 100
    carry.diagnostics.onLine(40).map(_.range.start.character).take(12) shouldBe
      lines(40).indices
        .filter(column => column == 0 || lines(40)(column - 1) == ' ')
        .take(12)
        .map(start => if start >= 50 then start + 1 else start)
    carry.diagnostics.size shouldBe 10000
  }

  property(
    "a diagnostic over several lines is on every line it covers, not on the line its range ends at the start of"
  ) {
    val spanning = diagnostic(LspPosition(2, 4), LspPosition(5, 0), "w")
    val kept     = LineDiagnostics.of(List(spanning), blockLines = 2)
    (0 to 6).map(kept.onLine(_).nonEmpty) shouldBe Vector(false, false, true, true, true, false, false)
  }

  property("an empty set stays empty through an edit") {
    val before = Rope("abc\ndef")
    val change = ChangeSet.single(before.weight, 1, 1, "\n")
    val carry  = LineDiagnostics.empty.carried(change, before, Rope("a\nbc\ndef"))
    carry.diagnostics.isEmpty shouldBe true
    carry.remapped shouldBe 0
  }

  property("an empty-range diagnostic below an inserted line moves down with its line") {
    val before = Rope("abc\ndef\nghi")
    val marker = diagnostic(LspPosition(2, 1), LspPosition(2, 1), "w")
    val change = ChangeSet.single(before.weight, 1, 1, "\n")
    val carry  = LineDiagnostics.of(List(marker)).carried(change, before, Rope("a\nbc\ndef\nghi"))
    carry.diagnostics.all shouldBe List(diagnostic(LspPosition(3, 1), LspPosition(3, 1), "w"))
  }
