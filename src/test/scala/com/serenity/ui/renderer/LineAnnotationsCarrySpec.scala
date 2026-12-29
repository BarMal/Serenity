package com.serenity.ui.renderer

import java.util.concurrent.atomic.AtomicInteger

import scala.util.Random

import com.serenity.lsp.client.DocumentUri
import com.serenity.lsp.model.{Diagnostic, DiagnosticSeverity, LspPosition, LspRange}
import com.serenity.rope.{Balance, ChangeSet, Rope}
import com.serenity.state.models.{AnnotationLineIndex, DiagnosticsMove, DiagnosticsState, LineDiagnostics}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The diagnostics a frame shows on its visible lines, carried from the last frame's through the edit that moved them
  * rather than looked up again on every line (#2445, D3). Carried, they must be what looking them all up gives, at
  * every step of a run of edits that splits and joins lines above the marks.
  */
class LineAnnotationsCarrySpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val visibleFrom                 = 4
  private val visibleTo                   = 30
  private def visible(line: Int): Boolean = line >= visibleFrom && line <= visibleTo
  private val visibleLines: Set[Int]      = (visibleFrom to visibleTo).toSet

  private def lookedUp(diagnostics: LineDiagnostics): Map[Int, List[Diagnostic]] =
    AnnotationLineIndex.from(Nil, diagnostics).diagnosticsOnLines(visibleLines)

  private def markedWords(text: Rope, random: Random): LineDiagnostics =
    LineDiagnostics.of((0 until text.lineCount).toList.flatMap { line =>
      val words = text
        .getLine(line)
        .getOrElse("")
        .split(" ")
        .toList
        .scanLeft(0)(_ + _.length + 1)
        .zip(
          text.getLine(line).getOrElse("").split(" ").toList
        )
      words.collect {
        case (column, word) if word.nonEmpty && random.nextInt(3) == 0 =>
          Diagnostic(
            range = LspRange(LspPosition(line, column), LspPosition(line, column + word.length)),
            severity = Some(DiagnosticSeverity.Warning),
            message = s"mark on $word",
            source = Some("test")
          )
      }
    })

  private def lineStart(text: Rope, line: Int): Int =
    (0 until line).foldLeft(0)((offset, at) => offset + text.getLine(at).fold(0)(_.length) + 1)

  /** Enter and joining a line to the one above are most of the edits, and most fall above some marks. */
  private def edited(text: Rope, random: Random): Rope =
    val line   = random.nextInt(text.lineCount.max(1))
    val start  = lineStart(text, line)
    val length = text.getLine(line).fold(0)(_.length)
    val at     = start + random.nextInt(length + 1)
    random.nextInt(10) match
      case 0 | 1 | 2 => text.insert(at, "\n").getOrElse(text)
      case 3 | 4 | 5 => if line > 0 then text.delete(start - 1, start).getOrElse(text) else text
      case 6 | 7     => text.insert(at, "x").getOrElse(text)
      case 8         => if at < start + length then text.delete(at, at + 1).getOrElse(text) else text
      case _         => text.insert(at, "two words\n").getOrElse(text)

  private val prose: Rope =
    Rope((1 to 40).map(line => (1 to 8).map(word => s"l${line}w$word").mkString(" ")).mkString("\n"))

  "Diagnostics carried through each edit" should "be what looking them up gives, at every step" in
    List(11L, 23L, 47L).foreach { seed =>
      val random = new Random(seed)
      val start  = markedWords(prose, random)
      val (_, _, _, mismatches) = (1 to 300).foldLeft((prose, start, lookedUp(start), List.empty[String])) {
        case ((text, diagnostics, held, wrong), step) =>
          val (nextText, next, move) =
            if random.nextInt(25) == 0 then (text, markedWords(text, random), None)
            else
              val after = edited(text, random)
              val carry = diagnostics.carried(ChangeSet.fromDiff(text, after), text, after)
              (
                after,
                carry.diagnostics,
                Some(
                  DiagnosticsMove(diagnostics, carry.diagnostics, carry.lines, Some(carry.retouched), carry.shiftedFrom)
                )
              )
          val shown =
            LineAnnotationsCarry.diagnosticsCarried(held, diagnostics, next, move, visible).getOrElse(lookedUp(next))
          val expected = lookedUp(next)
          val report = Option.when(shown != expected)(
            s"seed $seed step $step (move ${move.map(m => s"lines ${m.lines} shift ${m.shiftedFrom}")}): " +
              s"lines ${(shown.keySet ++ expected.keySet).filter(l => shown.get(l) != expected.get(l)).toList.sorted}"
          )
          (nextText, next, shown, wrong ++ report)
      }
      withClue(mismatches.take(3).mkString("\n"))(mismatches shouldBe empty)
    }

  "A keystroke inside one marked line" should "look up only the lines it changed" in {
    val random = new Random(5L)
    val before = markedWords(prose, random)
    val at     = lineStart(prose, 10) + 3
    val after  = prose.insert(at, "x").getOrElse(prose)
    val carry  = before.carried(ChangeSet.fromDiff(prose, after), prose, after)
    val move   = DiagnosticsMove(before, carry.diagnostics, carry.lines, Some(carry.retouched), carry.shiftedFrom)
    val looked = AtomicInteger(0)

    val shown = LineAnnotationsCarry.diagnosticsCarried(
      lookedUp(before),
      before,
      carry.diagnostics,
      Some(move),
      visible,
      line =>
        val _ = looked.incrementAndGet()
        carry.diagnostics.onLine(line)
    )

    shown shouldBe Some(lookedUp(carry.diagnostics))
    looked.get() should be <= 1
  }

  "An edit that shifts the lines below it" should "not be carried line by line" in {
    val random = new Random(9L)
    val before = markedWords(prose, random)
    val at     = lineStart(prose, 6)
    val after  = prose.insert(at, "\n").getOrElse(prose)
    val carry  = before.carried(ChangeSet.fromDiff(prose, after), prose, after)
    val move   = DiagnosticsMove(before, carry.diagnostics, carry.lines, Some(carry.retouched), carry.shiftedFrom)

    move.shiftedFrom should not be empty
    LineAnnotationsCarry.diagnosticsCarried(
      lookedUp(before),
      before,
      carry.diagnostics,
      Some(move),
      visible
    ) shouldBe None
  }

  "A republish with no move of its own" should "be looked up on the visible lines, not diffed across the document" in {
    val random = new Random(13L)
    val before = markedWords(prose, random)
    val now    = markedWords(prose, random)

    LineAnnotationsCarry.diagnosticsCarried(lookedUp(before), before, now, None, visible) shouldBe None
  }

  "Diagnostics that did not change" should "be kept as they were" in {
    val before = markedWords(prose, new Random(17L))

    LineAnnotationsCarry.diagnosticsCarried(lookedUp(before), before, before, None, visible) shouldBe
      Some(lookedUp(before))
  }

  "A key's edit and its check's publish in one frame" should "be carried through as the one move between them" in {
    val random    = new Random(29L)
    val uri       = DocumentUri("file:///carried.md")
    val before    = markedWords(prose, random)
    val at        = lineStart(prose, 10) + 3
    val after     = prose.insert(at, "x").getOrElse(prose)
    val carry     = before.carried(ChangeSet.fromDiff(prose, after), prose, after)
    val edit      = DiagnosticsMove(before, carry.diagnostics, carry.lines, Some(carry.retouched), carry.shiftedFrom)
    val republish = carry.diagnostics.replacingLines(10, 10, markedWords(after, random).onLine(10))
    val publish = DiagnosticsMove(carry.diagnostics, republish.diagnostics, republish.lines, Some(republish.retouched))
    val chain   = DiagnosticsState().recordingMove(uri, edit).recordingMove(uri, publish)

    LineAnnotationsCarry.diagnosticsCarried(
      lookedUp(before),
      before,
      republish.diagnostics,
      chain.moveBetween(uri, before, republish.diagnostics),
      visible
    ) shouldBe Some(lookedUp(republish.diagnostics))
  }
