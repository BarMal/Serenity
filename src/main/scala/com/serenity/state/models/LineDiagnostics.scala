package com.serenity.state.models

import scala.annotation.tailrec

import com.serenity.lsp.model.{Diagnostic, LspPosition, LspRange}
import com.serenity.rope.{ChangeSet, Rope}

/** A document's diagnostics in blocks by the line each starts on (#1924). An edit moves the diagnostics that can reach
  * the lines it touches, as [[DiagnosticsEditRemap]] moves them; the ones below those lines move as whole blocks, by a
  * shift each block applies when it is next read, so an Enter near the top of a long document costs the blocks below it
  * and not their diagnostics.
  */
final class LineDiagnostics private (
    blocks: Vector[LineDiagnostics.Block],
    val blockLines: Int,
    maxSpan: Int,
    count: Int
) extends scala.collection.immutable.Seq[Diagnostic]:

  override def isEmpty: Boolean = count == 0

  /** Every diagnostic, by the line it starts on. */
  lazy val all: List[Diagnostic] = blocks.iterator.flatMap(_.diagnostics).toList

  private lazy val indexed: Vector[Diagnostic] = all.toVector

  override def apply(index: Int): Diagnostic  = indexed(index)
  override def length: Int                    = count
  override def iterator: Iterator[Diagnostic] = all.iterator

  /** The diagnostics whose range covers `line`, as [[AnnotationLineIndex.diagnosticsBySpannedLine]] groups them. */
  def onLine(line: Int): List[Diagnostic] =
    val last = blockAtOrBefore(line)
    if last < 0 then Nil
    else
      (blockAtOrBefore(line - maxSpan).max(0) to last).iterator
        .flatMap(index => blocks(index).diagnostics)
        .filter(diagnostic =>
          diagnostic.range.start.line <= line && line <= AnnotationLineIndex.lastSpannedLine(diagnostic)
        )
        .toList

  /** These diagnostics carried through `change`, which turned `before` into `after`. */
  def carried(change: ChangeSet, before: Rope, after: Rope): LineDiagnostics.Carry =
    change.oldEnvelope match
      case Some((from, to)) if !isEmpty =>
        val (startLine, startColumn) = before.offsetToLineColumn(from)
        val endLine                  = before.offsetToLineColumn(to)._1
        val lineShift                = after.newlineCount - before.newlineCount
        def untouched(diagnostic: Diagnostic): Boolean =
          val range = diagnostic.range
          range.start == range.end || range.end.line < startLine ||
          (range.end.line == startLine && range.end.character <= startColumn)
        val first = blockAtOrBefore(startLine - maxSpan).max(0)
        val last  = blockAtOrBefore(endLine)
        val reach = if last < first then Vector.empty else blocks.slice(first, last + 1)
        val (kept, moved, below, lines) =
          reach.iterator
            .flatMap(_.diagnostics)
            .foldLeft((Vector.empty[Diagnostic], 0, Vector.empty[Diagnostic], Set.empty[Int])) {
              case ((kept, moved, below, lines), diagnostic) =>
                if diagnostic.range.start.line > endLine then (kept, moved, below :+ diagnostic, lines)
                else if untouched(diagnostic) then (kept :+ diagnostic, moved, below, lines)
                else
                  val carried = DiagnosticsEditRemap.moved(diagnostic, change, before, after)
                  val spanned = AnnotationLineIndex.spannedLines(diagnostic).toSet ++
                    carried.toList.flatMap(AnnotationLineIndex.spannedLines(_))
                  (carried.fold(kept)(kept :+ _), moved + 1, below, lines ++ spanned)
            }
        if moved == 0 && lineShift == 0 then LineDiagnostics.Carry(this, Set.empty, 0)
        else
          val rest = blocks.drop(last + 1).map(_.shiftedBy(lineShift))
          val regrouped =
            blocks.take(first) ++ LineDiagnostics.blocksOf(kept.sortBy(_.range.start.line), blockLines) ++
              LineDiagnostics.shiftedBlock(below, lineShift) ++ rest
          val span  = kept.foldLeft(maxSpan)((widest, diagnostic) => widest.max(LineDiagnostics.spanOf(diagnostic)))
          val total = regrouped.foldLeft(0)(_ + _.count)
          LineDiagnostics.Carry(new LineDiagnostics(regrouped, blockLines, span, total), lines, moved)
      case _ => LineDiagnostics.Carry(this, Set.empty, 0)

  /** The last block starting at or before `line`, or -1 when every block starts after it. */
  private def blockAtOrBefore(line: Int): Int =
    @tailrec
    def search(low: Int, high: Int, found: Int): Int =
      if low > high then found
      else
        val middle = (low + high) >>> 1
        if blocks(middle).startLine <= line then search(middle + 1, high, middle) else search(low, middle - 1, found)
    search(0, blocks.length - 1, -1)

object LineDiagnostics:

  /** What carrying diagnostics through an edit gave: the diagnostics, the lines whose diagnostics it moved one by one
    * (before the edit and after it), and how many it moved one by one.
    */
  final case class Carry(diagnostics: LineDiagnostics, lines: Set[Int], remapped: Int)

  private val DefaultBlockLines = 64

  val empty: LineDiagnostics = new LineDiagnostics(Vector.empty, DefaultBlockLines, 0, 0)

  def of(diagnostics: List[Diagnostic], blockLines: Int = DefaultBlockLines): LineDiagnostics =
    if diagnostics.isEmpty then new LineDiagnostics(Vector.empty, blockLines, 0, 0)
    else
      val sorted = diagnostics.toVector.sortBy(_.range.start.line)
      new LineDiagnostics(
        blocksOf(sorted, blockLines),
        blockLines,
        sorted.foldLeft(0)((widest, diagnostic) => widest.max(spanOf(diagnostic))),
        sorted.size
      )

  /** Each document's diagnostics as one list, by line. */
  def lists[K](byDocument: Map[K, LineDiagnostics]): Map[K, List[Diagnostic]] =
    byDocument.view.mapValues(_.all).toMap

  /** `lists` kept by line, reusing the entry `held` has for any document whose list is the one that entry hands out, so
    * a document whose diagnostics did not change keeps the same instance.
    */
  def byDocument[K](held: Map[K, LineDiagnostics], lists: Map[K, List[Diagnostic]]): Map[K, LineDiagnostics] =
    lists.map((key, list) => key -> held.get(key).filter(_.all eq list).getOrElse(of(list)))

  /** Diagnostics starting from `startLine` on, stored as they were before their lines moved by `shift`, which is
    * applied to them when they are first read.
    */
  final private[models] class Block(val startLine: Int, shift: Int, stored: Vector[Diagnostic]):
    lazy val diagnostics: Vector[Diagnostic] = if shift == 0 then stored else stored.map(shifted(_, shift))
    def count: Int                           = stored.length
    def shiftedBy(lines: Int): Block = if lines == 0 then this else Block(startLine + lines, shift + lines, stored)

  private def spanOf(diagnostic: Diagnostic): Int =
    AnnotationLineIndex.lastSpannedLine(diagnostic) - diagnostic.range.start.line

  /** `sorted` (by start line) in blocks of at most `blockLines` lines each. */
  private def blocksOf(sorted: Vector[Diagnostic], blockLines: Int): Vector[Block] =
    @tailrec
    def grouped(rest: Vector[Diagnostic], done: Vector[Block]): Vector[Block] =
      rest.headOption match
        case None => done
        case Some(first) =>
          val firstLine     = first.range.start.line
          val (taken, more) = rest.span(_.range.start.line < firstLine + blockLines)
          grouped(more, done :+ Block(firstLine, 0, taken))
    grouped(sorted, Vector.empty)

  private def shiftedBlock(diagnostics: Vector[Diagnostic], shift: Int): Vector[Block] =
    diagnostics.headOption.fold(Vector.empty[Block]) { first =>
      Vector(Block(first.range.start.line, 0, diagnostics).shiftedBy(shift))
    }

  private def shifted(diagnostic: Diagnostic, lines: Int): Diagnostic =
    val range = diagnostic.range
    diagnostic.copy(range =
      LspRange(
        LspPosition(range.start.line + lines, range.start.character),
        LspPosition(range.end.line + lines, range.end.character)
      )
    )
