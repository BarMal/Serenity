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
        val (startLine, startColumn)   = before.offsetToLineColumn(from)
        val (endLine, endColumn)       = before.offsetToLineColumn(to)
        val lineShift                  = after.newlineCount - before.newlineCount
        val (newEndLine, newEndColumn) = after.offsetToLineColumn(to + after.weight - before.weight)
        // Text after the edit is unchanged, so a position past it keeps its distance from the edit's end: no offset
        // conversion through the ropes, which a paragraph of prose with dozens of marks after the caret would pay each.
        def pastEdit(position: LspPosition): Boolean =
          position.line > endLine || (position.line == endLine && position.character > endColumn)
        def shiftedPastEdit(position: LspPosition): LspPosition =
          if position.line > endLine then LspPosition(position.line + lineShift, position.character)
          else LspPosition(newEndLine, newEndColumn + position.character - endColumn)
        def carriedThrough(diagnostic: Diagnostic): Option[Diagnostic] =
          val range = diagnostic.range
          if pastEdit(range.start) then
            Some(diagnostic.copy(range = LspRange(shiftedPastEdit(range.start), shiftedPastEdit(range.end))))
          else DiagnosticsEditRemap.moved(diagnostic, change, before, after)
        def untouched(diagnostic: Diagnostic): Boolean =
          diagnostic.range.start == diagnostic.range.end ||
            DiagnosticsEditRemap.endsBeforeEdit(diagnostic, startLine, startColumn)
        val reachLine = startLine - maxSpan
        val first     = blockAtOrBefore(reachLine).max(0)
        val last      = blockAtOrBefore(endLine)
        val reach     = if last < first then Vector.empty else blocks.slice(first, last + 1)
        // Only diagnostics starting from `reachLine` through `endLine` can be touched; the ones before stay and the
        // ones after move by the line shift. A block holds 64 lines, which in prose can be thousands of diagnostics,
        // so each block is cut at those lines by binary search rather than walked.
        val cuts   = reach.map(block => (block, block.indexFrom(reachLine), block.indexFrom(endLine + 1)))
        val window = cuts.flatMap((block, from, until) => block.between(from, until))
        val moved  = window.count(!untouched(_))
        if moved == 0 && lineShift == 0 then LineDiagnostics.Carry(this, Set.empty, 0, window.length)
        else
          val kept = window.iterator.flatMap { diagnostic =>
            if untouched(diagnostic) then Iterator.single(diagnostic) else carriedThrough(diagnostic).iterator
          }.toVector
          def lineAfter(line: Int): Int = if line > endLine then line + lineShift else newEndLine
          val lines = window.iterator
            .filterNot(untouched)
            .flatMap { was =>
              val after =
                if pastEdit(was.range.start) then
                  lineAfter(was.range.start.line) to lineAfter(AnnotationLineIndex.lastSpannedLine(was))
                else carriedThrough(was).fold(Range(0, 0))(AnnotationLineIndex.spannedLines)
              AnnotationLineIndex.spannedLines(was).iterator ++ after.iterator
            }
            .toSet
          // A mark wholly past the edit moves with the text it marks, so it draws where it did against that text; the
          // rest of the ones the edit touched were reshaped, cut or removed, and are drawn differently where they were
          // and where they are.
          val retouched = window.iterator
            .filterNot(diagnostic => untouched(diagnostic) || pastEdit(diagnostic.range.start))
            .flatMap(was => redrawnRanges(was, carriedThrough(was), change, before, after))
            .toVector
          val untouchedBefore = cuts.flatMap((block, from, _) => block.slice(0, from))
          val below = cuts.flatMap((block, _, until) => block.slice(until, block.count).map(_.shiftedBy(lineShift)))
          val rest  = blocks.drop(last + 1).map(_.shiftedBy(lineShift))
          val regrouped =
            blocks.take(first) ++ untouchedBefore ++
              LineDiagnostics.blocksOf(kept.sortBy(_.range.start.line), blockLines) ++ below ++ rest
          val span  = kept.foldLeft(maxSpan)((widest, diagnostic) => widest.max(LineDiagnostics.spanOf(diagnostic)))
          val total = regrouped.foldLeft(0)(_ + _.count)
          // Marks below the edit move by the line shift as whole blocks, so no line of theirs is listed; the lines they
          // pass over are named as one range instead (#3182).
          val shiftedFrom = Option.when(lineShift != 0 && (below.nonEmpty || rest.nonEmpty))(
            endLine + 1 + lineShift.min(0)
          )
          LineDiagnostics.Carry(
            new LineDiagnostics(regrouped, blockLines, span, total),
            lines,
            moved,
            window.length,
            retouched,
            shiftedFrom,
            window.exists(touched => !untouched(touched) && verdictDropped(touched, pastEdit, change, before, after))
          )
      case _ => LineDiagnostics.Carry(this, Set.empty, 0)

  /** The cells a frame redraws for `was`, a diagnostic an edit reshaped, cut or removed: where it was, and where it is
    * now -- or, for one that went, where its text went, so its old underline does not linger there (#3312).
    */
  private def redrawnRanges(
    was: Diagnostic,
    now: Option[Diagnostic],
    change: ChangeSet,
    before: Rope,
    after: Rope
  ): Iterator[LspRange] =
    Iterator.single(was.range) ++
      now.map(_.range).orElse(DiagnosticsEditRemap.positionalRange(was, change, before, after)).iterator

  /** Whether `touched`, a diagnostic an edit reached that does not lie wholly past it, was a verdict on a word the edit
    * changed (#3312).
    */
  private def verdictDropped(
    touched: Diagnostic,
    pastEdit: LspPosition => Boolean,
    change: ChangeSet,
    before: Rope,
    after: Rope
  ): Boolean =
    !pastEdit(touched.range.start) && DiagnosticsEditRemap.judgementDropped(touched, change, before, after)

  /** These diagnostics with the ones starting on lines `first` to `last` replaced by `replacement`, all of which start
    * on those lines. Only the blocks holding those lines are cut; `examined` counts the diagnostics that were there.
    */
  def replacingLines(first: Int, last: Int, replacement: List[Diagnostic]): LineDiagnostics.Carry =
    val from     = blockAtOrBefore(first).max(0)
    val until    = blockAtOrBefore(last)
    val reach    = if until < from then Vector.empty else blocks.slice(from, until + 1)
    val cuts     = reach.map(block => (block, block.indexFrom(first), block.indexFrom(last + 1)))
    val examined = cuts.foldLeft(0) { case (sum, (_, start, end)) => sum + end - start }
    val inserted = LineDiagnostics.blocksOf(replacement.toVector.sortBy(_.range.start.line), blockLines)
    val regrouped =
      blocks.take(from) ++ cuts.flatMap((block, start, _) => block.slice(0, start)) ++ inserted ++
        cuts.flatMap((block, _, end) => block.slice(end, block.count)) ++ blocks.drop(until + 1)
    val span     = replacement.foldLeft(maxSpan)((widest, diagnostic) => widest.max(LineDiagnostics.spanOf(diagnostic)))
    val total    = regrouped.foldLeft(0)(_ + _.count)
    val replaced = cuts.iterator.flatMap((block, start, end) => block.between(start, end)).toList
    LineDiagnostics.Carry(
      new LineDiagnostics(regrouped, blockLines, span, total),
      (first to last).toSet,
      replacement.length,
      examined,
      LineDiagnostics.cameOrWent(replaced, replacement)
    )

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
    * (before the edit and after it), how many it moved one by one, and how many it read to decide that -- the ones
    * starting on the lines the edit can reach, whatever else shares their blocks.
    */
  final case class Carry(
      diagnostics: LineDiagnostics,
      lines: Set[Int],
      remapped: Int,
      examined: Int = 0,
      retouched: Vector[LspRange] = Vector.empty,
      shiftedFrom: Option[Int] = None,
      judgementsDropped: Boolean = false
  )

  private val DefaultBlockLines = 64

  /** The ranges of the diagnostics in one of `was` and `now` and not the other, as many times as one holds them more
    * often: what replacing `was` by `now` draws differently.
    */
  private def cameOrWent(was: List[Diagnostic], now: List[Diagnostic]): Vector[LspRange] =
    val (before, after) = (was.groupMapReduce(identity)(_ => 1)(_ + _), now.groupMapReduce(identity)(_ => 1)(_ + _))
    (before.keySet ++ after.keySet).iterator.flatMap { diagnostic =>
      Iterator.fill((before.getOrElse(diagnostic, 0) - after.getOrElse(diagnostic, 0)).abs)(diagnostic.range)
    }.toVector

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

    /** The index of the first diagnostic starting on `line` or later, found without reading the diagnostics. */
    def indexFrom(line: Int): Int =
      @tailrec
      def search(low: Int, high: Int): Int =
        if low >= high then low
        else
          val middle = (low + high) >>> 1
          if stored(middle).range.start.line + shift < line then search(middle + 1, high) else search(low, middle)
      search(0, stored.length)

    /** The diagnostics from `from` until `until`, shifting only those. */
    def between(from: Int, until: Int): Iterator[Diagnostic] =
      val read = stored.iterator.slice(from, until)
      if shift == 0 then read else read.map(shifted(_, shift))

    /** The diagnostics from `from` until `until`, as a block of their own, or none when that is empty. */
    def slice(from: Int, until: Int): Option[Block] =
      Option.when(from < until)(Block(stored(from).range.start.line + shift, shift, stored.slice(from, until)))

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

  private def shifted(diagnostic: Diagnostic, lines: Int): Diagnostic =
    val range = diagnostic.range
    diagnostic.copy(range =
      LspRange(
        LspPosition(range.start.line + lines, range.start.character),
        LspPosition(range.end.line + lines, range.end.character)
      )
    )
