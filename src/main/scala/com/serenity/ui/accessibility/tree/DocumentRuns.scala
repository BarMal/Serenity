package com.serenity.ui.accessibility.tree

import scala.annotation.tailrec

import com.serenity.rope.{Balance, RopeDiff}
import com.serenity.ui.accessibility.AccessibleValue.DocumentText
import com.serenity.ui.layout.{FrameGeometry, TextGeometry}

/** A document's text as the runs a screen reader reads, for the section of it that is given. */
final private[tree] case class DocumentRuns(
    document: DocumentText,
    section: ReadableSection,
    lines: Vector[LineRuns],
    ids: Vector[TreeNodeId]
):

  /** Where each line starts, from the start of the section; the last entry is where the text ends. */
  private lazy val starts: IArray[Int] =
    val built = new Array[Int](lines.size + 1)
    @tailrec def fill(line: Int): Unit =
      if line < lines.size then
        built(line + 1) = built(line) + lines(line).source.text.length
        fill(line + 1)
    fill(0)
    IArray.unsafeFromArray(built)

  def nodes: Vector[(TreeNodeId, TreeNode)] = lines.flatMap(_.nodes)

  /** How many of the lines end at or before `offset`, counted from the start of the section. */
  private def linesEndingBy(offset: Int): Int =
    @tailrec def between(low: Int, high: Int): Int =
      if low >= high then low
      else
        val middle = (low + high + 1) / 2
        if starts(middle) <= offset then between(middle, high) else between(low, middle - 1)
    between(0, lines.size)

  def selection: Option[TreeSelection] =
    for
      anchor <- stopAt(document.selection.anchor)
      focus  <- stopAt(document.selection.focus)
    yield TreeSelection(anchor, focus)

  /** The stop at a rope offset, or the nearest the section has to one outside it. */
  private def stopAt(offset: Int): Option[TextStop] =
    val within = offset.max(section.from).min(section.until) - section.from
    val index  = linesEndingBy(within).min(lines.size - 1)
    lines.lift(index).flatMap(line => line.stopAt(within - starts(index)))

private[tree] object DocumentRuns:

  /** The runs, the nodes among them that are new or different, and the next unused id. */
  final case class Step(runs: DocumentRuns, changed: Vector[(TreeNodeId, TreeNode)], unused: TreeNodeId)

  /** Lines that read the same as in `previous` keep their runs, so an edit costs new runs only for the lines it
    * touched, and only those are read from the text.
    */
  def next(
    document: DocumentText,
    previous: Option[DocumentRuns],
    frame: FrameGeometry,
    unused: TreeNodeId
  ): Step =
    val section = ReadableSection.around(
      document.content,
      document.selection.focus,
      previous.map(_.section),
      ReadableSection.Limits.Default
    )
    val page = Page(document, section, frame)
    val patched =
      for
        before <- previous
        kept   <- keptBy(page, before)
      yield edited(page, before, kept, unused)
    patched.getOrElse(rebuilt(page, previous, unused))

  /** The document as it is to be read now: its section, and the rows of it that are painted, by line. */
  final private class Page(val document: DocumentText, val section: ReadableSection, frame: FrameGeometry):

    private val (firstLine, firstColumn) = document.content.offsetToLineColumn(section.from)

    private val rows: Map[Int, Vector[PaintedRow]] =
      document.pane.fold(Map.empty)(pane =>
        TextGeometry
          .visibleRows(frame.scene, pane, frame.cellMetrics, frame.measuresText)
          .groupMap(_.bufferLine)(row => PaintedRow(row.startColumn, row.endColumn, row.rect, row.caretXsPx))
      )

    def paintedLines: Iterable[Int] = rows.keys.map(_ - firstLine)

    def lineAt(index: Int, text: String): LineSource =
      val cutColumns = if index == 0 then firstColumn else 0
      val painted = rows
        .getOrElse(firstLine + index, Vector.empty)
        .map(row => row.copy(startColumn = row.startColumn - cutColumns, endColumn = row.endColumn - cutColumns))
      LineSource(text, document.inlineAtomsAsText, painted)

    /** The lines from `from` to `until`, in rope offsets, the first of them the section's `index`th. */
    def linesBetween(from: Int, until: Int, index: Int): Vector[LineSource] =
      val endsDocument = until == section.until && section.until == document.content.weight
      linesOf(document.content.sliceString(from, until), endsDocument).zipWithIndex
        .map((text, line) => lineAt(index + line, text))

  /** The lines of the tree before that an edit left alone: the first `leading`, and those from `from` up to `until`,
    * which now start `movedBy` further on.
    */
  final private case class Kept(leading: Int, from: Int, until: Int, movedBy: Int)

  /** `None` when the section starts elsewhere or an edit was made before it, so that no line is where it was. A line
    * without its break, at the end of the text or cut there, is read again.
    */
  private def keptBy(page: Page, before: DocumentRuns): Option[Kept] =
    given Balance = Balance.default
    val startsWhereItDid = before.lines.nonEmpty && before.section.from == page.section.from &&
      before.document.inlineAtomsAsText == page.document.inlineAtomsAsText
    if startsWhereItDid then
      RopeDiff.changedOffsetRange(before.document.content, page.document.content) match
        case None =>
          val last = before.lines.size - 1
          Some(Kept(leading = last, from = last, until = last, movedBy = 0))
        case Some((start, _)) if start < page.section.from => None
        case Some((start, end))                            => Some(keptAround(page, before, start, end))
    else None

  /** The lines of `before` clear of an edit that put what is from `start` to `end` in the text. */
  private def keptAround(page: Page, before: DocumentRuns, start: Int, end: Int): Kept =
    val broken                     = before.lines.size - 1
    val movedBy                    = page.document.content.weight - before.document.content.weight
    def endingBy(offset: Int): Int = before.linesEndingBy(offset - page.section.from)
    val leading                    = endingBy(start.min(page.section.until)).min(broken)
    val from                       = (endingBy(end - movedBy) + 1).max(leading).min(broken)
    val until                      = endingBy(page.section.until - movedBy).max(from).min(broken)
    Kept(leading, from, until, movedBy)

  private def edited(page: Page, before: DocumentRuns, kept: Kept, unused: TreeNodeId): Step =
    val start         = page.section.from + before.starts(kept.leading)
    val keepsTrailing = kept.until > kept.from
    val resumes =
      if keepsTrailing then page.section.from + before.starts(kept.from) + kept.movedBy else page.section.until
    val head     = page.linesBetween(start, resumes, kept.leading)
    val replaced = before.lines.slice(kept.leading, if keepsTrailing then kept.from else before.lines.size)
    val top      = Renewal(before.lines.take(kept.leading), Vector.empty, unused).withLines(head, replaced)
    val body = if keepsTrailing then top.copy(lines = top.lines ++ before.lines.slice(kept.from, kept.until)) else top
    val tail =
      if !keepsTrailing then Vector.empty
      else
        val ends = page.section.from + before.starts(kept.until) + kept.movedBy
        page.linesBetween(ends, page.section.until, body.lines.size)
    val renewed   = body.withLines(tail, before.lines.drop(kept.until))
    val wasShown  = renewed.lines.indices.filter(renewed.lines(_).source.rows.nonEmpty)
    val repainted = (wasShown ++ page.paintedLines.filter(renewed.lines.indices.contains)).distinct
    renewed.repainted(repainted, page).step(page, Some(before))

  private def rebuilt(page: Page, previous: Option[DocumentRuns], unused: TreeNodeId): Step =
    Renewal(Vector.empty, Vector.empty, unused)
      .withLines(page.linesBetween(page.section.from, page.section.until, 0), previous.fold(Vector.empty)(_.lines))
      .step(page, previous)

  /** The lines of the next tree so far, the nodes among them that are new or different, and the next unused id. */
  final private case class Renewal(
      lines: Vector[LineRuns],
      changed: Vector[(TreeNodeId, TreeNode)],
      unused: TreeNodeId
  ):

    /** Most keys change no line's ids, and then the tree keeps the list of them it had. */
    def step(page: Page, before: Option[DocumentRuns]): Step =
      val ids = before.filter(sharesIds).fold(lines.flatMap(_.ids))(_.ids)
      Step(DocumentRuns(page.document, page.section, lines, ids), changed, unused)

    private def sharesIds(before: DocumentRuns): Boolean =
      lines.size == before.lines.size &&
        lines.lazyZip(before.lines).forall((line, was) => (line eq was) || line.ids == was.ids)

    /** `sources` after the lines so far, taking over the runs of `replaced`. */
    def withLines(sources: Vector[LineSource], replaced: Vector[LineRuns]): Renewal =
      sources.zip(counterparts(replaced, sources)).foldLeft(this) {
        case (renewal, (source, counterpart)) =>
          val (line, renewed, free) = renewal.renewedLine(source, counterpart)
          Renewal(renewal.lines :+ line, renewal.changed ++ renewed, free)
      }

    /** The lines at `indices` with the rows they are painted on now. */
    def repainted(indices: Seq[Int], page: Page): Renewal =
      indices.foldLeft(this) { (renewal, index) =>
        val held                  = renewal.lines(index)
        val (line, renewed, free) = renewal.renewedLine(page.lineAt(index, held.source.text), Some(held))
        if line eq held then renewal
        else Renewal(renewal.lines.updated(index, line), renewal.changed ++ renewed, free)
      }

    private def renewedLine(
      source: LineSource,
      counterpart: Option[LineRuns]
    ): (LineRuns, Vector[(TreeNodeId, TreeNode)], TreeNodeId) =
      counterpart match
        case Some(line) if line.source == source => (line, Vector.empty, unused)
        case _ =>
          val runs  = LineRuns.cut(source)
          val held  = counterpart.fold(Vector.empty[(TreeNodeId, TreeNode)])(_.nodes)
          val kept  = held.map(_._1).take(runs.size)
          val fresh = Vector.iterate(unused, runs.size - kept.size)(_.next)
          val line  = LineRuns.of(source, kept ++ fresh, runs)
          (line, line.nodes.filterNot(held.contains), fresh.lastOption.fold(unused)(_.next))

  /** For each line, the one of `before` whose runs it takes over: lines that read the same are matched from both ends.
    */
  private def counterparts(before: Vector[LineRuns], lines: Vector[LineSource]): Vector[Option[LineRuns]] =
    val shorter                                        = before.size.min(lines.size)
    def same(old: LineRuns, line: LineSource): Boolean = old.source.text == line.text
    val leading                                        = before.lazyZip(lines).iterator.takeWhile(same(_, _)).size
    val trailing = before.reverseIterator.zip(lines.reverseIterator).take(shorter - leading).takeWhile(same(_, _)).size
    val edited   = before.slice(leading, before.size - trailing)
    lines.indices.toVector.map { index =>
      if index < leading then before.lift(index)
      else if index >= lines.size - trailing then before.lift(before.size - (lines.size - index))
      else edited.lift(index - leading)
    }

  /** Each line with its break. The empty line after a final break is one the caret can be on, if the text ends there.
    */
  private def linesOf(text: String, endsDocument: Boolean): Vector[String] =
    val broken = Vector.unfold(0)(from =>
      Option(text.indexOf('\n', from)).filter(_ >= 0).map(break => (text.substring(from, break + 1), break + 1))
    )
    val rest = text.substring(text.lastIndexOf('\n') + 1)
    if rest.nonEmpty || endsDocument then broken :+ rest else broken
