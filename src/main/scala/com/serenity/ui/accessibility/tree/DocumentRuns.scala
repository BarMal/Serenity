package com.serenity.ui.accessibility.tree

import com.serenity.ui.accessibility.AccessibleValue
import com.serenity.ui.accessibility.AccessibleValue.DocumentText
import com.serenity.ui.layout.{FrameGeometry, TextGeometry}

/** A document's text as the runs a screen reader reads, for the section of it that is given. */
final private[tree] case class DocumentRuns(document: DocumentText, section: ReadableSection, lines: Vector[LineRuns]):

  def nodes: Vector[(TreeNodeId, TreeNode)] = lines.flatMap(_.nodes)

  def selection: Option[TreeSelection] =
    for
      anchor <- stopAt(document.selection.anchor)
      focus  <- stopAt(document.selection.focus)
    yield TreeSelection(anchor, focus)

  /** The stop at a rope offset, or the nearest the section has to one outside it. */
  private def stopAt(offset: Int): Option[TextStop] =
    val within = offset.max(section.from).min(section.until) - section.from
    val starts = lines.scanLeft(0)((start, line) => start + line.source.text.length)
    lines
      .zip(starts)
      .takeWhile((_, start) => start <= within)
      .lastOption
      .flatMap((line, start) => line.stopAt(within - start))

private[tree] object DocumentRuns:

  /** The runs, the nodes among them that are new or different, and the next unused id. */
  final case class Step(runs: DocumentRuns, changed: Vector[(TreeNodeId, TreeNode)], unused: TreeNodeId)

  /** Lines that read the same as in `previous` keep their runs, matched from both ends of the text, so an edit costs
    * new runs only for the lines it touched.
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
    val sources = sourcesOf(document, section, frame)
    val before  = previous.fold(Vector.empty[LineRuns])(_.lines)
    val start   = (Vector.empty[LineRuns], Vector.empty[(TreeNodeId, TreeNode)], unused)
    val (lines, changed, free) = sources.zip(counterparts(before, sources)).foldLeft(start) {
      case ((built, changed, unused), (source, Some(line))) if line.source == source => (built :+ line, changed, unused)
      case ((built, changed, unused), (source, counterpart)) =>
        val runs  = LineRuns.cut(source)
        val held  = counterpart.fold(Vector.empty[(TreeNodeId, TreeNode)])(_.nodes)
        val kept  = held.map(_._1).take(runs.size)
        val fresh = Vector.iterate(unused, runs.size - kept.size)(_.next)
        val line  = LineRuns.of(source, kept ++ fresh, runs)
        (built :+ line, changed ++ line.nodes.filterNot(held.contains), fresh.lastOption.fold(unused)(_.next))
    }
    Step(DocumentRuns(document, section, lines), changed, free)

  /** For each line, the one of `before` whose runs it takes over. */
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

  private def sourcesOf(document: DocumentText, section: ReadableSection, frame: FrameGeometry): Vector[LineSource] =
    val (firstLine, firstColumn) = document.content.offsetToLineColumn(section.from)
    val rows                     = paintedRows(document, frame)
    val text                     = document.content.slice(section.from, section.until).collect()
    linesOf(text, endsDocument = section.until == document.content.weight).zipWithIndex.map { (line, index) =>
      val cutColumns = if index == 0 then firstColumn else 0
      val painted = rows
        .getOrElse(firstLine + index, Vector.empty)
        .map(row => row.copy(startColumn = row.startColumn - cutColumns, endColumn = row.endColumn - cutColumns))
      LineSource(line, document.inlineAtomsAsText, painted)
    }

  /** Each line with its break. The empty line after a final break is one the caret can be on, if the text ends there.
    */
  private def linesOf(text: String, endsDocument: Boolean): Vector[String] =
    val broken = Vector.unfold(0)(from =>
      Option(text.indexOf('\n', from)).filter(_ >= 0).map(break => (text.substring(from, break + 1), break + 1))
    )
    val rest = text.substring(text.lastIndexOf('\n') + 1)
    if rest.nonEmpty || endsDocument then broken :+ rest else broken

  private def paintedRows(document: AccessibleValue.DocumentText, frame: FrameGeometry): Map[Int, Vector[PaintedRow]] =
    document.pane.fold(Map.empty)(pane =>
      TextGeometry
        .visibleRows(frame.scene, pane, frame.cellMetrics, frame.measuresText)
        .groupMap(_.bufferLine)(row => PaintedRow(row.startColumn, row.endColumn, row.rect, row.caretXsPx))
    )
