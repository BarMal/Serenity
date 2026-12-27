package com.serenity.state.models

import scala.annotation.tailrec

import com.serenity.lsp.model.Diagnostic

/** Scene-owned interval node for bounded comment overlap queries. */
final private case class CommentIntervalNode(
    comment: DocumentComment,
    maxEnd: Int,
    left: Option[CommentIntervalNode],
    right: Option[CommentIntervalNode]
)

/** The comments of an index as an interval tree, built when first asked for and shared by every index that carries the
  * same comments.
  */
final private[models] class CommentTree(comments: Vector[DocumentComment]):

  lazy val root: Option[CommentIntervalNode] =
    def build(sorted: Vector[DocumentComment]): Option[CommentIntervalNode] =
      if sorted.isEmpty then None
      else
        val middle  = sorted.length / 2
        val comment = sorted(middle)
        val left    = build(sorted.take(middle))
        val right   = build(sorted.drop(middle + 1))
        // comment.end.line is always present, so folding from it as the seed always yields the true max.
        val maxEnd = (left.toList.map(_.maxEnd) ::: right.toList.map(_.maxEnd)).foldLeft(comment.end.line)(_ max _)
        Some(CommentIntervalNode(comment, maxEnd, left, right))
    build(comments.sortBy(_.start.line))

private[models] object CommentTree:
  def apply(comments: Vector[DocumentComment]): CommentTree = new CommentTree(comments)

/** Scene-owned annotation lookup keyed by buffer line. */
final case class AnnotationLineIndex(
    comments: Vector[DocumentComment],
    lineDiagnostics: LineDiagnostics
)(private[models] val tree: CommentTree):

  def diagnostics: List[Diagnostic] = lineDiagnostics.all

  /** Each line's diagnostics, every line of the document: for a caller that wants them all. */
  def diagnosticsByLine: Map[Int, List[Diagnostic]] = AnnotationLineIndex.diagnosticsBySpannedLine(diagnostics)

  /** The diagnostics on each of `lines` that has any. */
  def diagnosticsOnLines(lines: Set[Int]): Map[Int, List[Diagnostic]] =
    lines.iterator.flatMap(line => Some(lineDiagnostics.onLine(line)).filter(_.nonEmpty).map(line -> _)).toMap

  /** This index for `nextComments` and `nextDiagnostics`, which are kept by line already: an edit that moved them
    * leaves nothing to regroup.
    */
  def carriedTo(nextComments: List[DocumentComment], nextDiagnostics: LineDiagnostics): AnnotationLineIndex =
    val nextCommentVector = nextComments.toVector
    val sameComments      = nextCommentVector == comments
    AnnotationLineIndex(if sameComments then comments else nextCommentVector, nextDiagnostics)(
      if sameComments then tree else CommentTree(nextCommentVector)
    )

  def commentsByLine(visibleLines: Set[Int]): Map[Int, List[DocumentComment]] =
    if visibleLines.isEmpty then Map.empty
    else
      // visibleLines is non-empty here (guarded by the isEmpty check above).
      val start = visibleLines.foldLeft(Int.MaxValue)(_ min _)
      val end   = visibleLines.foldLeft(Int.MinValue)(_ max _)
      def overlapping(node: Option[CommentIntervalNode]): List[DocumentComment] =
        node match
          case None => Nil
          case Some(current) =>
            val fromLeft = if current.left.exists(_.maxEnd >= start) then overlapping(current.left) else Nil
            val here =
              if current.comment.start.line <= end && current.comment.end.line >= start then List(current.comment)
              else Nil
            val fromRight = if current.comment.start.line <= end then overlapping(current.right) else Nil
            fromLeft ::: here ::: fromRight
      overlapping(tree.root).foldLeft(Map.empty[Int, List[DocumentComment]]) { (byLine, comment) =>
        (comment.start.line.max(start) to comment.end.line.min(end)).iterator
          .filter(visibleLines.contains)
          .foldLeft(byLine)((updated, line) => updated.updated(line, comment :: updated.getOrElse(line, Nil)))
      }

object AnnotationLineIndex:

  def from(comments: List[DocumentComment], diagnostics: LineDiagnostics): AnnotationLineIndex =
    val commentVector = comments.toVector
    AnnotationLineIndex(commentVector, diagnostics)(CommentTree(commentVector))

  /** The lines that carry other diagnostics in `after` than in `before`, or the same ones in another order. An edit's
    * own `move` is taken at its word, and may name a line more.
    */
  def changedLines(
    before: LineDiagnostics,
    after: LineDiagnostics,
    move: Option[DiagnosticsMove] = None
  ): Set[Int] =
    if before eq after then Set.empty
    else
      move
        .filter(known => (known.before eq before) && (known.after eq after))
        .fold(differingLines(before.all, after.all))(_.lines)

  /** The diagnostics in one of `before` and `after` and not the other, as many times as one holds them more often: what
    * a publish drew differently. Most of a check's findings are the ones it found last time, so only those between the
    * shared start and the shared end are counted.
    */
  def changedDiagnostics(before: LineDiagnostics, after: LineDiagnostics): List[Diagnostic] =
    if before eq after then Nil
    else
      val (earlier, later) = differingMiddle(before.all, after.all)
      counted(earlier, later)

  /** As [[changedDiagnostics]] while they differ on no more than `limit` lines, and past that those lines, as
    * [[changedLines]] finds them. The lines are grouped first, which is cheaper than counting every diagnostic: a
    * diagnostic that came or went changes every line it covers, so only those on the lines that differ are counted.
    */
  def changedDiagnosticsOrLines(
    before: LineDiagnostics,
    after: LineDiagnostics,
    limit: Int
  ): Either[Set[Int], List[Diagnostic]] =
    if before eq after then Right(Nil)
    else
      val (earlier, later) = differingMiddle(before.all, after.all)
      val lines            = linesDiffering(earlier, later)
      if lines.sizeIs > limit then Left(lines)
      else
        def onThem(diagnostic: Diagnostic): Boolean = spannedLines(diagnostic).exists(lines.contains)
        Right(counted(earlier.filter(onThem), later.filter(onThem)))

  private def counted(earlier: List[Diagnostic], later: List[Diagnostic]): List[Diagnostic] =
    def counts(diagnostics: List[Diagnostic]): Map[Diagnostic, Int] =
      diagnostics.groupMapReduce(identity)(_ => 1)(_ + _)
    val (wasCount, nowCount) = (counts(earlier), counts(later))
    (wasCount.keySet ++ nowCount.keySet).iterator.flatMap { diagnostic =>
      val difference = wasCount.getOrElse(diagnostic, 0) - nowCount.getOrElse(diagnostic, 0)
      Iterator.fill(difference.abs)(diagnostic)
    }.toList

  /** Most of a check's findings are the ones it found last time, so only those between the shared start and the shared
    * end are grouped.
    */
  private def differingLines(before: List[Diagnostic], after: List[Diagnostic]): Set[Int] =
    val (earlier, later) = differingMiddle(before, after)
    linesDiffering(earlier, later)

  private def linesDiffering(earlier: List[Diagnostic], later: List[Diagnostic]): Set[Int] =
    val (was, now) = (diagnosticsBySpannedLine(earlier), diagnosticsBySpannedLine(later))
    (was.keySet ++ now.keySet).filter(line => was.get(line) != now.get(line))

  /** `before` and `after` without the diagnostics they share at their start and at their end. */
  private def differingMiddle(
    before: List[Diagnostic],
    after: List[Diagnostic]
  ): (List[Diagnostic], List[Diagnostic]) =
    val (was, now) = pastSharedStart(before, after)
    val sharedEnd =
      if was.isEmpty || now.isEmpty then 0
      else was.reverseIterator.zip(now.reverseIterator).takeWhile(_ == _).size
    (was.dropRight(sharedEnd), now.dropRight(sharedEnd))

  @tailrec
  private def pastSharedStart(
    before: List[Diagnostic],
    after: List[Diagnostic]
  ): (List[Diagnostic], List[Diagnostic]) =
    if before eq after then (Nil, Nil)
    else
      (before, after) match
        case (was :: earlier, now :: later) if was == now => pastSharedStart(earlier, later)
        case _                                            => (before, after)

  /** Each diagnostic under every line its range covers. A range that ends at the very start of a line does not cover
    * that line, as in the LSP where an end position is exclusive.
    */
  def diagnosticsBySpannedLine(diagnostics: List[Diagnostic]): Map[Int, List[Diagnostic]] =
    diagnostics
      .flatMap(diagnostic => spannedLines(diagnostic).map(_ -> diagnostic))
      .groupMap(_._1)(_._2)

  private[models] def spannedLines(diagnostic: Diagnostic): Range =
    diagnostic.range.start.line to lastSpannedLine(diagnostic)

  private[models] def lastSpannedLine(diagnostic: Diagnostic): Int =
    val range = diagnostic.range
    val last =
      if range.end.character == 0 && range.end.line > range.start.line then range.end.line - 1 else range.end.line
    last.max(range.start.line)
