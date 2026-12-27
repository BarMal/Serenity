package com.serenity.ui.renderer

import scala.collection.mutable.ArrayBuilder

import com.serenity.document.KeywordHighlight
import com.serenity.lsp.model.Diagnostic
import com.serenity.rope.Rope
import com.serenity.state.models.{AnnotationLineIndex, DocumentComment}
import com.serenity.ui.layout.TextLayoutSnapshot

/** The buffer lines a buffer's panes show, as sorted runs of consecutive lines, compared by value: a frame that shows
  * the same lines as the one before finds the annotations worked out for them ([[LineAnnotationsKey]]).
  */
final case class VisibleLineRanges(runs: Vector[Range.Inclusive]):

  def contains(line: Int): Boolean = runs.exists(_.contains(line))

object VisibleLineRanges:

  def of(snapshots: Iterable[TextLayoutSnapshot]): VisibleLineRanges =
    val lines = ArrayBuilder.ofInt()
    lines.sizeHint(snapshots.foldLeft(0)(_ + _.visualLines.length))
    snapshots.foreach(_.visualLines.foreach(line => lines.addOne(line.bufferLine)))
    val sorted = lines.result()
    java.util.Arrays.sort(sorted)
    VisibleLineRanges(runsOf(sorted, 0, Vector.empty))

  @annotation.tailrec
  private def runsOf(lines: Array[Int], from: Int, runs: Vector[Range.Inclusive]): Vector[Range.Inclusive] =
    if from >= lines.length then runs
    else
      val until = runEnd(lines, from)
      runsOf(lines, until + 1, runs :+ (lines(from) to lines(until)))

  /** The index of the last line of the run starting at `from`: repeats and the next line on extend it. */
  @annotation.tailrec
  private def runEnd(lines: Array[Int], at: Int): Int =
    if at + 1 < lines.length && lines(at + 1) <= lines(at) + 1 then runEnd(lines, at + 1) else at

/** The annotations a buffer shows on its visible lines. */
final case class LineAnnotations(
    commentsByLine: Map[Int, List[DocumentComment]],
    diagnosticsByLine: Map[Int, List[Diagnostic]],
    keywordsByLine: Map[Int, List[KeywordHighlight]]
)

object LineAnnotations:
  val Empty: LineAnnotations = LineAnnotations(Map.empty, Map.empty, Map.empty)

/** What a buffer's [[LineAnnotations]] are worked out from. The index and the text are compared by identity, since the
  * state replaces them rather than edits them; the text counts only while there are keyword terms to find in it. The
  * shown lines are gathered only once everything else matches: typing into an annotated buffer replaces its index on
  * every keystroke, and gathering them for a key that cannot match was allocation the frame did not need.
  */
final class LineAnnotationsKey(
    val shown: List[TextLayoutSnapshot],
    val index: AnnotationLineIndex,
    val showResolved: Boolean,
    val terms: Set[String],
    val content: Rope
):

  lazy val lines: VisibleLineRanges = VisibleLineRanges.of(shown)

  def sameAs(other: LineAnnotationsKey): Boolean =
    (index eq other.index) && showResolved == other.showResolved && terms == other.terms &&
      (terms.isEmpty || (content eq other.content)) && lines == other.lines
