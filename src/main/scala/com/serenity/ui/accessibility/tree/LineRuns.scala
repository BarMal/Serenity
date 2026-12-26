package com.serenity.ui.accessibility.tree

import java.nio.charset.StandardCharsets

import scala.annotation.tailrec

import com.serenity.richtext.InlineAtom
import com.serenity.text.TextEditing
import com.serenity.ui.layout.PixelRect

/** One painted row of a line, in the line's own columns: `caretXsPx` holds a caret stop for each column from
  * `startColumn` to `endColumn`.
  */
final private[tree] case class PaintedRow(startColumn: Int, endColumn: Int, rect: PixelRect, caretXsPx: Vector[Int]):

  def xAt(column: Int): Int =
    caretXsPx.lift((column - startColumn).max(0).min(caretXsPx.size - 1)).getOrElse(rect.xPx)

  /** A row of right-to-left text has caret stops that run backwards, which spans measured from the left can't say. */
  def runsLeftToRight: Boolean = caretXsPx.lazyZip(caretXsPx.drop(1)).forall(_ <= _)

/** What a line's runs are made from. `text` is as the rope holds it, line break included. */
final private[tree] case class LineSource(text: String, atomsAsText: Boolean, rows: Vector[PaintedRow])

/** A line as text runs. A run is on one painted row, or on the line where it isn't painted, and is chained to its
  * neighbours when they share that row or line.
  */
final private[tree] case class LineRuns(
    source: LineSource,
    runs: Vector[LineRuns.Run],
    nodes: Vector[(TreeNodeId, TreeNode)]
):

  val ids: Vector[TreeNodeId] = nodes.map(_._1)

  /** The stop before the character at `column`, or the next one when that column holds a placeholder nobody reads. */
  def stopAt(column: Int): Option[TextStop] =
    val found = runs.lazyZip(ids).collectFirst {
      case (run, id) if run.characters.exists(_.until > column) =>
        TextStop(id, run.characters.indexWhere(_.until > column))
    }
    found.orElse(runs.lastOption.zip(ids.lastOption).map((run, id) => TextStop(id, run.characters.size)))

private[tree] object LineRuns:

  /** The most characters whose every index fits the one byte AccessKit stores a word start in. */
  val MaxCharacters: Int = 256

  /** The longest character, in bytes, whose length fits one byte. */
  val MaxCharacterBytes: Int = 255

  /** What the reader steps over as one: the columns it stands for, and its text there. */
  final case class Character(from: Int, until: Int, text: String):
    val bytes: Int        = utf8Length(text)
    def endsLine: Boolean = text.endsWith("\n")

  final case class Run(characters: Vector[Character], row: Option[PaintedRow], followsOn: Boolean)

  def of(source: LineSource, ids: Vector[TreeNodeId], runs: Vector[Run]): LineRuns =
    val words = wordStartsIn(source.text)
    val nodes = runs.zip(ids).zipWithIndex.map {
      case ((run, id), index) =>
        val previous = Option.when(run.followsOn)(ids.lift(index - 1)).flatten
        val next     = Option.when(runs.lift(index + 1).exists(_.followsOn))(ids.lift(index + 1)).flatten
        id -> nodeFor(run, words, previous, next)
    }
    LineRuns(source, runs, nodes)

  /** `source` cut where a painted row starts, after a line break inside the line, and every `MaxCharacters`. A line
    * with nothing in it is still one run, as the caret needs somewhere to be.
    */
  def cut(source: LineSource): Vector[Run] =
    val length = source.text.stripSuffix("\n").length
    val rows   = source.rows.filter(row => row.startColumn >= 0 && row.endColumn <= length)
    val starts = rows.flatMap(row => List(row.startColumn, row.endColumn)).filter(c => c > 0 && c < length).toSet
    val stretches = cutBefore(charactersIn(source)) { (before, character) =>
      before.endsLine || (before.until to character.from).exists(starts)
    }
    val runs = stretches.flatMap { stretch =>
      val row = stretch.headOption.flatMap(first => rows.find(holds(_, first.from, length)))
      stretch.grouped(MaxCharacters).zipWithIndex.map((characters, index) => Run(characters, row, index > 0))
    }
    if runs.nonEmpty then runs else Vector(Run(Vector.empty, rows.headOption, followsOn = false))

  private def holds(row: PaintedRow, column: Int, length: Int): Boolean =
    column >= row.startColumn && (column < row.endColumn || (column == row.endColumn && column >= length))

  private def cutBefore(characters: Vector[Character])(
    cutsBetween: (Character, Character) => Boolean
  ): Vector[Vector[Character]] =
    val cuts = characters.indices.drop(1).filter(index => cutsBetween(characters(index - 1), characters(index)))
    if characters.isEmpty then Vector.empty
    else (0 +: cuts).zip(cuts :+ characters.size).map((from, until) => characters.slice(from, until)).toVector

  private def charactersIn(source: LineSource): Vector[Character] =
    val text = source.text
    boundaries(text)(TextEditing.nextGraphemeBoundary(text, _)).flatMap { (from, until) =>
      text.substring(from, until) match
        case placeholder if source.atomsAsText && placeholder.forall(InlineAtom.isExportedAsNothing) => Vector.empty
        case cluster if source.atomsAsText =>
          Vector(Character(from, until, InlineAtom.asPlainText(cluster)))
        case cluster if cluster.length * 3 > MaxCharacterBytes => pieces(cluster, from)
        case cluster                                           => Vector(Character(from, until, cluster))
    }

  /** A cluster too long to be one character, in stretches of whole code points that each fit. */
  private def pieces(cluster: String, column: Int): Vector[Character] =
    val fitting = MaxCharacterBytes / 4
    boundaries(cluster) { from =>
      cluster.offsetByCodePoints(from, fitting.min(cluster.codePointCount(from, cluster.length)))
    }.map((from, until) => Character(column + from, column + until, cluster.substring(from, until)))

  private def boundaries(text: String)(next: Int => Int): Vector[(Int, Int)] =
    Vector.unfold(0)(from =>
      Option.when(from < text.length) {
        val until = next(from)
        ((from, until), until)
      }
    )

  /** The columns the editor's word motion stops at, a line's leading spaces being a word of their own. */
  private def wordStartsIn(text: String): Vector[Int] =
    val line = text.stripSuffix("\n")
    @tailrec def go(from: Int, found: Vector[Int]): Vector[Int] =
      if from >= line.length then found else go(TextEditing.nextWordBoundary(line, from), found :+ from)
    val firstWord = line.indexWhere(!_.isWhitespace)
    if line.isEmpty then Vector.empty else if firstWord > 0 then go(firstWord, Vector(0)) else go(0, Vector.empty)

  private def nodeFor(
    run: Run,
    wordColumns: Vector[Int],
    previous: Option[TreeNodeId],
    next: Option[TreeNodeId]
  ): TreeNode =
    val from  = run.characters.headOption.fold(0)(_.from)
    val until = run.characters.lastOption.fold(0)(_.until)
    val words = wordColumns.filter(column => column >= from && column < until)
    TreeNode(
      TreeRole.TextRun,
      bounds = run.row.map(boundsOn(_, run, from, until)),
      run = Some(
        TextRun(
          run.characters.map(_.text).mkString,
          run.characters.map(_.bytes),
          words.map(column => run.characters.indexWhere(_.until > column)).distinct,
          run.row.filter(_.runsLeftToRight).map(spansOn(_, run, from)),
          previous,
          next
        )
      )
    )

  private def boundsOn(row: PaintedRow, run: Run, from: Int, until: Int): PixelRect =
    val wholeRow = from == row.startColumn && until >= row.endColumn
    if run.characters.isEmpty || wholeRow || !row.runsLeftToRight then row.rect
    else row.rect.copy(xPx = row.xAt(from), widthPx = row.xAt(until) - row.xAt(from))

  private def spansOn(row: PaintedRow, run: Run, from: Int): CharacterSpans =
    val leftPx = row.xAt(from)
    CharacterSpans(
      run.characters.map(character => row.xAt(character.from) - leftPx),
      run.characters.map(character => row.xAt(character.until) - row.xAt(character.from))
    )

  private def utf8Length(text: String): Int =
    if text.length == 1 && text.charAt(0) < 0x80 then 1 else text.getBytes(StandardCharsets.UTF_8).length
