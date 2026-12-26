package com.serenity.ui.accessibility.tree

import com.serenity.rope.{Rope, graphemeBoundaryAfterOrAt, graphemeBoundaryBeforeOrAt}

/** The stretch of a document's text, in rope offsets, that a screen reader is given. */
final case class ReadableSection(from: Int, until: Int)

object ReadableSection:

  final case class Limits(characters: Int, lines: Int):
    /** How near its edge the caret may come before the section moves, and how much of a line is given up to end it on a
      * whole one.
      */
    private[tree] def marginCharacters: Int = characters / 8
    private[tree] def marginLines: Int      = lines / 8

  object Limits:

    /** On each edit AccessKit's Linux adapter compares the whole text before with the whole text after, which takes
      * about 1 ms at this size and grows with it (#2380).
      */
    val Default: Limits = Limits(characters = 200000, lines = 4000)

  /** All of `content` when it is within the limits, else a section around `caret`: `previous`'s while the caret is well
    * inside it, so that moving about does not replace the text being read.
    */
  def around(content: Rope, caret: Int, previous: Option[ReadableSection], limits: Limits): ReadableSection =
    if content.weight <= limits.characters && content.lineCount <= limits.lines then ReadableSection(0, content.weight)
    else
      previous
        .filter(_.from <= caret)
        .map(section => startingAt(content, section.from, limits))
        .filter(holdsComfortably(content, _, caret, limits))
        .getOrElse(centredOn(content, caret, limits))

  private def centredOn(content: Rope, caret: Int, limits: Limits): ReadableSection =
    val byCharacters = caret - limits.characters / 2
    val byLines      = content.lineColumnToOffset(lineOf(content, caret) - limits.lines / 2, 0)
    startingAt(content, byCharacters.max(byLines).max(0), limits)

  private def startingAt(content: Rope, offset: Int, limits: Limits): ReadableSection =
    val from         = wholeLineFrom(content, offset, limits)
    val byCharacters = from + limits.characters
    val endLine      = lineOf(content, from) + limits.lines
    val byLines      = if endLine < content.lineCount then content.lineColumnToOffset(endLine, 0) else content.weight
    ReadableSection(from, wholeLineUntil(content, byCharacters.min(byLines).min(content.weight), limits))

  private def wholeLineFrom(content: Rope, offset: Int, limits: Limits): Int =
    if startsLine(content, offset) then offset
    else
      val nextLine = lineOf(content, offset) + 1
      Option
        .when(nextLine < content.lineCount)(content.lineColumnToOffset(nextLine, 0))
        .filter(_ - offset <= limits.marginCharacters)
        .getOrElse(content.graphemeBoundaryAfterOrAt(offset))

  private def wholeLineUntil(content: Rope, offset: Int, limits: Limits): Int =
    if offset >= content.weight || startsLine(content, offset) then offset
    else
      val lineStart = content.lineColumnToOffset(lineOf(content, offset), 0)
      if offset - lineStart <= limits.marginCharacters then lineStart
      else content.graphemeBoundaryBeforeOrAt(offset)

  private def holdsComfortably(content: Rope, section: ReadableSection, caret: Int, limits: Limits): Boolean =
    val caretLine = lineOf(content, caret)
    def farEnough(from: Int, fromLine: Int, until: Int, untilLine: Int): Boolean =
      until - from >= limits.marginCharacters || untilLine - fromLine >= limits.marginLines
    val clearOfStart = section.from == 0 || farEnough(section.from, lineOf(content, section.from), caret, caretLine)
    val clearOfEnd = section.until == content.weight ||
      farEnough(caret, caretLine, section.until, lineOf(content, section.until))
    section.from <= caret && caret <= section.until && clearOfStart && clearOfEnd

  private def startsLine(content: Rope, offset: Int): Boolean =
    offset == 0 || content.index(offset - 1).contains('\n')

  private def lineOf(content: Rope, offset: Int): Int = content.offsetToLineColumn(offset)._1
