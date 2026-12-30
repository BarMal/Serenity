package com.serenity.text

import scala.annotation.tailrec

import com.serenity.text.TextEditing.{CharacterClass, CharacterSource}

/** Word motion for prose (#3225), where a word is what lies between spaces: `don't`, `rock'n'roll`, `well-known`,
  * `e.g.` and `3.14` are one word each, punctuation travels with the word it touches, and dashes (`—`, `–`, a typed
  * `--`, a closed `…`) separate words without being stops themselves.
  *
  * A line end is a boundary: motion pauses once at the end of a line's last word before going on to the next line with
  * words on it, and a word delete never takes a line break together with a word.
  *
  * Inside a word, a spaceless script still breaks at its dictionary words and each emoji is still a stop, as in code.
  */
object ProseWordMotion:

  /** The start of the next word on the line, else the end of the line's last word, else the first word of the next line
    * with any.
    */
  def next(source: CharacterSource, cursor: Int): Int =
    val at    = clamp(source, cursor)
    val words = wordsOfLine(source, at)
    words.find(_.start > at).map(_.start).getOrElse {
      words.lastOption.map(_.end).filter(_ > at).getOrElse(firstWordStartAfterLine(source, at))
    }

  /** The start of the word the cursor is in or after, else the end of the last word of the previous line with any. */
  def previous(source: CharacterSource, cursor: Int): Int =
    val at = clamp(source, cursor)
    wordsOfLine(source, at).filter(_.start < at).lastOption.map(_.start).getOrElse(lastWordEndBeforeLine(source, at))

  /** Where Ctrl+Backspace starts deleting: only the spaces and line breaks back to the previous text when there is a
    * line break among them, else back to the start of the previous word on this line.
    */
  def deleteBackwardFrom(source: CharacterSource, caret: Int): Int =
    val at        = clamp(source, caret)
    val textEnd   = scanBackwardWhitespace(source, at)
    val lineStart = lineBounds(source, at)._1
    if containsLineBreak(source, textEnd, at) then textEnd else math.max(previous(source, at), lineStart)

  /** Where Ctrl+Delete stops deleting: only the spaces and line breaks up to the next text when there is a line break
    * among them, else up to the start of the next word on this line, or the end of its last.
    */
  def deleteForwardTo(source: CharacterSource, caret: Int): Int =
    val at        = clamp(source, caret)
    val textStart = scanForwardWhitespace(source, at)
    val lineEnd   = lineBounds(source, at)._2
    if containsLineBreak(source, at, textStart) then textStart else math.min(next(source, at), lineEnd)

  /** The word at `offset`, or the one just before it, without its leading and trailing punctuation: what a double-click
    * or Ctrl+D takes. A word that is nothing but punctuation, or a dash, is taken whole.
    */
  def bareWordAt(source: CharacterSource, offset: Int): Option[(Int, Int)] =
    val at = clamp(source, offset)
    val probe =
      if at < source.length && !isWhitespace(source, at) then Some(at)
      else if at > 0 && !isWhitespace(source, at - 1) then Some(at - 1)
      else None
    probe.flatMap { index =>
      piecesOfLine(source, index).find(piece => piece.start <= index && index < piece.end).map {
        case Piece(start, end, true)  => (start, end)
        case Piece(start, end, false) => trimmedPunctuation(source, start, end)
      }
    }

  final private case class Piece(start: Int, end: Int, separator: Boolean)

  private def clamp(source: CharacterSource, offset: Int): Int = math.max(0, math.min(offset, source.length))

  private def isWhitespace(source: CharacterSource, index: Int): Boolean =
    Character.isWhitespace(TextEditing.codePointAt(source, index))

  private def isLineBreak(char: Char): Boolean = char == '\n'

  private def containsLineBreak(source: CharacterSource, from: Int, until: Int): Boolean =
    (from until until).exists(index => isLineBreak(source.charAt(index)))

  @tailrec
  private def scanBackwardWhitespace(source: CharacterSource, index: Int): Int =
    if index > 0 && Character.isWhitespace(source.charAt(index - 1)) then scanBackwardWhitespace(source, index - 1)
    else index

  @tailrec
  private def scanForwardWhitespace(source: CharacterSource, index: Int): Int =
    if index < source.length && Character.isWhitespace(source.charAt(index)) then
      scanForwardWhitespace(source, index + 1)
    else index

  /** The line holding `offset`: from just after the previous line break to the next one (or the text's end). An offset
    * on a line break belongs to the line that break ends.
    */
  private def lineBounds(source: CharacterSource, offset: Int): (Int, Int) =
    @tailrec
    def startFrom(index: Int): Int =
      if index > 0 && !isLineBreak(source.charAt(index - 1)) then startFrom(index - 1) else index
    @tailrec
    def endFrom(index: Int): Int =
      if index < source.length && !isLineBreak(source.charAt(index)) then endFrom(index + 1) else index
    (startFrom(offset), endFrom(offset))

  private def wordsOfLine(source: CharacterSource, offset: Int): Vector[Piece] =
    piecesOfLine(source, offset).filterNot(_.separator)

  @tailrec
  private def firstWordStartAfterLine(source: CharacterSource, offset: Int): Int =
    val lineEnd = lineBounds(source, offset)._2
    if lineEnd >= source.length then source.length
    else
      wordsOfLine(source, lineEnd + 1).headOption match
        case Some(word) => word.start
        case None       => firstWordStartAfterLine(source, lineEnd + 1)

  @tailrec
  private def lastWordEndBeforeLine(source: CharacterSource, offset: Int): Int =
    val lineStart = lineBounds(source, offset)._1
    if lineStart <= 0 then 0
    else
      wordsOfLine(source, lineStart - 1).lastOption match
        case Some(word) => word.end
        case None       => lastWordEndBeforeLine(source, lineStart - 1)

  /** The words and dashes of the line holding `offset`, in order; spaces are in neither. */
  private def piecesOfLine(source: CharacterSource, offset: Int): Vector[Piece] =
    val (lineStart, lineEnd) = lineBounds(source, offset)
    @tailrec
    def loop(index: Int, acc: Vector[Piece]): Vector[Piece] =
      if index >= lineEnd then acc
      else if isWhitespace(source, index) then loop(index + 1, acc)
      else
        separatorLength(source, index, lineStart, lineEnd) match
          case Some(length) => loop(index + length, acc :+ Piece(index, index + length, separator = true))
          case None =>
            val runEnd = wordRunEnd(source, index, lineStart, lineEnd)
            loop(runEnd, acc ++ splitRun(source, index, runEnd))
    loop(lineStart, Vector.empty)

  @tailrec
  private def wordRunEnd(source: CharacterSource, index: Int, lineStart: Int, lineEnd: Int): Int =
    if index < lineEnd && !isWhitespace(source, index) && separatorLength(source, index, lineStart, lineEnd).isEmpty
    then wordRunEnd(source, index + Character.charCount(TextEditing.codePointAt(source, index)), lineStart, lineEnd)
    else index

  private val Dashes: Set[Char] = Set('\u2012', '\u2013', '\u2014', '\u2015', '\u2E3A', '\u2E3B')

  private val Ellipsis = '\u2026'

  /** A dash separates words wherever it stands. Two or more hyphens are a typed dash; one is a compound's hyphen. An
    * ellipsis separates only when closed between two words (`wait…what`); one at a word's end stays with it.
    */
  private def separatorLength(source: CharacterSource, index: Int, lineStart: Int, lineEnd: Int): Option[Int] =
    val char = source.charAt(index)
    def runOf(of: Char): Int =
      Iterator.iterate(index)(_ + 1).takeWhile(i => i < lineEnd && source.charAt(i) == of).size
    def closedBetweenWords(length: Int): Boolean =
      index > lineStart && !isWhitespace(source, index - 1) && index + length < lineEnd &&
        !isWhitespace(source, index + length)
    if Dashes.contains(char) then Some(1)
    else if char == '-' then Some(runOf('-')).filter(_ >= 2)
    else if char == Ellipsis then Option.when(closedBetweenWords(1))(1)
    else if char == '.' then Some(runOf('.')).filter(length => length >= 3 && closedBetweenWords(length))
    else None

  /** A run of word characters, split where a spaceless script has a dictionary-word boundary and around each emoji. */
  private def splitRun(source: CharacterSource, start: Int, end: Int): Vector[Piece] =
    val breaks = wordBreaks(source, start, end)
    (start +: breaks).zip(breaks :+ end).map((from, until) => Piece(from, until, separator = false))

  private def wordBreaks(source: CharacterSource, start: Int, end: Int): Vector[Int] =
    @tailrec
    def clusters(at: Int, acc: Vector[Int]): Vector[Int] =
      if at >= end then acc
      else clusters(TextEditing.nextGraphemeBoundary(source, at), acc :+ at)
    val starts = clusters(start, Vector.empty)
    starts.zip(starts.drop(1)).collect {
      case (before, after) if breaksBetween(source, before, after) => after
    }

  private def breaksBetween(source: CharacterSource, before: Int, after: Int): Boolean =
    val pictographs = TextEditing.characterClassAt(source, before) == CharacterClass.Pictograph ||
      TextEditing.characterClassAt(source, after) == CharacterClass.Pictograph
    pictographs || (isSpaceless(source, before) && isSpaceless(source, after) &&
      TextEditing.wordBreakIterator(source).isBoundary(after))

  private def isSpaceless(source: CharacterSource, index: Int): Boolean =
    Character.UnicodeScript.of(TextEditing.codePointAt(source, index)) match
      case Character.UnicodeScript.HAN | Character.UnicodeScript.HIRAGANA | Character.UnicodeScript.KATAKANA |
          Character.UnicodeScript.THAI | Character.UnicodeScript.LAO | Character.UnicodeScript.KHMER |
          Character.UnicodeScript.MYANMAR =>
        true
      case _ => false

  private def trimmedPunctuation(source: CharacterSource, start: Int, end: Int): (Int, Int) =
    def isPunctuation(index: Int): Boolean = TextEditing.characterClassAt(source, index) == CharacterClass.Punctuation
    @tailrec
    def from(index: Int): Int =
      if index < end && isPunctuation(index) then
        from(index + Character.charCount(TextEditing.codePointAt(source, index)))
      else index
    @tailrec
    def until(index: Int): Int =
      if index > start && isPunctuation(index - 1) then until(index - 1) else index
    val trimmedStart = from(start)
    val trimmedEnd   = until(end)
    if trimmedStart < trimmedEnd then (trimmedStart, trimmedEnd) else (start, end)
