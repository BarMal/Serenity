package com.serenity.lsp.model

import scala.annotation.tailrec

/** A document's semantic tokens at absolute positions, packed five integers per token -- line, start character, length,
  * index into `legend.tokenTypes`, modifier bitset -- ordered by position, the way VS Code keeps them, in blocks of
  * [[SemanticTokenData.BlockLines]] lines. A token list costs an object per token plus a boxed set per modifier; this
  * costs five integers. An edit rebuilds only the blocks holding the lines it touches: a block below them moves by a
  * line shift it applies when read, so a keystroke in a long document costs the tokens near it, not all of them.
  *
  * Equality is by the tokens held, not by the legend or the blocks they happen to be packed in.
  */
final class SemanticTokenData private (
    val legend: SemanticTokensLegend,
    private val blocks: Vector[SemanticTokenData.Block],
    count: Int
):

  import SemanticTokenData.*

  private lazy val typeNames: Vector[String]     = legend.tokenTypes.toVector
  private lazy val modifierNames: Vector[String] = legend.tokenModifiers.toVector

  def size: Int = count

  def isEmpty: Boolean = count == 0

  def tokens: List[SemanticToken] =
    blocks.iterator.flatMap(block => Iterator.range(0, block.size).map(tokenAt(block, _))).toList

  def byLine: Map[Int, List[SemanticToken]] = tokens.groupBy(_.line)

  /** The tokens on `line`, in position order, found by binary search: no other line's tokens are built. */
  def onLine(line: Int): List[SemanticToken] =
    Option(blockAtOrBefore(line)).filter(_ >= 0).map(blocks(_)).fold(Nil) { block =>
      val first = block.indexFrom(line)
      val end   = block.indexFrom(line + 1)
      List.tabulate(end - first)(offset => tokenAt(block, first + offset))
    }

  /** These tokens after the text changed by `change`, so they keep colouring the same characters until the server
    * answers for the new text. A token before the edit stays, one after it moves with the text, and one the edit lies
    * within on a single line grows or shrinks with it; a token the edit cuts across is dropped. Only the blocks holding
    * the edited lines are rebuilt; the ones below move by the edit's line shift.
    */
  def acceptEdit(change: TextChangeDiff.Change): SemanticTokenData =
    if isEmpty then this
    else
      val edit  = EditGeometry(change)
      val first = blockAtOrBefore(edit.startLine).max(0)
      val last  = blockAtOrBefore(edit.endLine)
      val touched = (first to last).iterator.flatMap { index =>
        val block = blocks(index)
        Iterator.range(0, block.size).flatMap { token =>
          val (line, start, length) = (block.line(token), block.start(token), block.length(token))
          edit.fateOf(line, start, length) match
            case Fate.Dropped => None
            case Fate.Before  => Some(block.packedAt(token))
            case Fate.Resized => Some(block.packedAt(token).updated(2, length + edit.lengthDelta))
            case Fate.After =>
              Some(block.packedAt(token).updated(0, line + edit.lineDelta).updated(1, edit.startAfter(line, start)))
        }
      }.toVector
      val rebuilt = blocksOf(IArray.from(touched.iterator.flatMap(_.iterator)))
      val below   = blocks.drop(last + 1).map(_.shiftedBy(edit.lineDelta))
      val kept    = blocks.take(first)
      new SemanticTokenData(legend, kept ++ rebuilt ++ below, counted(kept) + touched.length + counted(below))

  /** These tokens with those on lines `first` to `last` (inclusive) replaced by the ones `replacement` holds there --
    * what a range response says about the lines it covered, leaving every other line as it was.
    */
  def replaceLines(first: Int, last: Int, replacement: SemanticTokenData): SemanticTokenData =
    val replacedLine = (tokenLine: Int) => tokenLine >= first && tokenLine <= last
    if replacement.legend != legend then
      from(
        (tokens.filterNot(token => replacedLine(token.line)) ++ replacement.tokens.filter(token =>
          replacedLine(token.line)
        )).sortBy(token => (token.line, token.startCharacter))
      )
    else
      val from  = blockAtOrBefore(first).max(0)
      val until = blockAtOrBefore(last) + 1
      val held  = blocks.slice(from, until)
      def packedWhere(source: Iterator[Block], keep: Int => Boolean): Iterator[IArray[Int]] =
        source.flatMap(block =>
          Iterator.range(0, block.size).filter(token => keep(block.line(token))).map(block.packedAt)
        )
      val merged = (packedWhere(held.iterator, _ < first) ++
        packedWhere(replacement.blocks.iterator, replacedLine) ++
        packedWhere(held.iterator, _ > last)).toVector
      val rebuilt = blocksOf(IArray.from(merged.iterator.flatMap(_.iterator)))
      val kept    = blocks.take(from)
      val below   = blocks.drop(until)
      new SemanticTokenData(legend, kept ++ rebuilt ++ below, counted(kept) + merged.length + counted(below))

  /** How many of these blocks are not blocks `previous` held, moved or not: what producing these from it rebuilt. */
  private[model] def blocksRebuiltFrom(previous: SemanticTokenData): Int =
    blocks.count(block => !previous.blocks.exists(_.sharesTokensWith(block)))

  override def equals(other: Any): Boolean =
    other match
      case that: SemanticTokenData => (this eq that) || tokens == that.tokens
      case _                       => false

  override def hashCode: Int = size

  override def toString: String = s"SemanticTokenData($tokens)"

  private def tokenAt(block: Block, index: Int): SemanticToken =
    val bits = block.bits(index)
    SemanticToken(
      block.line(index),
      block.start(index),
      block.length(index),
      typeNames(block.typeIndex(index)),
      modifierNames.zipWithIndex.collect { case (modifier, bit) if (bits & (1 << bit)) != 0 => modifier }.toSet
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

object SemanticTokenData:

  val Stride: Int = 5

  /** Lines per block: a keystroke rebuilds the block holding its line, so this bounds the tokens it rewrites. */
  val BlockLines: Int = 64

  val empty: SemanticTokenData = packed(SemanticTokensLegend(Nil, Nil), IArray.empty[Int])

  /** Decodes the `data` of a semantic tokens result (LSP 3.17 §3.17.7.4): five integers per token -- `deltaLine`,
    * `deltaStartChar`, `length`, `tokenType`, `tokenModifiers` -- each token's position given relative to the previous
    * token's. `deltaLine == 0` means the same line, so `deltaStartChar` is then relative to that token's start; a
    * nonzero `deltaLine` starts a new line, so `deltaStartChar` is that line's absolute column.
    *
    * A token whose `tokenType` index is outside the legend is left out, but the deltas are still threaded through it:
    * later tokens are relative to its position, not to the last one kept.
    */
  def decode(data: IArray[Int], legend: SemanticTokensLegend): SemanticTokenData =
    val typeCount = legend.tokenTypes.size
    val total     = data.length / Stride
    val absolute  = new Array[Int](total * Stride)

    @tailrec def loop(index: Int, line: Int, start: Int, written: Int): Int =
      if index == total then written
      else
        val base       = index * Stride
        val tokenLine  = line + data(base)
        val tokenStart = if data(base) == 0 then start + data(base + 1) else data(base + 1)
        val typeIndex  = data(base + 3)
        if typeIndex >= 0 && typeIndex < typeCount then
          val slot = written * Stride
          absolute(slot) = tokenLine
          absolute(slot + 1) = tokenStart
          absolute(slot + 2) = data(base + 2)
          absolute(slot + 3) = typeIndex
          absolute(slot + 4) = data(base + 4)
          loop(index + 1, tokenLine, tokenStart, written + 1)
        else loop(index + 1, tokenLine, tokenStart, written)

    val written = loop(0, 0, 0, 0)
    packed(legend, IArray.unsafeFromArray(absolute.take(written * Stride)))

  /** Packs `tokens`, which must already be in position order, against a legend made of the names they use. */
  def from(tokens: List[SemanticToken]): SemanticTokenData =
    val types     = tokens.map(_.tokenType).distinct
    val modifiers = tokens.flatMap(_.tokenModifiers).distinct
    val typeIndex = types.zipWithIndex.toMap
    val modIndex  = modifiers.zipWithIndex.toMap
    val bitsOf = (token: SemanticToken) =>
      token.tokenModifiers.foldLeft(0)((bits, name) => bits | (1 << modIndex.getOrElse(name, 0)))
    val packed = tokens.flatMap(token =>
      List(token.line, token.startCharacter, token.length, typeIndex.getOrElse(token.tokenType, 0), bitsOf(token))
    )
    SemanticTokenData.packed(SemanticTokensLegend(types, modifiers), IArray.from(packed))

  private def packed(legend: SemanticTokensLegend, tokens: IArray[Int]): SemanticTokenData =
    new SemanticTokenData(legend, blocksOf(tokens), tokens.length / Stride)

  private def counted(blocks: Vector[Block]): Int = blocks.foldLeft(0)(_ + _.size)

  /** `tokens`, packed and in position order, in blocks each starting at a token's line and holding the tokens of the
    * [[BlockLines]] lines from there: every token of one line in one block.
    */
  private def blocksOf(tokens: IArray[Int]): Vector[Block] =
    val total = tokens.length / Stride
    @tailrec
    def cut(from: Int, done: Vector[Block]): Vector[Block] =
      if from >= total then done
      else
        val limit = tokens(from * Stride) + BlockLines
        val until = Iterator.range(from, total).find(index => tokens(index * Stride) >= limit).getOrElse(total)
        cut(until, done :+ Block(Packed(tokens.slice(from * Stride, until * Stride)), 0))
    cut(0, Vector.empty)

  /** A block's tokens as packed when it was made; the blocks moved from it share the one instance. */
  final private[model] class Packed(val tokens: IArray[Int])

  /** Tokens packed with the lines they had when the block was made, which move by `shift` when read. */
  final private[model] class Block(packed: Packed, shift: Int):
    private def stored: IArray[Int]  = packed.tokens
    def size: Int                    = stored.length / Stride
    def startLine: Int               = line(0)
    def line(index: Int): Int        = stored(index * Stride) + shift
    def start(index: Int): Int       = stored(index * Stride + 1)
    def length(index: Int): Int      = stored(index * Stride + 2)
    def typeIndex(index: Int): Int   = stored(index * Stride + 3)
    def bits(index: Int): Int        = stored(index * Stride + 4)
    def shiftedBy(lines: Int): Block = if lines == 0 then this else Block(packed, shift + lines)

    def sharesTokensWith(other: Block): Boolean = packed eq other.packedTokens

    private def packedTokens: Packed = packed

    /** The token's five integers, its line moved by the shift. */
    def packedAt(index: Int): IArray[Int] =
      IArray(line(index), start(index), length(index), typeIndex(index), bits(index))

    /** The index of the first token on `line` or later. */
    def indexFrom(line: Int): Int =
      @tailrec
      def search(low: Int, high: Int): Int =
        if low >= high then low
        else
          val middle = (low + high) >>> 1
          if this.line(middle) < line then search(middle + 1, high) else search(low, middle)
      search(0, size)

  private enum Fate:
    case Before, After, Resized, Dropped

  /** An edit replacing the characters from (`startLine`, `startChar`) to (`endLine`, `endChar`) with text of
    * `insertedLines` line breaks, whose last line is `insertedLastLineLength` long and whose whole length is
    * `insertedLength`.
    */
  final private case class EditGeometry(
      startLine: Int,
      startChar: Int,
      endLine: Int,
      endChar: Int,
      insertedLines: Int,
      insertedLastLineLength: Int,
      insertedLength: Int
  ):

    def lineDelta: Int   = insertedLines - (endLine - startLine)
    def lengthDelta: Int = insertedLength - (endChar - startChar)

    def fateOf(line: Int, start: Int, length: Int): Fate =
      if line < startLine || (line == startLine && start + length <= startChar) then Fate.Before
      else if line > endLine || (line == endLine && start >= endChar) then Fate.After
      else if line == startLine && line == endLine && insertedLines == 0 && start <= startChar &&
          endChar <= start + length && length + lengthDelta > 0
      then Fate.Resized
      else Fate.Dropped

    /** The column of a token that began after the edit, on the line the edit ended on or a later one. */
    def startAfter(line: Int, start: Int): Int =
      if line != endLine then start
      else if insertedLines == 0 then startChar + insertedLength + (start - endChar)
      else insertedLastLineLength + (start - endChar)

  private object EditGeometry:

    def apply(change: TextChangeDiff.Change): EditGeometry =
      val text = change.text
      EditGeometry(
        change.range.start.line,
        change.range.start.character,
        change.range.end.line,
        change.range.end.character,
        text.count(_ == '\n'),
        text.length - (text.lastIndexOf('\n') + 1),
        text.length
      )
