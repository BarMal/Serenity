package com.serenity.spellcheck

import scala.annotation.tailrec

import com.serenity.rope.{Balance, Rope, RopeDiff}
import com.serenity.state.models.{ProseRegion, SpellCheckAnalysis}

/** A check of a whole document with nothing to continue from, read a slice at a time so it can give way to the writer
  * between slices. What it has read depends only on the lines before [[nextLine]], so it carries on over a text edited
  * at or past that line.
  */
final class WholePass private (
    val content: Rope,
    reading: ParagraphSpellCheck.Reading,
    dictionary: DictionaryContext,
    accepted: String => Boolean
):

  /** The line the next step reads first. */
  def nextLine: Int = reading.line

  /** Whether this pass reads against `context` itself: what it found stands only for that dictionary. */
  def readsWith(context: DictionaryContext): Boolean = dictionary eq context

  /** Reads a line, then more while `keepReading` holds, and gives the pass still to finish or, once the last line is
    * read, what [[ParagraphSpellCheck.analyze]] gives for the whole text.
    */
  def step(keepReading: () => Boolean): Either[WholePass, SpellCheckAnalysis] =
    val lines = content.linesIteratorFrom(reading.line).map(_._2)
    @tailrec
    def readOn(read: ParagraphSpellCheck.Reading): ParagraphSpellCheck.Reading =
      if lines.hasNext && keepReading() then readOn(ParagraphSpellCheck.read(read, lines.next(), dictionary, accepted))
      else read
    val first = if lines.hasNext then ParagraphSpellCheck.read(reading, lines.next(), dictionary, accepted) else reading
    val read  = readOn(first)
    if lines.hasNext then Left(new WholePass(content, read, dictionary, accepted))
    else Right(SpellCheckAnalysis(content, read.changes, read.words.reverse, dictionary))

  /** This pass carried on over `edited`, when the edit leaves every line it has read as it was; none when it must start
    * again.
    */
  def resumedOn(edited: Rope): Option[WholePass] =
    given Balance = Balance.default
    RopeDiff.changedOffsetRange(content, edited) match
      case None => Some(new WholePass(edited, reading, dictionary, accepted))
      case Some((start, _)) if edited.offsetToLineColumn(start)._1 >= reading.line =>
        Some(new WholePass(edited, reading, dictionary, accepted))
      case Some(_) => None

object WholePass:

  def start(content: Rope, dictionary: DictionaryContext): WholePass =
    new WholePass(
      content,
      ParagraphSpellCheck.Reading(0, ProseRegion.Prose, Vector.empty, Nil),
      dictionary,
      SpellChecker.remembering(SpellChecker.accepts(_, dictionary))
    )
