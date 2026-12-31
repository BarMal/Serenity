package com.serenity.document

import com.serenity.rope.Rope
import com.serenity.text.{SectionWordMemo, TextCounts}
import com.serenity.ui.layout.{Symbol, SymbolKind, WordCountLabel}

/** Per-section word counts (#3225). A section is a heading's body down to the next heading of the same or a higher
  * level, so a chapter's count takes in its scenes; heading lines are left out, so the count is the prose whatever the
  * markup.
  */
object SectionWordCounts:

  /** `symbols` with each heading's section count; every other symbol is returned as it was. `count` gives the words of
    * each heading's own body, in order; by default each is counted afresh.
    */
  def attach(
    content: Rope,
    symbols: List[Symbol],
    count: Vector[String] => Vector[Int] = _.map(TextCounts.of(_).words)
  ): List[Symbol] =
    val headings = headingsIn(symbols)
    if headings.isEmpty then symbols
    else withSections(symbols, headings, count(bodies(content, headings)))

  /** [[attach]], and the words of the whole text: every heading's own body, each heading line and the text before the
    * first heading, counted in the one pass the sections need. Each piece runs from a line start to a line start, where
    * no word runs across, so their counts add up to the whole's.
    */
  def attachWithTotal(content: Rope, symbols: List[Symbol]): (List[Symbol], Int) =
    val headings = headingsIn(symbols)
    if headings.isEmpty then (symbols, TextCounts.of(content.toString).words)
    else
      val headingLines = headings.map(heading => content.getLine(heading.location.line).getOrElse(""))
      val counts       = (preamble(content, headings) +: (headingLines ++ bodies(content, headings))).map(wordsIn)
      val ownBody      = counts.takeRight(headings.size)
      (withSections(symbols, headings, ownBody), counts.sum)

  private def wordsIn(text: String): Int = TextCounts.of(text).words

  private def headingsIn(symbols: List[Symbol]): Vector[Symbol] = symbols.filter(_.kind == SymbolKind.Heading).toVector

  private def bodies(content: Rope, headings: Vector[Symbol]): Vector[String] =
    headings.indices.map(index => bodyText(content, headings, index)).toVector

  private def preamble(content: Rope, headings: Vector[Symbol]): String =
    headings.headOption.fold("")(first => content.sliceString(0, content.lineColumnToOffset(first.location.line, 0)))

  private def withSections(symbols: List[Symbol], headings: Vector[Symbol], ownBody: Vector[Int]): List[Symbol] =
    val byPlace =
      headings.indices.map(index => headings(index).location -> sectionWords(headings, ownBody, index)).toMap
    symbols.map(symbol =>
      if symbol.kind == SymbolKind.Heading then symbol.copy(words = byPlace.get(symbol.location)) else symbol
    )

  /** `symbols` with section counts, each section's text counted only if `memo` has not seen it. */
  def attach(content: Rope, symbols: List[Symbol], memo: SectionWordMemo): List[Symbol] =
    attach(content, symbols, memo.wordsOf)

  export WordCountLabel.{described, formatted}

  private def levelOf(symbol: Symbol): Int = symbol.level.getOrElse(1)

  // The text from the line after heading `index` to the next heading of any level. Both ends are line starts, where no
  // word runs across, so counting it alone gives what it adds to the whole.
  private def bodyText(content: Rope, headings: Vector[Symbol], index: Int): String =
    val firstBodyLine = headings(index).location.line + 1
    if firstBodyLine >= content.lineCount then ""
    else
      val start = content.lineColumnToOffset(firstBodyLine, 0)
      val end = headings.lift(index + 1).fold(content.weight)(next => content.lineColumnToOffset(next.location.line, 0))
      if end <= start then "" else content.sliceString(start, end)

  // Heading `index`'s own body and those of the headings nested under it, up to the next one as high or higher.
  private def sectionWords(headings: Vector[Symbol], ownBody: Vector[Int], index: Int): Int =
    val level  = levelOf(headings(index))
    val nested = headings.indices.drop(index + 1).takeWhile(later => levelOf(headings(later)) > level)
    ownBody(index) + nested.map(ownBody).sum
