package com.serenity.document

import com.serenity.rope.Rope
import com.serenity.text.TextStatistics
import com.serenity.ui.layout.{Symbol, SymbolKind, WordCountLabel}

/** Per-section word counts (#3225). A section is a heading's body down to the next heading of the same or a higher
  * level, so a chapter's count takes in its scenes; heading lines are left out, so the count is the prose whatever the
  * markup. Each count is read off the rope's summaries for the span, so no text is copied.
  */
object SectionWordCounts:

  /** `symbols` with each heading's section count; every other symbol is returned as it was. */
  def attach(content: Rope, symbols: List[Symbol]): List[Symbol] =
    val headings = symbols.filter(_.kind == SymbolKind.Heading).toVector
    if headings.isEmpty then symbols
    else
      val ownBody = headings.indices.map(index => bodyWords(content, headings, index)).toVector
      val counted = headings.indices.map(index => headings(index).location -> sectionWords(headings, ownBody, index))
      val byPlace = counted.toMap
      symbols.map(symbol =>
        if symbol.kind == SymbolKind.Heading then symbol.copy(words = byPlace.get(symbol.location)) else symbol
      )

  export WordCountLabel.{described, formatted}

  private def levelOf(symbol: Symbol): Int = symbol.level.getOrElse(1)

  // The words from the line after heading `index` to the next heading of any level.
  private def bodyWords(content: Rope, headings: Vector[Symbol], index: Int): Int =
    val firstBodyLine = headings(index).location.line + 1
    if firstBodyLine >= content.lineCount then 0
    else
      val start = content.lineColumnToOffset(firstBodyLine, 0)
      val end = headings.lift(index + 1).fold(content.weight)(next => content.lineColumnToOffset(next.location.line, 0))
      if end <= start then 0 else TextStatistics.ofRange(content, start, end).wordCount

  // Heading `index`'s own body and those of the headings nested under it, up to the next one as high or higher.
  private def sectionWords(headings: Vector[Symbol], ownBody: Vector[Int], index: Int): Int =
    val level  = levelOf(headings(index))
    val nested = headings.indices.drop(index + 1).takeWhile(later => levelOf(headings(later)) > level)
    ownBody(index) + nested.map(ownBody).sum
