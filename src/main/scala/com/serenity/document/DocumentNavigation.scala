package com.serenity.document

import com.serenity.state.models.given
import com.serenity.state.models.{CursorPosition, DocumentComment, Placeholder}
import com.serenity.ui.layout.{Location, Symbol, SymbolKind}

object DocumentNavigation:

  def nextSymbol(symbols: List[Symbol], cursor: CursorPosition): Option[Symbol] =
    nextSymbolAfter(symbols, cursor).orElse(sortedSymbols(symbols).headOption)

  def previousSymbol(symbols: List[Symbol], cursor: CursorPosition): Option[Symbol] =
    previousSymbolBefore(symbols, cursor).orElse(sortedSymbols(symbols).lastOption)

  /** The next symbol after `cursor` without coming round to the first. */
  def nextSymbolAfter(symbols: List[Symbol], cursor: CursorPosition): Option[Symbol] =
    sortedSymbols(symbols).find(symbol => isAfter(symbol, cursor))

  /** The previous symbol before `cursor` without coming round to the last. */
  def previousSymbolBefore(symbols: List[Symbol], cursor: CursorPosition): Option[Symbol] =
    sortedSymbols(symbols).reverse.find(symbol => isBefore(symbol, cursor))

  /** The symbol the cursor is in. Only the document's own symbols count: a book-wide list's other sources and source
    * rows (#3225) are elsewhere.
    */
  def currentSymbol(symbols: List[Symbol], cursor: CursorPosition): Option[Symbol] =
    sortedSymbols(symbols.filter(isOwn)).reverse.find(symbol => isAtOrBefore(symbol, cursor))

  private def isOwn(symbol: Symbol): Boolean =
    symbol.location.path.isEmpty && symbol.kind != SymbolKind.Source

  def bookmarkSymbols(bookmarks: List[CursorPosition]): List[Symbol] =
    sortedPositions(bookmarks).map { cursor =>
      Symbol(
        name = s"Bookmark ${cursor.line + 1}:${cursor.column + 1}",
        kind = SymbolKind.Bookmark,
        location = Location(cursor.line, cursor.column)
      )
    }

  def commentSymbols(comments: List[DocumentComment]): List[Symbol] =
    comments
      .sortBy(comment => (comment.start.line, comment.start.column, comment.text))
      .map { comment =>
        Symbol(
          name = s"Comment${if comment.resolved then " (resolved)" else ""}: ${commentTitle(comment.text)}",
          kind = SymbolKind.Comment,
          location = Location(comment.start.line, comment.start.column)
        )
      }

  def placeholderSymbols(placeholders: List[Placeholder]): List[Symbol] =
    placeholders
      .sortBy(placeholder => (placeholder.position.line, placeholder.position.column))
      .map { placeholder =>
        Symbol(
          name = s"Placeholder: ${commentTitle(placeholder.note)}",
          kind = SymbolKind.Placeholder,
          location = Location(placeholder.position.line, placeholder.position.column)
        )
      }

  private def sortedSymbols(symbols: List[Symbol]): List[Symbol] =
    symbols.sortBy(symbol => (symbol.location.line, symbol.location.column))

  private def sortedPositions(bookmarks: List[CursorPosition]): List[CursorPosition] =
    bookmarks.distinct.sortBy(cursor => (cursor.line, cursor.column))

  private def commentTitle(text: String): String =
    text.linesIterator.find(_.trim.nonEmpty).map(_.trim).getOrElse("Untitled")

  private def symbolPosition(symbol: Symbol): CursorPosition =
    CursorPosition(symbol.location.line, symbol.location.column)

  private def isAfter(symbol: Symbol, cursor: CursorPosition): Boolean =
    summon[Ordering[CursorPosition]].gt(symbolPosition(symbol), cursor)

  private def isBefore(symbol: Symbol, cursor: CursorPosition): Boolean =
    summon[Ordering[CursorPosition]].lt(symbolPosition(symbol), cursor)

  private def isAtOrBefore(symbol: Symbol, cursor: CursorPosition): Boolean =
    summon[Ordering[CursorPosition]].lteq(symbolPosition(symbol), cursor)
