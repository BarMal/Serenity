package com.serenity.state.manager

import java.nio.file.Path

import com.serenity.document.SectionWordCounts
import com.serenity.state.models.*
import com.serenity.ui.layout.{Location, OutlineIndent, Symbol, SymbolKind}

/** What the outline lists in each scope (#3225). The book scope heads every source with a muted [[SymbolKind.Source]]
  * row naming it and its words. The document being edited keeps its rows as the document scope has them, with no path,
  * so picking one moves the cursor as it always has; every other source's rows name their document.
  */
object OutlineRows:

  val NotInBook: String  = "Not part of a book"
  val Unreadable: String = "couldn't read"

  /** The rows `scope` lists around `own`, the rows of `active`, the document being edited. */
  def scoped(state: AppState, active: Buffer, own: List[Symbol], scope: OutlineScope): List[Symbol] =
    scope match
      case OutlineScope.Document => own
      case OutlineScope.Book =>
        val at = active.document.filePath.map(_.toAbsolutePath.normalize)
        state.runtime.bookOutline.filter(book => at.exists(book.contains)) match
          case None       => Symbol(NotInBook, SymbolKind.Source, Location(-1, 0)) :: own
          case Some(book) => book.sources.toList.flatMap(sourceRows(state, at, own, _))

  /** A row the outline lists but never highlights or opens. */
  def isSourceRow(symbol: Symbol): Boolean = symbol.kind == SymbolKind.Source

  private def sourceRows(state: AppState, active: Option[Path], own: List[Symbol], source: BookSource): List[Symbol] =
    val name = Option(source.path.getFileName).fold(source.path.toString)(_.toString)
    val headings: Either[BookSource.Unread, List[Symbol]] =
      if active.contains(source.path) then Right(own)
      else
        openBuffer(state, source.path) match
          case Some(open) =>
            Right(
              SectionWordCounts
                .attach(open.document.content, PanelSymbolLookup.outlineSymbolsForBuffer(open))
                .map(named(source.path))
            )
          case None => source.headings.map(_.map(named(source.path)))
    headings match
      case Left(_) => List(Symbol(s"$name · $Unreadable", SymbolKind.Source, sourceLocation(source.path)))
      case Right(rows) =>
        Symbol(name, SymbolKind.Source, sourceLocation(source.path), words = totalWords(rows)) :: rows

  /** Above every line of its source, so it is never mistaken for one of them. */
  private def sourceLocation(path: Path): Location = Location(-1, 0, Some(path))

  private def named(path: Path)(symbol: Symbol): Symbol =
    symbol.copy(location = symbol.location.copy(path = Some(path)))

  /** The shallowest headings' sections take in every deeper one, so together they are the source's counted words. */
  private def totalWords(rows: List[Symbol]): Option[Int] =
    val headings   = rows.filter(_.kind == SymbolKind.Heading)
    val shallowest = OutlineIndent.shallowestLevel(headings)
    headings.filter(_.level.getOrElse(1) == shallowest).flatMap(_.words) match
      case Nil    => None
      case counts => Some(counts.sum)

  private def openBuffer(state: AppState, path: Path): Option[Buffer] =
    state.persisted.buffers.values.find(_.document.filePath.exists(_.toAbsolutePath.normalize == path))
