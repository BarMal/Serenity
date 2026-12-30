package com.serenity.state.manager

import com.serenity.command.{Command, FileFinderCommands, NavigationCommands}
import com.serenity.state.models.*
import com.serenity.ui.layout.Symbol

/** Where Next and Previous Document Symbol go once the document has no symbol left that way (#3225): on into the
  * neighbouring sources of the book it belongs to. An open source is moved through by its outline, as the document is;
  * one not open, by the headings last read from disk.
  */
private[manager] object BookSymbolNavigation:

  /** Past the last source, Next comes round to the first and Previous the reverse, as both come round a document. With
    * `false` they stop at the book's ends instead.
    */
  val WrapsAtEnds: Boolean = true

  enum Direction:
    case Next, Previous

  enum Crossing:
    case To(command: Command)
    case AtEnd

    /** Not in a book, or no other source has a symbol: the document comes round on itself, as it always has. */
    case StayInDocument

  def crossing(state: AppState, buffer: Buffer, direction: Direction): Crossing =
    val book = state.runtime.bookOutline
    val at   = buffer.document.filePath.map(_.toAbsolutePath.normalize)
    book.zip(at).map((book, path) => (book, book.sources.indexWhere(_.path == path))) match
      case Some((book, index)) if index >= 0 =>
        neighbours(book.sources, index, direction).iterator
          .flatMap(source => target(state, source, direction))
          .nextOption()
          .fold(if WrapsAtEnds then Crossing.StayInDocument else Crossing.AtEnd)(Crossing.To(_))
      case _ => Crossing.StayInDocument

  /** The other sources in the order `direction` reaches them, coming round the book if it wraps. */
  private def neighbours(sources: Vector[BookSource], index: Int, direction: Direction): Vector[BookSource] =
    val (before, rest) = sources.splitAt(index)
    val after          = rest.drop(1)
    direction match
      case Direction.Next     => after ++ (if WrapsAtEnds then before else Vector.empty)
      case Direction.Previous => before.reverse ++ (if WrapsAtEnds then after.reverse else Vector.empty)

  private def target(state: AppState, source: BookSource, direction: Direction): Option[Command] =
    def end(symbols: List[Symbol]): Option[Symbol] =
      direction match
        case Direction.Next     => symbols.headOption
        case Direction.Previous => symbols.lastOption
    state.persisted.buffers.values.find(_.document.filePath.exists(_.toAbsolutePath.normalize == source.path)) match
      case Some(open) =>
        end(PanelSymbolLookup.outlineSymbolsForBuffer(open))
          .map(symbol => NavigationCommands.goToBufferLine(open.id, symbol.location.line))
      case None =>
        source.headings.toOption
          .flatMap(end)
          .map(symbol => FileFinderCommands.openFileAtLine(source.path, symbol.location.line))
