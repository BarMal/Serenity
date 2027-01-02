package com.serenity.state.manager

import java.nio.file.Path

import com.serenity.command.{Command, FileFinderCommands, NavigationCommands, NavigationIntent}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.AppEffect
import com.serenity.testkit.TestPaths
import com.serenity.ui.layout.{Location, Symbol, SymbolKind}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S4b: in a book, Next and Previous Document Symbol carry on into the neighbouring sources once the document has
  * no symbol left that way, coming round the book at its ends as they come round a document today.
  */
class BookSymbolNavigationSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val dir    = TestPaths.absolute("books/night")
  private val first  = dir.resolve("01.md")
  private val second = dir.resolve("02.md")
  private val third  = dir.resolve("03.md")
  private val fourth = dir.resolve("04.md")

  private def heading(name: String, line: Int) =
    Symbol(name, SymbolKind.Heading, Location(line, 0), level = Some(1))

  private def markdown(id: Int, path: Path, text: String, cursor: CursorPosition): Buffer =
    val fresh = Buffer.fromString(BufferId(id), text)
    fresh.copy(
      document = fresh.document.copy(language = Some(LanguageId.Markdown), filePath = Some(path)),
      editing = EditingState(List(cursor))
    )

  /** Editing `path` (buffer 0, in the active pane) with `others` open alongside it, unshown. */
  private def editing(path: Path, text: String, cursor: CursorPosition, book: BookOutline, others: Buffer*) =
    val buffers = (markdown(0, path, text, cursor) +: others).map(b => b.id -> b).toMap
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(buffers = buffers, bufferOrder = buffers.keys.toList.sortBy(_.value)),
      runtime = AppState.initial.runtime.copy(bookOutline = Some(book), nextBufferId = BufferId(buffers.size))
    )

  private def book(sources: BookSource*)          = BookOutline(dir, sources.toVector)
  private def read(path: Path, headings: Symbol*) = BookSource(path, None, Right(headings.toList))

  private val chapters = book(
    read(first, heading("Arrival", 0)),
    read(second, heading("Night", 2), heading("Harbour", 6)),
    read(third, heading("Dawn", 0))
  )

  private def ranCommand(outcome: NavigationOutcome): Command =
    outcome match
      case NavigationOutcome.Applied(result) =>
        result.effects match
          case List(AppEffect.ExecuteCommandUnrecorded(command)) => command
          case other                                             => fail(s"expected one command, got $other")
      case NavigationOutcome.Ignored(reason) => fail(s"expected a command, got Ignored($reason)")

  private def next(state: AppState) = NavigationTransitions.navigation(NavigationIntent.NextDocumentSymbol, state)
  private def previous(state: AppState) =
    NavigationTransitions.navigation(NavigationIntent.PreviousDocumentSymbol, state)

  "Next Document Symbol in a book" should "open the next source at its first heading past the document's last" in {
    val state = editing(first, "# Arrival\none\n", CursorPosition(1, 0), chapters)

    ranCommand(next(state)) shouldBe FileFinderCommands.openFileAtLine(second, 2)
  }

  it should "go to the first symbol of the next source when it is open already" in {
    val open  = markdown(1, second, "text\n\n# Night\nmore\n", CursorPosition(0, 0))
    val state = editing(first, "# Arrival\none\n", CursorPosition(1, 0), chapters, open)

    ranCommand(next(state)) shouldBe NavigationCommands.goToBufferLine(BufferId(1), 2)
  }

  it should "stay in the document while it has a symbol left that way" in {
    val state = editing(first, "# Arrival\none\n# Second\n", CursorPosition(1, 0), chapters)

    next(state) match
      case NavigationOutcome.Applied(result) =>
        result.effects shouldBe Nil
        result.state.activeCursorPosition shouldBe Some(CursorPosition(2, 0))
      case NavigationOutcome.Ignored(reason) => fail(s"expected a move, got Ignored($reason)")
  }

  it should "pass over sources with no headings or that could not be read" in {
    val gaps = book(
      read(first, heading("Arrival", 0)),
      read(second),
      BookSource(third, None, Left(BookSource.Unreadable)),
      read(fourth, heading("Dawn", 3))
    )
    val state = editing(first, "# Arrival\none\n", CursorPosition(1, 0), gaps)

    ranCommand(next(state)) shouldBe FileFinderCommands.openFileAtLine(fourth, 3)
  }

  it should "come round to the first source past the book's last" in {
    val state = editing(third, "# Dawn\nend\n", CursorPosition(1, 0), chapters)

    ranCommand(next(state)) shouldBe FileFinderCommands.openFileAtLine(first, 0)
  }

  "Previous Document Symbol in a book" should "open the previous source at its last heading" in {
    val state = editing(third, "text\n# Dawn\n", CursorPosition(0, 0), chapters)

    ranCommand(previous(state)) shouldBe FileFinderCommands.openFileAtLine(second, 6)
  }

  "Document symbol navigation outside a book" should "still come round the document" in {
    val state = editing(TestPaths.absolute("elsewhere/notes.md"), "# Notes\none\n", CursorPosition(1, 0), chapters)

    next(state) match
      case NavigationOutcome.Applied(result) =>
        result.effects shouldBe Nil
        result.state.activeCursorPosition shouldBe Some(CursorPosition(0, 0))
      case NavigationOutcome.Ignored(reason) => fail(s"expected a move, got Ignored($reason)")
  }
