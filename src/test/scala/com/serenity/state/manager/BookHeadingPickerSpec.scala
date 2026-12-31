package com.serenity.state.manager

import java.nio.file.Path

import com.serenity.command.{FileFinderCommands, NavigationCommands}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.core.EditorState
import com.serenity.state.models.*
import com.serenity.testkit.TestPaths
import com.serenity.ui.layout.{Location, Symbol, SymbolKind}
import com.serenity.ui.widget.Loadable
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S4: with a `manuscript.conf` beside the document, Go to Heading lists the whole book in the conf's order. The
  * document being edited answers from its buffer, so unsaved headings show; a source that could not be read shows as a
  * row that cannot be picked.
  */
class BookHeadingPickerSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val dir    = TestPaths.absolute("books/night")
  private val first  = dir.resolve("01-arrival.md")
  private val second = dir.resolve("02-night.md")
  private val third  = dir.resolve("03-dawn.md")

  private def heading(name: String, line: Int, level: Int, words: Int) =
    Symbol(name, SymbolKind.Heading, Location(line, 0), level = Some(level), words = Some(words))

  private def editing(path: Path, text: String, book: Option[BookOutline]): (AppState, BufferId) =
    val (opened, bufferId) = EditorState.createNewEmptyBuffer(AppState.initial)
    val fresh              = Buffer.fromString(bufferId, text)
    val buffer =
      fresh.copy(document = fresh.document.copy(language = Some(LanguageId.Markdown), filePath = Some(path)))
    val updated = opened.copy(
      persisted = opened.persisted.copy(buffers = opened.persisted.buffers.updated(bufferId, buffer)),
      runtime = opened.runtime.copy(bookOutline = book)
    )
    (EditorState.focusBuffer(EditorState.rebalancePanes(updated, Some(bufferId)), bufferId), bufferId)

  private val book = BookOutline(
    dir,
    Vector(
      BookSource(first, None, Right(List(heading("Stale title", 0, 1, 9)))),
      BookSource(second, None, Right(List(heading("Night", 0, 1, 1204), heading("Harbour", 4, 2, 300)))),
      BookSource(third, None, Left(BookSource.Unreadable))
    )
  )

  private def choices(state: AppState): List[ListChoice] =
    (state.runtime.modalStack.map(_.modal).collect { case Modal.ListPicker(picker) => picker } ++
      state.runtime.uiSurfaces.map(_.content).collect {
        case SurfaceContent.ModalWorkflow(Modal.ListPicker(p)) => p
      }).headOption
      .map(_.items)
      .collect { case Loadable.Ready(list) => list.items.toList }
      .getOrElse(fail("expected a picker with choices"))

  "Go to Heading in a book" should "list every source's headings in conf order, the edited one from its buffer" in {
    val (state, _) = editing(first, "# Arrival\none two\n", Some(book))

    val listed = choices(HeadingPicker.withPickerOpened(state).getOrElse(fail("expected a picker")))

    listed.map(_.label) shouldBe List("Arrival", "Night", "  Harbour", "03-dawn.md")
    listed.map(_.detail) shouldBe List(
      Some("01-arrival.md · line 1 · 2 words"),
      Some("02-night.md · line 1 · 1,204 words"),
      Some("02-night.md · line 5 · 300 words"),
      Some("couldn't read")
    )
  }

  it should "go to a line of the edited document, and open another source at its heading's line" in {
    val (state, bufferId) = editing(first, "# Arrival\none two\n", Some(book))

    val listed = choices(HeadingPicker.withPickerOpened(state).getOrElse(fail("expected a picker")))

    listed.take(3).map(_.action) shouldBe List(
      NavigationCommands.goToBufferLine(bufferId, 0),
      FileFinderCommands.openFileAtLine(second, 0),
      FileFinderCommands.openFileAtLine(second, 4)
    )
  }

  it should "not let an unreadable source be picked" in {
    val (state, _) = editing(first, "# Arrival\n", Some(book))

    choices(HeadingPicker.withPickerOpened(state).getOrElse(fail("expected a picker"))).last.disabledReason shouldBe
      Some("couldn't read")
  }

  it should "list only the document when it is not one of the book's sources" in {
    val (state, _) = editing(TestPaths.absolute("elsewhere/notes.md"), "# Notes\n", Some(book))

    choices(HeadingPicker.withPickerOpened(state).getOrElse(fail("expected a picker"))).map(_.label) shouldBe
      List("Notes")
  }
