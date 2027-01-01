package com.serenity.state.manager

import java.nio.file.Path

import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.TestPaths
import com.serenity.ui.layout.{Location, Symbol, SymbolKind}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S4c: what the outline lists in each scope. The book scope heads each source with a muted row naming it and its
  * words, and names every row's document but the one being edited, whose rows stay as the document scope has them.
  */
class OutlineRowsSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val dir    = TestPaths.absolute("books/night")
  private val first  = dir.resolve("01.md")
  private val second = dir.resolve("02.md")
  private val third  = dir.resolve("03.md")

  private def heading(name: String, line: Int, level: Int, words: Int, path: Option[Path] = None) =
    Symbol(name, SymbolKind.Heading, Location(line, 0, path), level = Some(level), words = Some(words))

  private def source(name: String, path: Path, words: Option[Int]) =
    Symbol(name, SymbolKind.Source, Location(-1, 0, Some(path)), words = words)

  private def markdown(id: Int, path: Path, text: String): Buffer =
    val fresh = Buffer.fromString(BufferId(id), text)
    fresh.copy(document = fresh.document.copy(language = Some(LanguageId.Markdown), filePath = Some(path)))

  private val book = BookOutline(
    dir,
    Vector(
      BookSource(first, None, Right(List(heading("Stale", 0, 1, 9)))),
      BookSource(second, None, Right(List(heading("Night", 0, 1, 1504), heading("Harbour", 4, 2, 300)))),
      BookSource(third, None, Left(BookSource.Unreadable))
    )
  )

  private def editing(buffer: Buffer, others: Buffer*): AppState =
    val buffers = (buffer +: others).map(b => b.id -> b).toMap
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(buffers = buffers),
      runtime = AppState.initial.runtime.copy(bookOutline = Some(book))
    )

  private val active = markdown(0, first, "# Arrival\none two\n")
  private val own    = List(heading("Arrival", 0, 1, 2))

  "The book scope" should "head each source with its name and words, naming the documents not being edited" in {
    OutlineRows.scoped(editing(active), active, own, OutlineScope.Book) shouldBe List(
      source("01.md", first, Some(2)),
      heading("Arrival", 0, 1, 2),
      source("02.md", second, Some(1504)),
      heading("Night", 0, 1, 1504, Some(second)),
      heading("Harbour", 4, 2, 300, Some(second)),
      source("03.md · couldn't read", third, None)
    )
  }

  it should "list an open source from its buffer" in {
    val open = markdown(1, second, "# Night\none two three\n")

    OutlineRows.scoped(editing(active, open), active, own, OutlineScope.Book).slice(2, 4) shouldBe List(
      source("02.md", second, Some(3)),
      heading("Night", 0, 1, 3, Some(second))
    )
  }

  it should "say so above the document's own rows when the document is in no book" in {
    val loose = markdown(0, TestPaths.absolute("elsewhere/notes.md"), "# Notes\n")

    OutlineRows.scoped(editing(loose), loose, own, OutlineScope.Book) shouldBe
      Symbol(OutlineRows.NotInBook, SymbolKind.Source, Location(-1, 0)) :: own
  }

  "The document scope" should "list the document's own rows as it always has" in {
    OutlineRows.scoped(editing(active), active, own, OutlineScope.Document) shouldBe own
  }
