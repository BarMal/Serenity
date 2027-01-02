package com.serenity.state.models

import java.nio.file.Path

import com.serenity.rope.Balance
import com.serenity.testkit.TestPaths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How far the book beside the focused document has got (#3225): every source counted whole, an open one by its live
  * text so unsaved typing counts, the rest as last read from disk.
  */
class BookProgressSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val folder = TestPaths.absolute("books/night")
  private val first  = folder.resolve("01.md")
  private val second = folder.resolve("02.md")
  private val third  = folder.resolve("03.md")

  private def bookState(focusedPath: Path, goal: Option[Int] = None): AppState =
    val focused = Buffer.fromString(BufferId(0), "one two three")
    val named   = focused.copy(document = focused.document.copy(filePath = Some(focusedPath)))
    val book = BookOutline(
      folder,
      Vector(
        BookSource(first, None, Right(Nil), words = Some(1)),
        BookSource(second, None, Right(Nil), words = Some(10)),
        BookSource(third, None, Left(BookSource.Unreadable))
      ),
      goal = goal
    )
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(buffers = Map(BufferId(0) -> named)),
      runtime = AppState.initial.runtime.copy(bookOutline = Some(book))
    )

  "A book's progress" should "count an open source by its live text and the rest as read from disk" in {
    BookProgress.of(bookState(first)).map(_.words) shouldBe Some(13)
  }

  it should "say how many sources it could not count" in {
    BookProgress.of(bookState(first)).map(_.uncounted) shouldBe Some(1)
  }

  it should "carry the book's goal" in {
    BookProgress.of(bookState(first, goal = Some(120000))).flatMap(_.goal) shouldBe Some(120000)
  }

  it should "be none for a document that is not one of the book's sources" in {
    BookProgress.of(bookState(folder.resolve("notes.md"))) shouldBe None
  }

end BookProgressSpec
