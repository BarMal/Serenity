package com.serenity.document

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.manuscript.ManuscriptProject
import com.serenity.rope.Balance
import com.serenity.state.models.BookSource
import com.serenity.ui.layout.{Location, Symbol, SymbolKind}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S4: the book's headings, read from the sources off the dispatcher. A source that cannot be read, or is too
  * large to, is marked so rather than failing the book; one unchanged since the last read is not read again.
  */
class BookOutlineReaderSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def write(dir: Path, name: String, text: String): Path =
    Files.writeString(dir.resolve(name), text, StandardCharsets.UTF_8)

  private def heading(name: String, line: Int, level: Int, words: Int) =
    Symbol(name, SymbolKind.Heading, Location(line, 0), level = Some(level), words = Some(words))

  "Reading a book" should "give each Markdown source's headings, with levels and section counts, in conf order" in {
    val dir     = TestTemp.directory("book-outline")
    val first   = write(dir, "01.md", "# Arrival\none two\n## Dock\nthree\n")
    val second  = write(dir, "02.md", "# Night\nfour five six\n")
    val project = ManuscriptProject(dir, List(first, second))

    val book = BookOutlineReader.read(project, None).unsafeRunSync()

    book.confDir shouldBe dir
    book.sources.map(_.path) shouldBe Vector(first, second)
    book.sources.map(_.headings) shouldBe Vector(
      Right(List(heading("Arrival", 0, 1, 3), heading("Dock", 2, 2, 1))),
      Right(List(heading("Night", 0, 1, 3)))
    )
  }

  it should "mark a missing source as unreadable and still read the rest" in {
    val dir     = TestTemp.directory("book-outline-missing")
    val present = write(dir, "02.md", "# Night\nfour\n")
    val project = ManuscriptProject(dir, List(dir.resolve("01.md"), present))

    val book = BookOutlineReader.read(project, None).unsafeRunSync()

    book.sources.map(_.headings.isLeft) shouldBe Vector(true, false)
  }

  it should "mark a source larger than the cap as unreadable without reading it" in {
    val dir     = TestTemp.directory("book-outline-large")
    val large   = write(dir, "01.md", "# Big\n" + ("word " * 1000))
    val project = ManuscriptProject(dir, List(large))

    BookOutlineReader.read(project, None, maxBytes = 1024).unsafeRunSync().sources.head.headings shouldBe
      Left(BookSource.TooLarge)
  }

  it should "keep a source unchanged on disk since the last read, and read one that changed" in {
    val dir     = TestTemp.directory("book-outline-reuse")
    val kept    = write(dir, "01.md", "# Arrival\none\n")
    val edited  = write(dir, "02.md", "# Night\ntwo\n")
    val project = ManuscriptProject(dir, List(kept, edited))
    val before  = BookOutlineReader.read(project, None).unsafeRunSync()
    val _       = write(dir, "02.md", "# Night\ntwo three four five\n")

    val after = BookOutlineReader.read(project, Some(before)).unsafeRunSync()

    after.sources.head should be theSameInstanceAs before.sources.head
    after.sources(1).headings shouldBe Right(List(heading("Night", 0, 1, 4)))
  }

  "A book's word count" should "count every word of each source, headings and text before the first heading included" in {
    val dir     = TestTemp.directory("book-outline-words")
    val first   = write(dir, "01.md", "Epigraph line\n# Arrival\none two\n## Dock\nthree\n")
    val second  = write(dir, "02.md", "# Night\nfour five six\n")
    val project = ManuscriptProject(dir, List(first, second))

    BookOutlineReader.read(project, None).unsafeRunSync().sources.map(_.words) shouldBe Vector(Some(7), Some(4))
  }

  it should "count nothing for a source it could not read" in {
    val dir     = TestTemp.directory("book-outline-words-missing")
    val project = ManuscriptProject(dir, List(dir.resolve("01.md")))

    BookOutlineReader.read(project, None).unsafeRunSync().sources.map(_.words) shouldBe Vector(None)
  }

  it should "carry the project's goals" in {
    val dir = TestTemp.directory("book-outline-goal")
    val project =
      ManuscriptProject(dir, List(write(dir, "01.md", "# One\n")), goal = Some(90000), dailyGoal = Some(1500))
    val book = BookOutlineReader.read(project, None).unsafeRunSync()

    (book.goal, book.dailyGoal) shouldBe (Some(90000), Some(1500))
  }
