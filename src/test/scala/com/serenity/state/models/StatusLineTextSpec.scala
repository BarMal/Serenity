package com.serenity.state.models

import cats.data.NonEmptyList
import com.serenity.config.StatusSegment
import com.serenity.lsp.config.LanguageId
import com.serenity.lsp.model.LspProgressTask
import com.serenity.rope.Balance
import com.serenity.testkit.TestPaths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class StatusLineTextSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(0)

  private def stateWith(text: String, wordGoal: Option[Int]): AppState =
    val buffer = Buffer.fromString(bufferId, text)
    val base   = AppState.initial.copy(persisted = AppState.initial.persisted.copy(buffers = Map(bufferId -> buffer)))
    base.copy(persisted = base.persisted.copy(config = base.persisted.config.withWordGoal(wordGoal)))

  "WordGoal" should "report no goal when none is configured" in {
    val state = stateWith("one two three", wordGoal = None)

    StatusLineText.render(state, List(StatusSegment.WordGoal)) shouldBe Some("No word goal set")
  }

  it should "show progress toward the configured goal" in {
    val state = stateWith("one two three", wordGoal = Some(10))

    StatusLineText.render(state, List(StatusSegment.WordGoal)) shouldBe Some("3 / 10 words (30%)")
  }

  it should "cap displayed progress at 100% once the goal is met or exceeded" in {
    val state = stateWith("one two three four five", wordGoal = Some(3))

    StatusLineText.render(state, List(StatusSegment.WordGoal)) shouldBe Some("5 / 3 words (100%)")
  }

  it should "count a spaceless Chinese sentence one word per character toward the goal" in {
    val state = stateWith("我们今天去公园", wordGoal = Some(10))

    StatusLineText.render(state, List(StatusSegment.WordGoal)) shouldBe Some("7 / 10 words (70%)")
  }

  private def inBook(text: String, bookGoal: Option[Int], wordGoal: Option[Int]): AppState =
    val folder  = TestPaths.absolute("books/night")
    val chapter = Buffer.fromString(bufferId, text)
    val named   = chapter.copy(document = chapter.document.copy(filePath = Some(folder.resolve("01.md"))))
    val book = BookOutline(
      folder,
      Vector(
        BookSource(folder.resolve("01.md"), None, Right(Nil), words = Some(0)),
        BookSource(folder.resolve("02.md"), None, Right(Nil), words = Some(84207))
      ),
      goal = bookGoal
    )
    val base = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(buffers = Map(bufferId -> named)),
      runtime = AppState.initial.runtime.copy(bookOutline = Some(book))
    )
    base.copy(persisted = base.persisted.copy(config = base.persisted.config.withWordGoal(wordGoal)))

  it should "show the whole book's progress toward the book's goal in one of its sources" in {
    val state = inBook("one two three", bookGoal = Some(120000), wordGoal = Some(10))

    StatusLineText.render(state, List(StatusSegment.WordGoal)) shouldBe Some("84,210 / 120,000 words (70%)")
  }

  it should "hold the book to the configured goal when the book sets none" in {
    val state = inBook("one two three", bookGoal = None, wordGoal = Some(100000))

    StatusLineText.render(state, List(StatusSegment.WordGoal)) shouldBe Some("84,210 / 100,000 words (84%)")
  }

  it should "give the book's count when no goal is set anywhere" in {
    val state = inBook("one two three", bookGoal = None, wordGoal = None)

    StatusLineText.render(state, List(StatusSegment.WordGoal)) shouldBe Some("84,210 words in the book, no goal set")
  }

  it should "say how many of the book's files it could not count" in {
    val base = inBook("one two three", bookGoal = Some(120000), wordGoal = None)
    val book = base.runtime.bookOutline.map(outline =>
      outline.copy(sources =
        outline.sources :+ BookSource(TestPaths.absolute("books/night/03.md"), None, Left(BookSource.TooLarge))
      )
    )
    val state = base.copy(runtime = base.runtime.copy(bookOutline = book))

    StatusLineText.render(state, List(StatusSegment.WordGoal)) shouldBe
      Some("84,210 / 120,000 words (70%), 1 file not counted")
  }

  private def today(text: String, tally: Option[DayTally], dailyGoal: Option[Int] = None): AppState =
    val path    = TestPaths.absolute("books/night/01.md")
    val chapter = Buffer.fromString(bufferId, text)
    val named   = chapter.copy(document = chapter.document.copy(filePath = Some(path)))
    val book    = BookOutline(path.getParent, Vector(BookSource(path, None, Right(Nil))), dailyGoal = dailyGoal)
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> named),
        writingDays = tally.map(path.getParent.toString -> _).toMap
      ),
      runtime = AppState.initial.runtime.copy(bookOutline = Some(book))
    )

  private val dayStartedAt = DayTally(java.time.LocalDate.of(2026, 12, 30), 2, 2, 0, 0L)

  "WordsToday" should "show the words written since the day's tally started" in {
    StatusLineText.render(today("one two three four five", Some(dayStartedAt)), List(StatusSegment.WordsToday)) shouldBe
      Some("+3 today")
  }

  it should "show a net loss as a negative count" in {
    StatusLineText.render(today("one", Some(dayStartedAt)), List(StatusSegment.WordsToday)) shouldBe Some("-1 today")
  }

  it should "show progress toward the book's daily goal" in {
    val state = today("one two three four five", Some(dayStartedAt), dailyGoal = Some(1500))

    StatusLineText.render(state, List(StatusSegment.WordsToday)) shouldBe Some("+3 / 1,500 today")
  }

  it should "read nothing written yet before the day's first count" in {
    StatusLineText.render(today("one two", None), List(StatusSegment.WordsToday)) shouldBe Some("+0 today")
  }

  it should "ask for a save before it can count a document that has none" in {
    StatusLineText.render(stateWith("one two", wordGoal = None), List(StatusSegment.WordsToday)) shouldBe
      Some("Save to count today's words")
  }

  it should "be offered by its config key" in {
    StatusSegment.fromConfigKey("words_today") shouldBe Some(StatusSegment.WordsToday)
  }

  "Language" should "show the work its language server reports as running" in {
    val scalaBuffer = Buffer.fromString(bufferId, "object A")
    val withLanguage =
      scalaBuffer.copy(document = scalaBuffer.document.copy(language = Some(LanguageId.Scala)))
    val base =
      AppState.initial.copy(persisted = AppState.initial.persisted.copy(buffers = Map(bufferId -> withLanguage)))
    val indexing = LspProgressTask("index", "Indexing", None, Some(40))
    val state = base.copy(runtime =
      base.runtime.copy(languageService =
        base.runtime.languageService.copy(progress = Map(LanguageId.Scala -> List(indexing)))
      )
    )

    StatusLineText.render(base, List(StatusSegment.Language)) shouldBe Some("Scala")
    StatusLineText.render(state, List(StatusSegment.Language)) shouldBe Some("Scala (Indexing 40%)")
  }

  /** `Col` is the visual column: tab-expanded, with a wide character or an emoji cluster counted at its cells (#1967).
    */
  private def positionAt(text: String, line: Int, column: Int): Option[String] =
    val buffer = Buffer.fromString(bufferId, text)
    val placed = buffer.withCursorList(NonEmptyList.one(Cursor(CursorPosition(line, column))))
    val state  = AppState.initial.copy(persisted = AppState.initial.persisted.copy(buffers = Map(bufferId -> placed)))
    StatusLineText.render(state, List(StatusSegment.Position))

  "Position" should "count a plain line's columns as before" in {
    positionAt("hello", 0, 5) shouldBe Some("Line 1, Col 6")
  }

  it should "count a flag, four UTF-16 units, as the two cells it takes" in {
    positionAt("\ud83c\uddfa\ud83c\uddf8", 0, 4) shouldBe Some("Line 1, Col 3")
  }

  it should "count a base and its combining mark as the one cell they take" in {
    positionAt("e\u0301x", 0, 3) shouldBe Some("Line 1, Col 3")
  }

  it should "count a joined family as the two cells it takes" in {
    positionAt("\ud83d\udc68\u200d\ud83d\udc69\u200d\ud83d\udc67x", 0, 9) shouldBe Some("Line 1, Col 4")
  }

  it should "count a wide CJK character as two cells" in {
    positionAt("\u4f60\u597d", 0, 2) shouldBe Some("Line 1, Col 5")
  }

  it should "expand a tab to the next tab stop" in {
    val tab = IndentationSettings.DefaultTabSize
    positionAt("\tx", 0, 2) shouldBe Some(s"Line 1, Col ${tab + 2}")
    positionAt("ab\tc", 0, 4) shouldBe Some(s"Line 1, Col ${tab + 2}")
  }

  it should "read the line the cursor is on" in {
    positionAt("one\n\u4f60\u597d", 1, 1) shouldBe Some("Line 2, Col 3")
  }

  private def codeWithNoServer(language: LanguageId, highlighting: Boolean, tasks: List[LspProgressTask]): AppState =
    val plain   = Buffer.fromString(bufferId, "object A")
    val buffer  = plain.copy(document = plain.document.copy(language = Some(language)))
    val initial = AppState.initial
    val config  = initial.persisted.config.withSyntaxHighlighting(highlighting)
    val opened  = initial.copy(persisted = initial.persisted.copy(buffers = Map(bufferId -> buffer), config = config))
    val uri     = opened.runtime.bufferIndexMemos.uriFor(buffer)
    val services = LanguageServiceState(
      semanticTokensState = SemanticTokensState(unavailableUris = Set(uri)),
      progress = Map(language -> tasks)
    )
    opened.copy(runtime = opened.runtime.copy(languageService = services))

  private def languageOf(state: AppState): Option[String] =
    StatusLineText.render(state, List(StatusSegment.Language))

  it should "say when highlighting is on but no server colours the language" in {
    languageOf(codeWithNoServer(LanguageId.Scala, highlighting = true, Nil)) shouldBe Some("Scala (no highlighting)")
  }

  it should "show the server's work rather than the missing highlighting while it reports any" in {
    val indexing = LspProgressTask("index", "Indexing", None, Some(40))
    languageOf(codeWithNoServer(LanguageId.Scala, highlighting = true, List(indexing))) shouldBe
      Some("Scala (Indexing 40%)")
  }

  it should "name the language alone when highlighting is off" in {
    languageOf(codeWithNoServer(LanguageId.Scala, highlighting = false, Nil)) shouldBe Some("Scala")
  }

  it should "name Markdown alone, which the editor colours itself" in {
    languageOf(codeWithNoServer(LanguageId.Markdown, highlighting = true, Nil)) shouldBe Some("Markdown")
  }
