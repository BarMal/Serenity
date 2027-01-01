package com.serenity.state.models

import java.nio.file.Path
import java.time.{LocalDate, ZoneOffset, ZonedDateTime}

import com.serenity.config.AppConfigOps.*
import com.serenity.config.{DayStartMode, WordsTodayCount}
import com.serenity.rope.Balance
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The words written today (#3225): a tally per document, or per book, that starts with the day's first count, moves
  * only at checkpoints, and survives restarts in the session. Net counts cuts against it; added counts only growth.
  */
class WritingDaysSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val document    = Path.of("/notes/day.md")
  private val documentKey = document.toString

  private def at(day: Int, hour: Int): ZonedDateTime = ZonedDateTime.of(2026, 12, day, hour, 0, 0, 0, ZoneOffset.UTC)

  private def writing(
    text: String,
    tallies: Map[String, DayTally] = Map.empty,
    count: WordsTodayCount = WordsTodayCount.Net,
    dayStart: DayStartMode = DayStartMode.Midnight,
    idleHours: Int = 4
  ): AppState =
    val buffer = Buffer.fromString(BufferId(0), text)
    val named  = buffer.copy(document = buffer.document.copy(filePath = Some(document)))
    val config = AppState.initial.persisted.config
      .withWordsToday(count)
      .withDayStart(dayStart)
      .withDayStartIdleHours(idleHours)
    AppState.initial.copy(persisted =
      AppState.initial.persisted.copy(buffers = Map(BufferId(0) -> named), config = config, writingDays = tallies)
    )

  private def words(n: Int): String = List.fill(n)("word").mkString(" ")

  private def typed(state: AppState, text: String): AppState =
    val buffer = state.persisted.buffers(BufferId(0))
    val edited = Buffer.fromString(BufferId(0), text)
    state.copy(persisted =
      state.persisted.copy(buffers =
        Map(BufferId(0) -> buffer.copy(document = edited.document.copy(filePath = buffer.document.filePath)))
      )
    )

  "The first checkpoint of a day" should "start the tally at the words already there" in {
    val state = WritingDays.checkpointed(writing(words(500)), at(30, 9))

    state.persisted.writingDays.get(documentKey) shouldBe Some(
      DayTally(LocalDate.of(2026, 12, 30), 500, 500, 0, at(30, 9).toInstant.toEpochMilli)
    )
    WritingDays.today(state) shouldBe Some(0)
  }

  "A net count" should "follow the live text, with no checkpoint needed" in {
    val started = WritingDays.checkpointed(writing(words(500)), at(30, 9))

    WritingDays.today(typed(started, words(620))) shouldBe Some(120)
  }

  it should "go below nothing when more is cut than written" in {
    val started = WritingDays.checkpointed(writing(words(500)), at(30, 9))

    WritingDays.today(typed(started, words(470))) shouldBe Some(-30)
  }

  "An added count" should "sum only the growth seen between checkpoints, and the live growth since the last" in {
    val started = WritingDays.checkpointed(writing(words(100), count = WordsTodayCount.Added), at(30, 9))
    val grown   = WritingDays.checkpointed(typed(started, words(150)), at(30, 10))
    val cut     = WritingDays.checkpointed(typed(grown, words(120)), at(30, 11))

    WritingDays.today(typed(cut, words(130))) shouldBe Some(60)
  }

  "A new day" should "start at midnight from the last count seen the day before" in {
    val yesterday = DayTally(LocalDate.of(2026, 12, 29), 300, 500, 200, at(29, 23).toInstant.toEpochMilli)
    val state     = WritingDays.checkpointed(writing(words(520), Map(documentKey -> yesterday)), at(30, 0))

    state.persisted.writingDays.get(documentKey).map(tally => (tally.date, tally.startWords, tally.added)) shouldBe
      Some((LocalDate.of(2026, 12, 30), 500, 20))
    WritingDays.today(state) shouldBe Some(20)
  }

  it should "start after the configured idle gap, rather than at midnight, when asked to" in {
    val evening = DayTally(LocalDate.of(2026, 12, 29), 300, 500, 200, at(29, 22).toInstant.toEpochMilli)
    val past    = writing(words(510), Map(documentKey -> evening), dayStart = DayStartMode.Idle, idleHours = 4)

    WritingDays.checkpointed(past, at(30, 1)).persisted.writingDays.get(documentKey).map(_.startWords) shouldBe Some(
      300
    )
    WritingDays.checkpointed(past, at(30, 3)).persisted.writingDays.get(documentKey).map(_.startWords) shouldBe Some(
      500
    )
  }

  "The tally" should "be kept per book for a book's source, and per document otherwise" in {
    val folder  = Path.of("/books/night")
    val chapter = folder.resolve("01.md")
    val base    = writing(words(3))
    val buffer  = base.persisted.buffers(BufferId(0))
    val inBook = base.copy(
      persisted = base.persisted
        .copy(buffers = Map(BufferId(0) -> buffer.copy(document = buffer.document.copy(filePath = Some(chapter))))),
      runtime = base.runtime.copy(bookOutline =
        Some(BookOutline(folder, Vector(BookSource(chapter, None, Right(Nil), words = Some(3)))))
      )
    )

    WritingDays.keyOf(inBook) shouldBe Some(folder.toString)
    WritingDays.keyOf(base) shouldBe Some(documentKey)
  }

  it should "not be kept for a document that has never been saved" in {
    val untitled = AppState.initial.copy(persisted =
      AppState.initial.persisted.copy(buffers = Map(BufferId(0) -> Buffer.fromString(BufferId(0), "draft words")))
    )

    WritingDays.checkpointed(untitled, at(30, 9)).persisted.writingDays shouldBe empty
    WritingDays.today(untitled) shouldBe None
  }

end WritingDaysSpec
