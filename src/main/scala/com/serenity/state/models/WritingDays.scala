package com.serenity.state.models

import java.time.{LocalDate, ZonedDateTime}

import scala.concurrent.duration.DurationInt

import com.serenity.config.{DayStartMode, WordsTodayCount}
import com.serenity.text.TextStatistics

/** One writing day's tally for a document or a book (#3225): its words when the day started, the words at the last
  * count, the growth summed across counts, and when that last count was taken.
  */
final case class DayTally(date: LocalDate, startWords: Int, lastSeen: Int, added: Int, lastSeenAtMillis: Long)

/** The words written today: a tally kept per book, for a book's source, or per document otherwise, moved only at the
  * counts [[checkpointed]] takes so nothing is done on a keystroke. A net count is read live against the day's start.
  */
object WritingDays:

  /** What the active document's tally is kept under: its book's folder, or its own path; none until it is saved. */
  def keyOf(state: AppState): Option[String] =
    BookProgress
      .of(state)
      .flatMap(_ => state.runtime.bookOutline.map(_.confDir.toString))
      .orElse(state.activeBuffer.flatMap(_.document.filePath).map(_.toAbsolutePath.normalize.toString))

  /** The words today's count is taken of: the whole book's for one of its sources, else the active document's. */
  def wordsNow(state: AppState): Option[Int] =
    BookProgress
      .of(state)
      .map(_.words)
      .orElse(state.activeBuffer.map(buffer => TextStatistics.of(buffer.document.content).wordCount))

  /** `state` with the active document's tally moved to a count taken `at`, starting a new day first if one has begun.
    */
  def checkpointed(state: AppState, at: ZonedDateTime): AppState =
    (keyOf(state), wordsNow(state)) match
      case (Some(key), Some(words)) =>
        val config = state.persisted.config.documentConfig
        val current =
          state.persisted.writingDays.get(key).filterNot(newDay(_, at, config.dayStart, config.dayStartIdleHours))
        val day = current.getOrElse(started(state.persisted.writingDays.get(key), words, at))
        val counted = day.copy(
          lastSeen = words,
          added = day.added + math.max(0, words - day.lastSeen),
          lastSeenAtMillis = at.toInstant.toEpochMilli
        )
        state.copy(persisted = state.persisted.copy(writingDays = state.persisted.writingDays.updated(key, counted)))
      case _ => state

  /** The words written today in the active document or book, counted as the config asks; `None` until it is saved, and
    * nothing written yet before the day's first count.
    */
  def today(state: AppState): Option[Int] =
    for
      key   <- keyOf(state)
      words <- wordsNow(state)
    yield state.persisted.writingDays
      .get(key)
      .fold(0)(tally =>
        state.persisted.config.documentConfig.wordsToday match
          case WordsTodayCount.Net   => words - tally.startWords
          case WordsTodayCount.Added => tally.added + math.max(0, words - tally.lastSeen)
      )

  // A new day starts from the last count of the one before, so words typed across the boundary are not lost.
  private def started(previous: Option[DayTally], words: Int, at: ZonedDateTime): DayTally =
    val from = previous.fold(words)(_.lastSeen)
    DayTally(at.toLocalDate, from, from, 0, at.toInstant.toEpochMilli)

  private def newDay(tally: DayTally, at: ZonedDateTime, mode: DayStartMode, idleHours: Int): Boolean =
    mode match
      case DayStartMode.Midnight => tally.date != at.toLocalDate
      case DayStartMode.Idle     => at.toInstant.toEpochMilli - tally.lastSeenAtMillis >= idleHours.hours.toMillis
