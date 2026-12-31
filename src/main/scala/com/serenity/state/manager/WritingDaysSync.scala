package com.serenity.state.manager

import java.time.{ZoneId, ZonedDateTime}

import cats.effect.IO
import com.serenity.rope.Rope
import com.serenity.state.models.{AppState, WritingDays}

/** When today's count of words (#3225) is taken: at once on moving to another document, on saving it and when the book
  * is read again; after a pause in typing otherwise, so a keystroke only restarts a wait.
  */
private[manager] object WritingDaysSync:

  /** Whether the commit from `previous` to `committed` calls for a count at once. */
  def countDue(committed: AppState, previous: AppState): Boolean =
    WritingDays.keyOf(committed).isDefined && (
      WritingDays.keyOf(committed) != WritingDays.keyOf(previous) || activeSaved(committed, previous) ||
        (committed.runtime.bookOutline ne previous.runtime.bookOutline)
    )

  /** Whether the commit from `previous` to `committed` changed the text being counted, calling for a count once typing
    * pauses.
    */
  def pauseDue(committed: AppState, previous: AppState): Boolean =
    WritingDays.keyOf(committed).isDefined && ((contentOf(committed), contentOf(previous)) match
      case (Some(after), Some(before)) => after ne before
      case _                           => false)

  /** Submits the count the commit from `previous` to `committed` calls for, if any, posting it back through `post`. */
  def schedule(
    committed: AppState,
    previous: AppState,
    submitAfter: (DebouncedEffect, IO[Unit]) => IO[Unit],
    post: EffectResult => IO[Unit]
  ): IO[Unit] =
    def counted = wallClock.flatMap(at => post(EffectResult.WordsCounted(at)))
    if countDue(committed, previous) then submitAfter(DebouncedEffects.WordsCountedNow, counted)
    else if pauseDue(committed, previous) then submitAfter(DebouncedEffects.WordsCountedAfterPause, counted)
    else IO.unit

  // The writer's local time: a writing day starts at their midnight.
  private val wallClock: IO[ZonedDateTime] = IO.realTimeInstant.map(_.atZone(ZoneId.systemDefault))

  private def activeSaved(committed: AppState, previous: AppState): Boolean =
    (committed.activeBuffer, previous.activeBuffer) match
      case (Some(after), Some(before)) =>
        after.id == before.id && before.document.savedGeneration < after.document.savedGeneration
      case _ => false

  private def contentOf(state: AppState): Option[Rope] = state.activeBuffer.map(_.document.content)
