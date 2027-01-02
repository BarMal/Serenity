package com.serenity.state.manager

import scala.concurrent.duration.*

import com.serenity.state.effects.{Lane, LaneKey, LanePolicy}
import com.serenity.state.models.BufferId

/** A lane's work that waits out `delay` after the latest request before it runs, or `maxWait` after the first. */
final private[manager] case class DebouncedEffect(
    lane: Lane.Keyed,
    delay: FiniteDuration,
    maxWait: Option[FiniteDuration] = None
)

private[manager] object DebouncedEffects:

  private val MinimumAnalysisMaxWait = 1.second
  private val MaxWaitPerDebounce     = 4

  // Typing faster than the debounce must not postpone spell check for as long as it lasts (#1929); the bound grows
  // with a longer debounce so it never undercuts it.
  def documentAnalysis(delay: FiniteDuration): DebouncedEffect =
    DebouncedEffect(
      switchLatest(LaneKey.Analysis),
      delay,
      Some((delay * MaxWaitPerDebounce.toLong).max(MinimumAnalysisMaxWait))
    )

  def readout(rest: FiniteDuration): DebouncedEffect =
    DebouncedEffect(switchLatest(LaneKey.Readout), rest)

  // Typing that never pauses is still counted every few seconds, as the edit-idle session backup is (#3237).
  val WordsCountedNow: DebouncedEffect = DebouncedEffect(switchLatest(LaneKey.WordsToday), Duration.Zero)
  val WordsCountedAfterPause: DebouncedEffect =
    DebouncedEffect(switchLatest(LaneKey.WordsToday), 2.seconds, Some(5.seconds))

  def outlineRefresh(delay: FiniteDuration): DebouncedEffect =
    DebouncedEffect(switchLatest(LaneKey.OutlineRefresh), delay)

  val DocumentAnalysis: DebouncedEffect = documentAnalysis(150.millis)
  val FindSearch: DebouncedEffect       = DebouncedEffect(switchLatest(LaneKey.Search), 50.millis)

  /** Every match of a find query, once typing has paused `delay`; a key sooner starts the wait again. */
  def findSettle(delay: FiniteDuration): DebouncedEffect = DebouncedEffect(switchLatest(LaneKey.SearchSettled), delay)

  def editIdleSessionSave(idle: FiniteDuration, maxWait: Option[FiniteDuration]): DebouncedEffect =
    DebouncedEffect(switchLatest(LaneKey.EditIdleSessionSave), idle, maxWait)

  def autoSave(bufferId: BufferId, delay: FiniteDuration): DebouncedEffect =
    DebouncedEffect(switchLatest(LaneKey.AutoSaveDelay(bufferId)), delay)

  private def switchLatest(key: LaneKey): Lane.Keyed = Lane.Keyed(key, LanePolicy.SwitchLatest)
