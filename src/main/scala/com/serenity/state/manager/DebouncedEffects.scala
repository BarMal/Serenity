package com.serenity.state.manager

import scala.concurrent.duration.*

import com.serenity.spellcheck.SpellChecker
import com.serenity.state.effects.{Lane, LaneKey, LanePolicy}
import com.serenity.state.models.{AppState, BufferId}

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

  /** [[documentAnalysis]] for `state`'s configured debounce, run at once when a document just opened awaits its first
    * check (#3225).
    */
  def documentAnalysisFor(state: AppState): DebouncedEffect =
    val debounced = documentAnalysis(state.persisted.config.analysisDebounce)
    if SpellChecker.awaitsFirstCheck(state) then debounced.copy(delay = Duration.Zero) else debounced

  def outlineRefresh(delay: FiniteDuration): DebouncedEffect =
    DebouncedEffect(switchLatest(LaneKey.OutlineRefresh), delay)

  val DocumentAnalysis: DebouncedEffect = documentAnalysis(150.millis)
  val FindSearch: DebouncedEffect       = DebouncedEffect(switchLatest(LaneKey.Search), 50.millis)

  def editIdleSessionSave(idle: FiniteDuration, maxWait: Option[FiniteDuration]): DebouncedEffect =
    DebouncedEffect(switchLatest(LaneKey.EditIdleSessionSave), idle, maxWait)

  def autoSave(bufferId: BufferId, delay: FiniteDuration): DebouncedEffect =
    DebouncedEffect(switchLatest(LaneKey.AutoSaveDelay(bufferId)), delay)

  private def switchLatest(key: LaneKey): Lane.Keyed = Lane.Keyed(key, LanePolicy.SwitchLatest)
