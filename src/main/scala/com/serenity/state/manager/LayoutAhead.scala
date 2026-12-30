package com.serenity.state.manager

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.state.effects.{Lane, LaneKey, LanePolicy}
import com.serenity.state.models.AppState

/** Hands every commit to `wrapAhead`, and starts what it asks for once that commit is on screen. `submit` runs the wait
  * for that beside the dispatcher.
  */
final private[manager] class LayoutAhead(
    wrapAhead: WrapAhead,
    presentation: FramePresentation,
    model: => IO[Model],
    submit: (Lane.Keyed, IO[Unit]) => IO[Unit]
):

  private val PageShownLane: Lane.Keyed = Lane.Keyed(LaneKey.PageShown, LanePolicy.SwitchLatest)

  def after(committed: AppState): IO[Unit] =
    IO {
      wrapAhead.after(committed)
      wrapAhead.onceShown(committed)
    }.flatMap(_.traverse_(work => model.flatMap(shown => submit(PageShownLane, onceShown(shown, work)))))

  /** `work` once a frame showing `shown` is on screen, or once the pause that starts it anyway has passed. */
  private def onceShown(shown: Model, work: () => Unit): IO[Unit] =
    presentation.awaitPresented(shown.commits, ScenePrefetch.WarmingQuiet) >> IO(work())
