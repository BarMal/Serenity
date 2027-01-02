package com.serenity.app

import cats.effect.std.Dispatcher
import cats.effect.{IO, Resource}
import com.serenity.ui.animation.{AnimationClock, PanelMove}
import com.serenity.ui.display.RefreshRate

/** What a painter asks of the clock that plays a panel's moves, without waiting for it. */
trait PanelClock:

  /** Plays `move` from the pose on screen, or from its own start when nothing is playing. */
  def play(move: PanelMove): Unit

  def stop(): Unit

object PanelClock:

  /** A clock that poses the panel of `animator`. */
  def posing(
    animator: PanelAnimator,
    refresh: IO[RefreshRate],
    report: String => Unit
  ): Resource[IO, PanelClock] =
    for
      dispatcher <- Dispatcher.sequential[IO]
      clock <- AnimationClock.resource(
        refresh,
        animator.onPose,
        error => IO(report(s"a panel's animation ended early: $error")) *> animator.skipToEnd
      )
    yield over(clock, effect => dispatcher.unsafeRunAndForget(effect))

  def over(clock: AnimationClock, run: IO[Unit] => Unit): PanelClock = new PanelClock:
    def play(move: PanelMove): Unit =
      run(clock.retarget(move.to, move.duration, whenIdle = move.from, fadeShare = move.fadeShare))
    def stop(): Unit = run(clock.cancel)
