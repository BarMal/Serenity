package com.serenity.ui.animation

import scala.concurrent.duration.*

import cats.effect.std.Queue
import cats.effect.{IO, Ref, Resource}
import com.serenity.state.effects.DelayClock
import com.serenity.ui.display.RefreshRate
import fs2.concurrent.SignallingRef

/** Plays transitions a frame at a time into a sink: `Some(pose)` for each frame, then `None` once when the transition
  * ends, however it ends: played out, cancelled, the clock closed, or the sink failing. Each sink call runs to
  * completion before the next, so a slow present delays the next pose rather than queueing poses behind it, and the
  * next pose is the newest due. A transition started while another plays takes over from it without an end in between.
  *
  * Between transitions nothing waits on time: the clock does no work and wakes nothing until the next one starts.
  */
final class AnimationClock private (
    commands: Queue[IO, AnimationClock.Command],
    state: SignallingRef[IO, AnimationClock.State],
    onScreen: Ref[IO, Option[AnimationPose]]
):
  import AnimationClock.Command

  private def send(command: Command): IO[Unit] =
    state.update(current => current.copy(queued = current.queued + 1)) >> commands.offer(command)

  /** Plays `transition` from its first pose, taking over from any transition playing. */
  def start(transition: Transition): IO[Unit] = send(Command.Play(transition))

  /** Plays from the pose on screen to `to`: how a panel opening turns round to close without a jump. */
  def retarget(to: AnimationPose, duration: FiniteDuration, easing: Easing = Easing.EaseOutCubic): IO[Unit] =
    send(Command.Retarget(to, duration, easing))

  /** Ends the transition playing, if any, where it is. */
  def cancel: IO[Unit] = send(Command.Stop)

  /** The pose last shown: the one on screen while a transition plays, or the one the last transition rested at. */
  def current: IO[Option[AnimationPose]] = onScreen.get

  /** Waits until every transition asked for has ended and its end has been shown. */
  def awaitIdle: IO[Unit] = state.waitUntil(current => current.queued == 0 && !current.active).void

object AnimationClock:

  private enum Command:
    case Play(transition: Transition)
    case Retarget(to: AnimationPose, duration: FiniteDuration, easing: Easing)
    case Stop

  /** Commands sent but not yet taken, and whether a transition is between its first pose and its shown end. */
  final private case class State(queued: Int, active: Boolean)

  final private case class Playing(transition: Transition, startedAt: FiniteDuration)

  /** A clock ticking at `refresh`'s frame rate into `sink`, reporting a failing sink to `onFailure`. */
  def resource(
    refresh: RefreshRate,
    sink: Option[AnimationPose] => IO[Unit],
    onFailure: Throwable => IO[Unit],
    clock: DelayClock = DelayClock.real
  ): Resource[IO, AnimationClock] =
    val interval = AnimationSchedule.frameInterval(refresh)
    for
      commands <- Resource.eval(Queue.unbounded[IO, Command])
      state    <- Resource.eval(SignallingRef.of[IO, State](State(0, active = false)))
      onScreen <- Resource.eval(Ref.of[IO, Option[AnimationPose]](None))
      _        <- Driver(interval, sink, onFailure, clock, commands, state, onScreen).idle.background
    yield new AnimationClock(commands, state, onScreen)

  final private class Driver(
      interval: FiniteDuration,
      sink: Option[AnimationPose] => IO[Unit],
      onFailure: Throwable => IO[Unit],
      clock: DelayClock,
      commands: Queue[IO, Command],
      state: SignallingRef[IO, State],
      onScreen: Ref[IO, Option[AnimationPose]]
  ):

    private def taken(command: Command): IO[Unit] =
      state.update(current => State(current.queued - 1, active = current.active || command != Command.Stop))

    private def begin(command: Command, shown: Option[AnimationPose]): IO[Option[Playing]] =
      clock.now.map { now =>
        command match
          case Command.Play(transition) => Some(Playing(transition, now))
          case Command.Retarget(to, duration, easing) =>
            Some(Playing(Transition(shown.getOrElse(to), to, duration, easing), now))
          case Command.Stop => None
      }

    def idle: IO[Nothing] =
      commands.take.flatMap { command =>
        taken(command) >> onScreen.get.flatMap(begin(command, _)).flatMap(_.fold(IO.unit)(span))
      } >> idle

    /** Plays from `first` through any transitions that take over, then shows the end once. */
    private def span(first: Playing): IO[Unit] =
      val end =
        sink(None).handleErrorWith(onFailure) >> state.update(_.copy(active = false))

      def show(pose: AnimationPose): IO[Unit] = sink(Some(pose)) >> onScreen.set(Some(pose))

      def play(playing: Playing): IO[Unit] =
        val duration = playing.transition.duration
        val last     = AnimationSchedule.lastTick(interval, duration)
        for
          now <- clock.now
          tick = AnimationSchedule.tickAt(now - playing.startedAt, interval, duration)
          _ <- show(playing.transition.poseAt(AnimationSchedule.timeOf(tick, interval, duration)))
          _ <- IO.whenA(tick < last) {
            val due = playing.startedAt + AnimationSchedule.timeOf(tick + 1, interval, duration)
            IO.race(commands.take, clock.sleepUntil(due)).flatMap {
              case Right(_) => play(playing)
              case Left(command) =>
                taken(command) >> onScreen.get.flatMap(begin(command, _)).flatMap(_.fold(IO.unit)(play))
            }
          }
        yield ()

      play(first).handleErrorWith(onFailure).guarantee(end)
