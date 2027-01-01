package com.serenity.ui.animation

import scala.concurrent.duration.*

import cats.effect.std.Queue
import cats.effect.{IO, Ref, Resource}
import cats.syntax.all.*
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

  /** Plays from the pose on screen to `to`: how a panel opening turns round to close without a jump. With nothing
    * playing, the panel is at rest, so it plays from `whenIdle`.
    */
  def retarget(
    to: AnimationPose,
    duration: FiniteDuration,
    easing: Easing = Easing.EaseOutCubic,
    whenIdle: AnimationPose = AnimationPose.Rest,
    fadeShare: Float = 1f
  ): IO[Unit] =
    send(Command.Retarget(Transition(whenIdle, to, duration, easing, fadeShare)))

  /** Ends the transition playing, if any, where it is. */
  def cancel: IO[Unit] = send(Command.Stop)

  /** The pose last shown: the one on screen while a transition plays, or the one the last transition rested at. */
  def current: IO[Option[AnimationPose]] = onScreen.get

  /** Waits until every transition asked for has ended and its end has been shown. */
  def awaitIdle: IO[Unit] = state.waitUntil(current => current.queued == 0 && !current.active).void

object AnimationClock:

  private enum Command:
    case Play(transition: Transition)

    /** `fromRest` with its start replaced by the pose on screen, if one is playing. */
    case Retarget(fromRest: Transition)
    case Stop

  /** Commands sent but not yet taken, and whether a transition is between its first pose and its shown end. */
  final private case class State(queued: Int, active: Boolean)

  final private case class Playing(transition: Transition, startedAt: FiniteDuration, interval: FiniteDuration)

  /** A clock ticking into `sink` at the frame rate `refresh` gives as each transition starts, reporting a failing sink
    * or refresh rate to `onFailure`.
    */
  def resource(
    refresh: IO[RefreshRate],
    sink: Option[AnimationPose] => IO[Unit],
    onFailure: Throwable => IO[Unit],
    clock: DelayClock = DelayClock.real
  ): Resource[IO, AnimationClock] =
    for
      commands <- Resource.eval(Queue.unbounded[IO, Command])
      state    <- Resource.eval(SignallingRef.of[IO, State](State(0, active = false)))
      onScreen <- Resource.eval(Ref.of[IO, Option[AnimationPose]](None))
      _        <- Driver(refresh, sink, onFailure, clock, commands, state, onScreen).idle.background
    yield new AnimationClock(commands, state, onScreen)

  final private class Driver(
      refresh: IO[RefreshRate],
      sink: Option[AnimationPose] => IO[Unit],
      onFailure: Throwable => IO[Unit],
      clock: DelayClock,
      commands: Queue[IO, Command],
      state: SignallingRef[IO, State],
      onScreen: Ref[IO, Option[AnimationPose]]
  ):

    private def taken(command: Command): IO[Unit] =
      state.update(current => State(current.queued - 1, active = current.active || command != Command.Stop))

    /** The rate to tick at. A display can fail to report it (a monitor being unplugged); the panel still animates. */
    private val tickRate: IO[RefreshRate] =
      refresh.handleErrorWith(error => onFailure(error).as(RefreshRate.Assumed60))

    /** The transition `command` starts: from `playingPose`, the pose on screen, when one plays. */
    private def begin(command: Command, playingPose: Option[AnimationPose]): IO[Option[Playing]] =
      (clock.now, tickRate).flatMapN { (now, rate) =>
        val interval = AnimationSchedule.frameInterval(rate)
        IO.pure(command match
          case Command.Play(transition) => Some(Playing(transition, now, interval))
          case Command.Retarget(fromRest) =>
            Some(Playing(fromRest.copy(from = playingPose.getOrElse(fromRest.from)), now, interval))
          case Command.Stop => None)
      }

    def idle: IO[Nothing] =
      commands.take.flatMap(command => taken(command) >> begin(command, None).flatMap(_.fold(IO.unit)(span))) >> idle

    /** The next command, once one is sent: `send` counts it before offering it, so the take waits at most for the
      * offer.
      */
    private def nextCommand: IO[Command] = commands.take.flatTap(taken)

    /** Plays from `first` through any transitions that take over, then shows the end once. */
    private def span(first: Playing): IO[Unit] =
      val end =
        sink(None).handleErrorWith(onFailure) >> state.update(_.copy(active = false))

      def show(pose: AnimationPose): IO[Unit] = sink(Some(pose)) >> onScreen.set(Some(pose))

      def play(playing: Playing): IO[Unit] =
        val duration = playing.transition.duration
        val interval = playing.interval
        val last     = AnimationSchedule.lastTick(interval, duration)
        for
          now <- clock.now
          tick = AnimationSchedule.tickAt(now - playing.startedAt, interval, duration)
          _ <- show(playing.transition.poseAt(AnimationSchedule.timeOf(tick, interval, duration)))
          _ <- IO.whenA(tick < last) {
            val due = playing.startedAt + AnimationSchedule.timeOf(tick + 1, interval, duration)
            // Only the wait races the frame: a command taken by the losing side of a race would be lost.
            IO.race(state.waitUntil(_.queued > 0), clock.sleepUntil(due)) >>
              state.get
                .map(_.queued > 0)
                .ifM(
                  (nextCommand, onScreen.get).flatMapN(begin).flatMap(_.fold(IO.unit)(play)),
                  play(playing)
                )
          }
        yield ()

      play(first).handleErrorWith(onFailure).guarantee(end)
