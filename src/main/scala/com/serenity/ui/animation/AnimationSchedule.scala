package com.serenity.ui.animation

import scala.concurrent.duration.*

import com.serenity.ui.display.RefreshRate

/** When a transition's frames fall, as a pure function of its start, like the caret's blink: tick `n` is due `n` frame
  * intervals in, on absolute deadlines, and the last tick falls on the transition's end so its last pose is always
  * shown. A frame that runs late skips to the newest tick due rather than catching up on the ones it missed.
  */
object AnimationSchedule:

  def frameInterval(refresh: RefreshRate): FiniteDuration = math.max(1L, math.round(1e9 / refresh.hz)).nanos

  /** The last tick: the first whose time reaches `duration`, and 0 for a transition that takes no time. */
  def lastTick(interval: FiniteDuration, duration: FiniteDuration): Long =
    if duration <= Duration.Zero then 0L else (duration.toNanos + interval.toNanos - 1) / interval.toNanos

  /** When tick `tick` falls, counted from the transition's start. */
  def timeOf(tick: Long, interval: FiniteDuration, duration: FiniteDuration): FiniteDuration =
    (interval * tick).min(duration.max(Duration.Zero))

  /** The newest tick due `elapsed` into the transition. */
  def tickAt(elapsed: FiniteDuration, interval: FiniteDuration, duration: FiniteDuration): Long =
    if elapsed >= duration then lastTick(interval, duration)
    else math.max(0L, elapsed.toNanos / interval.toNanos)
