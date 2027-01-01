package com.serenity.ui.animation

import scala.concurrent.duration.*

/** Where an animated panel is drawn relative to where it rests: `offsetX` and `offsetY` in logical pixels, `scale`
  * about the panel's centre, `opacity` from 0 (invisible) to 1. [[AnimationPose.Rest]] is the panel as it is drawn with
  * no animation.
  */
final case class AnimationPose(offsetX: Float, offsetY: Float, scale: Float, opacity: Float)

object AnimationPose:

  val Rest: AnimationPose = AnimationPose(0f, 0f, 1f, 1f)

  private def lerp(from: Float, to: Float, progress: Float): Float = from + (to - from) * progress

  /** The pose `progress` of the way from `from` to `to`, every part of it moving together. */
  def between(from: AnimationPose, to: AnimationPose, progress: Float): AnimationPose =
    AnimationPose(
      lerp(from.offsetX, to.offsetX, progress),
      lerp(from.offsetY, to.offsetY, progress),
      lerp(from.scale, to.scale, progress),
      lerp(from.opacity, to.opacity, progress)
    )

/** How far through its movement a transition is at each point of its time, both from 0 to 1. */
enum Easing:
  case Linear, EaseOutCubic

  def apply(time: Float): Float = this match
    case Linear       => time
    case EaseOutCubic => 1f - (1f - time) * (1f - time) * (1f - time)

/** A panel's movement from one pose to another over `duration`. */
final case class Transition(
    from: AnimationPose,
    to: AnimationPose,
    duration: FiniteDuration,
    easing: Easing = Easing.EaseOutCubic
):

  /** The pose `elapsed` into the transition: `from` at its start and exactly `to` from its end on. */
  def poseAt(elapsed: FiniteDuration): AnimationPose =
    if elapsed >= duration then to
    else AnimationPose.between(from, to, easing((elapsed.toNanos.toDouble / duration.toNanos).toFloat))
