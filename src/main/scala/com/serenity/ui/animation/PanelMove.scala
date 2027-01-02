package com.serenity.ui.animation

import scala.concurrent.duration.*

/** How a panel comes or goes: where to, over how long, and where from when it is not already moving. */
final case class PanelMove(to: AnimationPose, from: AnimationPose, duration: FiniteDuration, fadeShare: Float)

/** The gentle style of `docs/design-language.md`, Motion. */
object PanelMove:

  private val AppearTravelPx  = 14f
  private val LeaveTravelPx   = 7f
  private val ZoomedOut       = 0.985f
  private val AppearDuration  = 200.millis
  private val LeaveDuration   = 190.millis
  private val AppearFadeShare = 1f / 3f

  /** A panel rises into its place, readable long before it has settled there, growing slightly if it is to `zoom`. With
    * `reduced` motion it fades in where it stands, and takes the whole time to, as nothing else shows it is coming.
    */
  def appearing(zoom: Boolean, reduced: Boolean = false): PanelMove =
    if reduced then PanelMove(AnimationPose.Rest, Unseen, AppearDuration, fadeShare = 1f)
    else PanelMove(AnimationPose.Rest, away(AppearTravelPx, zoom), AppearDuration, AppearFadeShare)

  /** It goes the way it came, sooner and less far. */
  def leaving(zoom: Boolean, reduced: Boolean = false): PanelMove =
    val gone = if reduced then Unseen else away(LeaveTravelPx, zoom)
    PanelMove(gone, AnimationPose.Rest, LeaveDuration, fadeShare = 1f)

  private val Unseen = AnimationPose.Rest.copy(opacity = 0f)

  private def away(travelPx: Float, zoom: Boolean): AnimationPose =
    AnimationPose(0f, travelPx, if zoom then ZoomedOut else 1f, opacity = 0f)
