package com.serenity.ui.sdl

import com.serenity.diagnostics.FrameTimings
import com.serenity.input.PendingInput

/** Times inputs from the moment SDL stamped them. SDL's clock is read beside the timings' own as each batch is taken,
  * rather than once: the two may run at slightly different speeds, and a session is long. A keystroke's wait before the
  * input loop takes it, in the compositor's hop, SDL's queue and the pump, is therefore its `edt_to_enqueue`.
  */
final class SdlInputTimings(timings: FrameTimings, sdlNanos: () => Long):

  /** SDL's clock now, for an input that has no event of SDL's to take a stamp from. */
  def now: Long = sdlNanos()

  def taken(inputs: Vector[SdlInputTimings.Sent]): Unit =
    inputs.headOption.filter(_ => timings.isEnabled || timings.keyLatency.isEnabled).foreach { oldest =>
      val now  = sdlNanos()
      val keys = inputs.filter(_.isKey)
      timings.inputArrived(now - oldest.atNanos)
      keys.foreach { key =>
        timings.keyLatency.keySent(now - key.atNanos)
        timings.keyLatency.keyEnqueued()
      }
      timings.keyLatency.keysDequeued(keys.size)
    }

object SdlInputTimings:

  /** An input and the time of the event it came from, on SDL's clock. */
  final case class Sent(input: PendingInput, atNanos: Long):

    def isKey: Boolean = input match
      case PendingInput.Keystroke(_) => true
      case PendingInput.Ready(_)     => false
