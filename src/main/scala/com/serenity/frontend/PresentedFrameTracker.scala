package com.serenity.frontend

import java.util.concurrent.atomic.AtomicReference

import scala.annotation.tailrec

/** What a window's presented frames drew (#3225). The render loop records what each frame drew as it publishes it, and
  * the window's event thread reports how many published frames a presentation covered, so a presentation that lags its
  * publish, or arrives before the publish was recorded, still names what it showed.
  */
final class PresentedFrameTracker[A]:

  private val state = new AtomicReference(PresentedFrameTracker.State[A](Vector.empty, 0))

  /** Records that the window's `frame`th published frame drew `drawn`. What to report now when that frame is already on
    * screen.
    */
  def published(frame: Int, drawn: A): Option[A] =
    transition { current =>
      if frame <= current.shown then (current, Some(drawn))
      else (current.copy(pending = current.pending.filterNot(_._1 == frame) :+ (frame -> drawn)), None)
    }

  /** Records that a presentation showed the first `frames` published frames. What the newest of them not reported yet
    * drew.
    */
  def shown(frames: Int): Option[A] =
    transition { current =>
      val (due, pending) = current.pending.partition(_._1 <= frames)
      (PresentedFrameTracker.State(pending, current.shown.max(frames)), due.lastOption.map(_._2))
    }

  @tailrec
  private def transition[B](step: PresentedFrameTracker.State[A] => (PresentedFrameTracker.State[A], B)): B =
    val current       = state.get
    val (next, value) = step(current)
    if state.compareAndSet(current, next) then value else transition(step)

object PresentedFrameTracker:

  final private case class State[A](pending: Vector[(Int, A)], shown: Int)
