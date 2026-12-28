package com.serenity.frontend

import java.util.concurrent.atomic.AtomicReference

import scala.annotation.tailrec

/** Which model a window's presented frames drew (#3225). The render loop records each frame's commits as it publishes
  * it, and the window's event thread reports how many published frames a presentation covered, so a presentation that
  * lags its publish, or arrives before the publish was recorded, still names the frame it showed.
  */
final class PresentedCommits:

  private val state = new AtomicReference(PresentedCommits.State(Vector.empty, 0))

  /** Records that the window's `frame`th published frame drew the model at `commits`. The commits to report now when
    * that frame is already on screen.
    */
  def published(frame: Int, commits: Long): Option[Long] =
    transition { current =>
      if frame <= current.shown then (current, Some(commits))
      else (current.copy(pending = current.pending.filterNot(_._1 == frame) :+ (frame -> commits)), None)
    }

  /** Records that a presentation showed the first `frames` published frames. The commits of the newest of them not
    * reported yet.
    */
  def shown(frames: Int): Option[Long] =
    transition { current =>
      val (due, pending) = current.pending.partition(_._1 <= frames)
      (PresentedCommits.State(pending, current.shown.max(frames)), due.map(_._2).maxOption)
    }

  @tailrec
  private def transition[A](step: PresentedCommits.State => (PresentedCommits.State, A)): A =
    val current       = state.get
    val (next, value) = step(current)
    if state.compareAndSet(current, next) then value else transition(step)

object PresentedCommits:

  def apply(): PresentedCommits = new PresentedCommits

  final private case class State(pending: Vector[(Int, Long)], shown: Int)
