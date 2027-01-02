package com.serenity.perf

import com.serenity.FramePixels
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{AppState, Damage}

/** The states over and over on one persisting image, each redrawing what changed since the one before. */
final private[perf] class SurfaceFrames(
    steps: List[AppState],
    damage: (AppState, AppState) => Damage,
    presents: Boolean = false
):
  private val frames = LaptopFrameBenchmarks.PersistingFrames(presents = presents)

  private val transitions: List[(AppState, Damage)] =
    (steps.lastOption.toList ++ steps).zip(steps).map((from, to) => to -> damage(from, to))

  def sameDocument: Boolean = steps.map(_.persisted).map(shown => (shown.buffers, shown.config)).distinct.sizeIs == 1

  private val remaining = Iterator.continually(transitions).flatten
  private val _         = steps.lastOption.foreach(frames.render(_, Damage.Everything))

  def next(): FramePixels =
    val (state, damage) = remaining.next()
    frames.render(state, damage)

private[perf] object SurfaceFrames:

  def changed(from: AppState, to: AppState)(using Balance): Damage =
    if from eq to then Damage.Nothing else DamageProducer.forTransition(from, to)
