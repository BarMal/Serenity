package com.serenity.app

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}

import cats.effect.std.Dispatcher
import cats.effect.{IO, Resource}
import com.serenity.ui.theme.appearance.OsMotionDetector

/** Whether the system asks for less motion, as it last answered. The first look asks it, and the first after the window
  * is come back to, where the setting can have been changed: without waiting, as a frame is being painted. A window
  * that never looks never asks.
  */
final class SystemMotion(detector: OsMotionDetector, run: IO[Unit] => Unit):

  private val answer  = new AtomicReference(false)
  private val unasked = new AtomicBoolean(true)

  def reduces: Boolean =
    if unasked.getAndSet(false) then run(detector.reduces.map(answer.set))
    answer.get

  def askAgain(): Unit = unasked.set(true)

object SystemMotion:

  def resource(detector: OsMotionDetector): Resource[IO, SystemMotion] =
    Dispatcher
      .sequential[IO](await = false)
      .map(dispatcher => SystemMotion(detector, effect => dispatcher.unsafeRunAndForget(effect)))
