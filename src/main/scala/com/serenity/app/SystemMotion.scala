package com.serenity.app

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}

import cats.effect.std.Dispatcher
import cats.effect.{IO, Resource}
import com.serenity.ui.theme.appearance.{OsMotion, OsMotionDetector}
import org.typelevel.log4cats.slf4j.Slf4jLogger

/** Whether the system asks for less motion, as it last answered. The first look asks it, and the first after the window
  * is come back to, where the setting can have been changed: without waiting, as a frame is being painted. A window
  * that never looks never asks. `tell` is given each answer that differs from the one before.
  */
final class SystemMotion(detector: OsMotionDetector, run: IO[Unit] => Unit, tell: OsMotion => IO[Unit]):

  private val answer  = new AtomicReference(Option.empty[OsMotion])
  private val unasked = new AtomicBoolean(true)

  def reduces: Boolean =
    if unasked.getAndSet(false) then run(detector.detect.flatMap(heard))
    answer.get.exists(_.reduces)

  def askAgain(): Unit = unasked.set(true)

  private def heard(now: OsMotion): IO[Unit] =
    IO(answer.getAndSet(Some(now))).flatMap(before => IO.unlessA(before.contains(now))(tell(now)))

object SystemMotion:

  def resource(detector: OsMotionDetector): Resource[IO, SystemMotion] =
    Dispatcher
      .sequential[IO](await = false)
      .map(dispatcher => SystemMotion(detector, effect => dispatcher.unsafeRunAndForget(effect), logged))

  private def logged(answer: OsMotion): IO[Unit] =
    Slf4jLogger.fromName[IO]("com.serenity.app.SystemMotion").flatMap(_.info(s"[MOTION] system=${answer.describe}"))
