package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** Quitting runs the effects shutdown once, whichever callers ask for it and whichever of them are cancelled while they
  * do (#3133): a caller cancelled after claiming the shutdown but before starting it used to leave it claimed and never
  * run, and every later caller waited for it for ever.
  */
class StateManagerShutdownCancellationSpec extends AnyFlatSpec with Matchers:

  private def boundary: IO[StateManagerOperationBoundary] =
    ModelViews.modelOf(AppState.empty).flatMap(StateManagerOperationBoundary.create(_, NoOpLogger.impl[IO]))

  "the effects shutdown" should "finish while most of many concurrent callers are cancelled" in {
    // An idle manager shuts down in milliseconds; a second is a hang, not a slow runner.
    val hung = (1 to 100).count { _ =>
      val program = for
        operations <- boundary
        doomed     <- (1 to 7).toList.traverse(_ => operations.shutdownEffects().start)
        _          <- doomed.traverse_(_.cancel)
        last       <- operations.shutdownEffects().timeout(1.second).attempt
      yield last.isLeft
      program.unsafeRunSync()
    }
    hung shouldBe 0
  }
