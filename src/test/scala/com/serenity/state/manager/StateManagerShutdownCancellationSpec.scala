package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.state.models.*
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** Quitting runs the effects shutdown once, whichever callers ask for it and whichever of them are cancelled while they
  * do (#3133): a caller cancelled after claiming the shutdown but before starting it used to leave it claimed and never
  * run, and every later caller waited for it for ever.
  */
class StateManagerShutdownCancellationSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private def boundary: IO[StateManagerOperationBoundary] =
    ModelViews
      .modelOf(AppState.empty)
      .flatMap(model => acquire(StateManagerOperationBoundary.create(model, NoOpLogger.impl[IO])))

  "the effects shutdown" should "finish while most of many concurrent callers are cancelled" in {
    // The bug is a hang for ever, so the bound only has to be finite; it is generous so a loaded runner cannot trip
    // it, and the search stops at the first hang so a regression fails well inside the test-hang bound.
    val firstHungRound = (1 to 100).find { _ =>
      val program = for
        operations <- boundary
        doomed     <- (1 to 7).toList.traverse(_ => operations.shutdownEffects().start)
        _          <- doomed.traverse_(_.cancel)
        last       <- operations.shutdownEffects().timeout(30.seconds).attempt
      yield last.isLeft
      program.unsafeRunSync()
    }
    firstHungRound shouldBe None
  }

  // The runtime's loops stop once the effects have shut down; waiting for that must not ask for it, or every loop that
  // gave up waiting would be one more caller racing to start it.
  "waiting for the effects shutdown" should "not start it" in {
    val program = for
      operations <- boundary
      early      <- operations.awaitEffectsShutDown.timeout(300.millis).attempt
      _          <- operations.shutdownEffects()
      late       <- operations.awaitEffectsShutDown.timeout(10.seconds).attempt
    yield (early.isLeft, late.isRight)
    program.unsafeRunSync() shouldBe (true, true)
  }
