package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.state.effects.{Lane, LaneKey, LanePolicy}
import com.serenity.state.models.AppState
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

class StateManagerLaneReleaseSpec extends AnyFlatSpec with Matchers:

  private val sequential: Lane.Keyed = Lane.Keyed(LaneKey.Search, LanePolicy.Sequential)

  // Outlives the persistence drain's grace period, so only releasing the lanes can stop it.
  "the effects shutdown" should "cancel a lane job still running once it has finished" in {
    val program = ModelViews.modelOf(AppState.empty).flatMap { model =>
      StateManagerOperationBoundary.create(model, NoOpLogger.impl[IO]).use { operations =>
        for
          started   <- IO.deferred[Unit]
          cancelled <- IO.deferred[Unit]
          _ <- operations.submitEffect(
            sequential,
            (started.complete(()) >> IO.never).onCancel(cancelled.complete(()).void)
          )
          _       <- started.get.timeout(10.seconds)
          _       <- operations.shutdownEffects().timeout(30.seconds)
          stopped <- cancelled.tryGet
        yield stopped.isDefined
      }
    }
    program.unsafeRunSync() shouldBe true
  }
