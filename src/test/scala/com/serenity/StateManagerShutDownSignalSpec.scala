package com.serenity

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the runtime's loops stop on: the quit confirmed and the effects shut down, asking for neither, so the loops
  * that are cancelled when they stop are never callers of the shutdown itself (#3133).
  */
class StateManagerShutDownSignalSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  "awaitShutDown" should "wait until a quit has shut the effects down" in {
    val lifecycle = createStateManager("StateManagerShutDownSignalSpec").runtimeLifecycle
    val program = for
      waiter <- lifecycle.awaitShutDown.start
      before <- waiter.join.timeout(300.millis).attempt
      _      <- lifecycle.forceQuit
      after  <- waiter.joinWithNever.timeout(30.seconds).attempt
    yield (before.isLeft, after.isRight)
    program.unsafeRunSync() shouldBe (true, true)
  }
