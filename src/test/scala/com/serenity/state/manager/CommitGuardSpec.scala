package com.serenity.state.manager

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** A state write made off the dispatcher can overwrite an update posted meanwhile (#3240); the guard makes that a test
  * failure, and in a running app a warning, instead of a notice that silently never appears.
  */
class CommitGuardSpec extends AnyFlatSpec with Matchers:

  private val dispatcher = StateManagerDispatcher.create(NoOpLogger.impl[IO]).unsafeRunSync()

  "A strict commit guard" should "fail a commit made off the dispatcher" in {
    val guard = CommitGuard(dispatcher.onDispatcher, CommitGuard.Mode.Strict, NoOpLogger.impl[IO])

    a[CommitGuard.CommitOffDispatcher] should be thrownBy guard.check.unsafeRunSync()
  }

  it should "let a commit on the dispatcher through" in {
    val guard = CommitGuard(dispatcher.onDispatcher, CommitGuard.Mode.Strict, NoOpLogger.impl[IO])

    noException should be thrownBy dispatcher.submit(guard.check).unsafeRunSync()
  }

  "A warning commit guard" should "let a commit off the dispatcher through, so a running app never stops for it" in {
    val guard = CommitGuard(dispatcher.onDispatcher, CommitGuard.Mode.Warn, NoOpLogger.impl[IO])

    noException should be thrownBy (1 to 3).toList.traverse_(_ => guard.check).unsafeRunSync()
  }

  "The guard's mode" should "be strict under the test build and a warning anywhere else" in {
    CommitGuard.Mode.forProperties(Map("serenity.test.tempRoot" -> "/tmp/x")) shouldBe CommitGuard.Mode.Strict
    CommitGuard.Mode.forProperties(Map.empty) shouldBe CommitGuard.Mode.Warn
  }
