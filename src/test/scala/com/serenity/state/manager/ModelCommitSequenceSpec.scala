package com.serenity.state.manager

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.TestTemp
import com.serenity.keystroke.events.{InsertChar, ResizeEvent}
import com.serenity.rope.Balance
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}

/** The committed model counts its commits (#3039), so that the key latency trace can tell which keystrokes a frame's
  * read of the model includes by what it read, not by when the stamps came.
  */
class ModelCommitSequenceSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = NoOpFactory[IO]

  private def counted(use: StateManager => IO[List[Long]]): List[Long] =
    acquire(
      StateManager
        .apply(
          NoOpLogger[IO],
          sessionRootOverride = Some(TestTemp.directory("serenity-commit-sequence-spec")),
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
    )
      .flatMap(manager => manager.applyEvent(ResizeEvent(ViewportSize(80, 24))) *> use(manager))
      .unsafeRunSync()

  "The committed model" should "count every commit, one more for each event that changes it" in {
    val seen = counted(manager =>
      "typed".toList.traverse(char => manager.applyEvent(InsertChar(char)) *> manager.getModel.map(_.commits))
    )
    seen.zip(seen.drop(1)).foreach((earlier, later) => later shouldBe earlier + 1)
    seen.headOption.getOrElse(0L) should be > 0L
  }
