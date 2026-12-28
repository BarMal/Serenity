package com.serenity.state.manager

import java.util.concurrent.atomic.AtomicInteger

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.config.{AppConfig, SpellCheckConfig}
import com.serenity.rope.{Balance, Rope}
import com.serenity.spellcheck.IncrementalSpellFixture
import com.serenity.state.models.*
import com.serenity.testkit.{AwaitCondition, ReleasesStateManagers}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** The start page has no prose, and parsing a dictionary for it held the first frame (#2422): the dictionary is loaded
  * when there is first something to check, and that text is then checked as if it had been loaded all along.
  */
class StateManagerDictionaryLazyLoadSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val spellCheckOn = AppConfig.default.withSpellCheck(SpellCheckConfig(enabled = true))

  private val nothingToCheck: AppState = AppState.empty(spellCheckOn)

  private val prose: AppState =
    val initial = AppState.initial
    val buffer  = initial.persisted.buffers(BufferId(0))
    initial.copy(persisted =
      initial.persisted.copy(
        config = spellCheckOn,
        buffers = initial.persisted.buffers.updated(
          BufferId(0),
          buffer.copy(document = buffer.document.copy(content = Rope("the cat sat zzzz")))
        )
      )
    )

  private def flaggedCount(operations: StateManagerOperationBoundary): IO[Int] =
    operations.modelCommit.currentState.map(
      _.runtime.languageService.diagnosticsState.diagnostics.values.map(_.size).sum
    )

  private def counting(loads: AtomicInteger) = (_: SpellCheckConfig, _: com.serenity.spellcheck.DictionaryCache) =>
    loads.incrementAndGet()
    IncrementalSpellFixture.snapshot

  "Document analysis" should "not load a dictionary while no buffer has text to check" in {
    val loads = AtomicInteger(0)
    val program =
      for
        modelRef <- ModelViews.modelOf(nothingToCheck)
        operations <- acquire(
          StateManagerOperationBoundary.create(
            modelRef,
            NoOpLogger.impl[IO],
            loadDictionary = counting(loads)
          )
        )
        _ <- operations.modelCommit.commitState(nothingToCheck.copy(), nothingToCheck)
        _ <- operations.awaitEffects
        _ <- operations.shutdownEffects()
      yield loads.get

    program.unsafeRunSync() shouldBe 0
  }

  it should "load it once text to check arrives, and flag that text" in {
    val loads = AtomicInteger(0)
    val program =
      for
        modelRef <- ModelViews.modelOf(nothingToCheck)
        operations <- acquire(
          StateManagerOperationBoundary.create(
            modelRef,
            NoOpLogger.impl[IO],
            loadDictionary = counting(loads)
          )
        )
        _       <- operations.modelCommit.commitState(nothingToCheck.copy(), nothingToCheck)
        _       <- operations.awaitEffects
        _       <- operations.modelCommit.commitState(prose, nothingToCheck)
        flagged <- AwaitCondition.awaitValue(flaggedCount(operations))(_ == 1)
        _       <- operations.shutdownEffects()
      yield (loads.get, flagged)

    program.unsafeRunSync() shouldBe (1, 1)
  }
