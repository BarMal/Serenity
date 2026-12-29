package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.IO
import com.serenity.config.AppConfig
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.models.{AppState, BufferId}
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A document just opened is first checked once a frame showing it is on screen, so the check does not share the
  * machine with the frame the writer is waiting for; with no frame it is checked when the analysis debounce would have
  * checked it anyway (#3225).
  */
class FirstSightAnalysisSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val opened: AppState =
    val enabled = AppState.initial.copy(persisted =
      AppState.initial.persisted.copy(config =
        AppState.initial.persisted.config
          .withSpellCheck(AppConfig.default.languageToolsConfig.spellCheck.copy(enabled = true))
      )
    )
    val buffer = enabled.persisted.buffers(BufferId(0))
    enabled.copy(persisted =
      enabled.persisted.copy(buffers =
        enabled.persisted.buffers
          .updated(BufferId(0), buffer.copy(document = buffer.document.copy(content = Rope("qzxvbnw"))))
      )
    )

  /** Whether the opened document carried its squiggle at each of `checks`, after `present` ran from the start. */
  private def checkedAt(
    checks: List[FiniteDuration],
    present: StateManagerOperationBoundary => IO[Unit]
  ): List[Boolean] =
    runVirtualOwning(
      for
        modelRef <- ModelViews.modelOf(opened)
        operations <- acquire(
          StateManagerOperationBoundary.create(modelRef, org.typelevel.log4cats.noop.NoOpLogger.impl[IO])
        )
        _          <- operations.scheduleDocumentAnalysis()
        presenting <- present(operations).start
        seen <- checks.foldLeft(IO.pure((Duration.Zero: FiniteDuration, List.empty[Boolean]))) { (acc, at) =>
          acc.flatMap { (now, found) =>
            IO.sleep(at - now) >> ModelViews
              .appRef(modelRef)
              .get
              .map(state => at -> (found :+ state.runtime.languageService.diagnosticsState.diagnostics.nonEmpty))
          }
        }
        _ <- presenting.cancel
      yield seen._2
    )

  "A document just opened" should "wait for a frame showing it before its first check" in {
    val commits = 0L
    checkedAt(List(40.millis, 120.millis), _.firstSight.presentation.presented(commits).delayBy(50.millis)) shouldBe
      List(false, true)
  }

  it should "be checked at the analysis debounce when no frame is presented" in {
    checkedAt(List(100.millis, 1.second), _ => IO.unit) shouldBe List(false, true)
  }

  it should "not be checked for a frame showing an earlier state than the one that opened it" in {
    runVirtualOwning(
      for
        modelRef <- ModelViews.modelOf(opened)
        _        <- modelRef.update(model => model.copy(commits = 4L))
        operations <- acquire(
          StateManagerOperationBoundary.create(modelRef, org.typelevel.log4cats.noop.NoOpLogger.impl[IO])
        )
        _     <- operations.scheduleDocumentAnalysis()
        _     <- operations.firstSight.presentation.presented(3L)
        _     <- IO.sleep(100.millis)
        state <- ModelViews.appRef(modelRef).get
      yield state.runtime.languageService.diagnosticsState.diagnostics
    ) shouldBe empty
  }
