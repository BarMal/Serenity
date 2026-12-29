package com.serenity.state.manager

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

import cats.effect.IO
import com.serenity.rope.Balance
import com.serenity.state.models.AppState
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a layout-ahead asks to have started once a commit is on screen waits for the frame that shows it (#3225). */
class WorkOnceShownSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  /** How often the work had run at each of `checks`, when the commit at count 7 asked for it and `present` followed. */
  private def runsAt(checks: List[FiniteDuration], present: FramePresentation => IO[Unit]): List[Int] =
    val runs = AtomicReference(0)
    val asking = new WrapAhead:
      def after(state: AppState): Unit                            = ()
      override def onceShown(state: AppState): Option[() => Unit] = Some(() => runs.updateAndGet(_ + 1): Unit)
    runVirtualOwning(
      for
        modelRef <- ModelViews.modelOf(AppState.initial)
        _        <- modelRef.update(_.copy(commits = 7L))
        operations <- acquire(
          StateManagerOperationBoundary
            .create(modelRef, org.typelevel.log4cats.noop.NoOpLogger.impl[IO], wrapAhead = asking)
        )
        _          <- operations.afterCommit(AppState.initial, AppState.initial)
        presenting <- present(operations.firstSight.presentation).start
        seen <- checks.foldLeft(IO.pure((Duration.Zero: FiniteDuration, List.empty[Int]))) { (acc, at) =>
          acc.flatMap((now, found) => IO.sleep(at - now) >> IO(at -> (found :+ runs.get)))
        }
        _ <- presenting.cancel
      yield seen._2
    )

  "Work for a commit once it is shown" should "start when a frame showing that commit is presented" in {
    runsAt(List(10.millis, 30.millis), _.presented(7L).delayBy(20.millis)) shouldBe List(0, 1)
  }

  it should "not start for a frame showing an earlier commit" in {
    runsAt(List(30.millis), _.presented(6L).delayBy(20.millis)) shouldBe List(0)
  }

  it should "start after the pause that would have started it anyway when no frame is presented" in {
    runsAt(List(90.millis, 110.millis), _ => IO.unit) shouldBe List(0, 1)
  }
