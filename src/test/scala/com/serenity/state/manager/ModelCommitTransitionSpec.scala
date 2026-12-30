package com.serenity.state.manager

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.undo.UndoState
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** A write that replaces the app state with one built from an earlier read loses whatever was committed in between
  * (#3240). A transition is applied to the state current at the write, so nothing committed since the read is lost.
  */
class ModelCommitTransitionSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private def bumped(state: AppState): AppState =
    state.copy(runtime = state.runtime.copy(nextBufferId = BufferId(state.runtime.nextBufferId.value + 1)))

  private def withMissingBufferOrdered(state: AppState): AppState =
    state.copy(persisted = state.persisted.copy(bufferOrder = state.persisted.bufferOrder :+ BufferId(999)))

  private def nextId(operations: StateManagerOperationBoundary): IO[Int] =
    operations.modelCommit.currentState.map(_.runtime.nextBufferId.value)

  private def boundary: IO[StateManagerOperationBoundary] =
    Ref
      .of[IO, Model](Model(AppState.initial, UndoState()))
      .flatMap(model => acquire(StateManagerOperationBoundary.create(model, NoOpLogger.impl[IO])))

  /** Reads the state, lets another write land, then commits `write` built over that read. */
  private def interleaved(write: (ModelCommit, AppState) => IO[Unit]): (Int, Int) =
    (for
      operations <- boundary
      commit = operations.modelCommit
      start <- nextId(operations)
      _ <- operations.dispatch(
        commit.currentState.flatMap(read =>
          commit.updateValidated(m => Some(m.copy(app = bumped(m.app)))) >> write(commit, read)
        )
      )
      end <- nextId(operations)
    yield (start, end)).unsafeRunSync()

  "A state committed from an earlier read" should "lose the write that landed after the read" in {
    val (start, end) = interleaved((commit, read) => commit.commitState(bumped(read), read))

    end shouldBe start + 1
  }

  "A transition" should "apply to the state current at the write, keeping the write that landed after the read" in {
    val (start, end) = interleaved((commit, _) => commit.commitTransition(bumped))

    end shouldBe start + 2
  }

  it should "leave the current state, not the earlier read, when its result is rejected" in {
    val (start, end) = interleaved((commit, _) => commit.commitTransition(withMissingBufferOrdered))

    end shouldBe start + 1
  }

  it should "hand back the value its transition yields" in {
    val program =
      for
        operations <- boundary
        start      <- nextId(operations)
        yielded <- operations.dispatch(
          operations.modelCommit.commitTransitionReturning(state => (bumped(state), state.runtime.nextBufferId.value))
        )
        end <- nextId(operations)
      yield (start, yielded, end)

    val (start, yielded, end) = program.unsafeRunSync()
    yielded shouldBe start
    end shouldBe start + 1
  }
