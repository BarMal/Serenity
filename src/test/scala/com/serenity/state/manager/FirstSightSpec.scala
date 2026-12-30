package com.serenity.state.manager

import scala.concurrent.duration.*

import cats.effect.{IO, Ref}
import com.serenity.rope.{Balance, ChangeSet}
import com.serenity.state.models.{AppState, Buffer, BufferId}
import com.serenity.state.undo.UndoState
import com.serenity.testkit.VirtualTime.runVirtual
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A held first check runs only if the document still awaits it once its wait is over: typed into meanwhile, the check
  * the typing scheduled is the one to run, and two checks racing for the dictionary would load it twice (#3225).
  */
class FirstSightSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val opened: AppState =
    val base   = AppState.initial
    val buffer = Buffer.fromString(BufferId(1), "The morning light came slowly.\n")
    base.copy(persisted = base.persisted.copy(buffers = Map(buffer.id -> buffer), bufferOrder = List(buffer.id)))

  private def typedInto(state: AppState): AppState =
    val buffer = state.persisted.buffers(BufferId(1))
    val typed = buffer.document
      .applied(ChangeSet.single(buffer.document.content.weight, 0, 0, "x"))
      .getOrElse(fail("the edit did not apply"))
    state.copy(persisted =
      state.persisted.copy(buffers = state.persisted.buffers.updated(BufferId(1), buffer.copy(document = typed)))
    )

  /** Whether the held job ran, when the state it finds once its wait is over is `found`. */
  private def ran(found: AppState): Boolean =
    runVirtual(
      for
        ranRef <- Ref.of[IO, Boolean](false)
        firstSight = FirstSight(IO.pure(found))
        _ <- firstSight.thenRun(Model(opened, UndoState()), ranRef.set(true))
        r <- ranRef.get
      yield r
    )

  "A first check whose document is still untouched once its wait is over" should "run" in {
    ran(opened) shouldBe true
  }

  "A first check whose document was typed into while it waited" should "leave the check to the typing" in {
    ran(typedInto(opened)) shouldBe false
  }

  "A check for a document already checked or typed into" should "run without waiting" in {
    val elapsed = runVirtual(
      FirstSight(IO.pure(opened)).thenRun(Model(typedInto(opened), UndoState()), IO.unit) >> IO.monotonic
    )
    elapsed shouldBe Duration.Zero
  }
