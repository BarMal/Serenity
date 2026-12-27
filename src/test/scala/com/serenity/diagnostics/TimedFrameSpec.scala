package com.serenity.diagnostics

import java.util.concurrent.atomic.AtomicLong

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, Buffer, BufferId}
import com.serenity.ui.accessibility.{AccessibilitySnapshot, AccessibilitySync, AccessibleValue}
import com.serenity.ui.layout.ViewportSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The order of a window's frame: what drawing needs, the drawing, and then what only follows from it, such as telling
  * assistive technology, which must not hold the pixels up and must not be lost with a frame that failed.
  */
class TimedFrameSpec extends AnyFlatSpec with Matchers:

  final private case class Failed(message: String) extends RuntimeException(message)

  private def timings(): (FrameTimings, AtomicLong) =
    val now    = AtomicLong(0L)
    val frames = FrameTimings(() => now.get)
    frames.setEnabled(true)
    (frames, now)

  private def frame(sync: IO[String], draw: IO[Unit], seen: Ref[IO, List[String]]): IO[Unit] =
    timings()._1.timedFrame(FrameKind.Full, global.compute)(
      sync.flatTap(_ => seen.update(_ :+ "sync")),
      draw >> seen.update(_ :+ "draw"),
      value => seen.update(_ :+ s"after $value")
    )

  "A frame" should "be drawn before what follows from it, which is told what the frame was synced to" in {
    val steps = IO.ref(List.empty[String]).flatMap(seen => frame(IO.pure("80x24"), IO.unit, seen) >> seen.get)

    steps.unsafeRunSync() shouldBe List("sync", "draw", "after 80x24")
  }

  it should "still do what follows when drawing it failed, and fail as the drawing did" in {
    val (outcome, steps) = (for
      seen    <- IO.ref(List.empty[String])
      outcome <- frame(IO.pure("80x24"), IO.raiseError(Failed("draw")), seen).attempt
      steps   <- seen.get
    yield (outcome, steps)).unsafeRunSync()

    outcome shouldBe Left(Failed("draw"))
    steps shouldBe List("sync", "after 80x24")
  }

  it should "still do what follows when it was called off while drawing" in {
    val steps = (for
      seen    <- IO.ref(List.empty[String])
      drawing <- Deferred[IO, Unit]
      running <- frame(IO.pure("80x24"), drawing.complete(()) >> IO.never, seen).start
      _       <- drawing.get
      _       <- running.cancel
      steps   <- seen.get
    yield steps).timeout(30.seconds).unsafeRunSync()

    steps shouldBe List("sync", "after 80x24")
  }

  it should "do nothing more, and count as finished, when it could not be synced" in {
    val (recorded, _) = timings()
    val after         = Ref.unsafe[IO, Int](0)

    val outcome = recorded
      .timedFrame(FrameKind.Full, global.compute)(
        IO.raiseError[Unit](Failed("sync")),
        after.update(_ + 1),
        _ => after.update(_ + 1)
      )
      .attempt
      .unsafeRunSync()

    outcome shouldBe Left(Failed("sync"))
    after.get.unsafeRunSync() shouldBe 0
    recorded.drain().frames shouldBe Map(FrameKind.Full -> 1)
  }

  it should "not be charged for the time what follows takes" in {
    val (recorded, now) = timings()
    def takes(ms: Long) = IO(now.addAndGet(ms * 1_000_000L)).void

    recorded.timedFrame(FrameKind.Full, global.compute)(takes(1), takes(4), _ => takes(50)).unsafeRunSync()

    recorded.drain().phases(FramePhase.Render).p50Ms shouldBe 5.0
  }

  "Accessibility told after each frame" should "describe the state that frame drew, in the order typed" in {
    val size          = ViewportSize(100, 30)
    val id            = BufferId(0)
    val states        = (1 to 60).toList.map(length => typed("harbour " * 8 take length, id))
    val (recorded, _) = timings()

    val (drawn, told) = (for
      accessibility <- AccessibilitySync.empty
      drawn         <- IO.ref(Vector.empty[String])
      told          <- IO.ref(Vector.empty[String])
      _ <- states.traverse_ { state =>
        recorded.timedFrame(FrameKind.Full, global.compute)(
          IO.pure(size),
          drawn.update(_ :+ textOf(state, id)),
          viewport =>
            accessibility
              .sync(state)(previous => IO(AccessibilitySnapshot.from(state, viewport, previous)))
              .flatMap(snapshot => told.update(_ ++ documentTexts(snapshot)))
        )
      }
      results <- (drawn.get, told.get).tupled
    yield results).unsafeRunSync()

    drawn.distinct should have size 60
    told shouldBe drawn
  }

  private given Balance = Balance.default

  private def typed(text: String, id: BufferId): AppState =
    val initial = AppState.initial
    initial.copy(persisted =
      initial.persisted.copy(buffers = initial.persisted.buffers.updated(id, Buffer.fromString(id, text)))
    )

  private def textOf(state: AppState, id: BufferId): String =
    state.persisted.buffers.get(id).fold("")(_.document.content.collect())

  private def documentTexts(snapshot: AccessibilitySnapshot): List[String] =
    snapshot.nodes.flatMap(_.value).collect {
      case document: AccessibleValue.DocumentText => document.content.collect()
    }
