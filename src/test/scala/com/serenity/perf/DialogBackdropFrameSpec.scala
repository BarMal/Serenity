package com.serenity.perf

import cats.effect.unsafe.IORuntime
import com.serenity.FramePixels
import com.serenity.keystroke.events.{
  Direction,
  Event,
  ModalDismiss,
  ModalInsertChar,
  ModalNavigate,
  OpenFind,
  RunCommand
}
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.manager.DamageProducer
import com.serenity.state.manager.StateManagerTestFacade.updateState
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{ReleasesStateManagers, TestMeasure}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A dialog dims the page behind it once. A key in the dialog leaves the page as the last frame drew it, dimmed
  * already, so each frame is held against one drawn from nothing.
  */
class DialogBackdropFrameSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private given IORuntime = IORuntime.global
  private given Balance   = Balance.default

  final private class Session:
    private val (manager, _) = LaptopFrameBenchmarks.proseStateManager()
    private val frames       = LaptopFrameBenchmarks.PersistingFrames(caches = manager.renderCaches)
    val _                    = frames.render(state, Damage.Everything)

    def state: AppState = manager.getCurrentState.unsafeRunSync()

    def damageOf(event: Event): (Damage, FramePixels) =
      val before = state
      manager.applyEvent(event).unsafeRunSync()
      manager.runtimeLifecycle.awaitEffects.unsafeRunSync()
      val damage = DamageProducer.forTransition(before, state)
      damage -> frames.render(state, damage)

    /** Text that arrives in the document while something else has focus, a line above the caret. */
    def insertBehind(text: String): Unit = changeBehind(_.insert(_, text))

    def deleteBehind(length: Int): Unit = changeBehind((content, at) => content.delete(at, at + length))

    private def changeBehind(change: (Rope, Int) => Option[Rope]): Unit =
      val before = state
      manager
        .updateState(now =>
          now.copy(persisted = now.persisted.copy(buffers = now.persisted.buffers.map { (id, buffer) =>
            val line    = buffer.viewport.topLine + 5
            val content = buffer.document.content
            val edited  = change(content, content.lineColumnToOffset(line, 0)).getOrElse(content)
            id -> buffer.copy(document = buffer.document.copy(content = edited))
          }))
        )
        .unsafeRunSync()
      manager.runtimeLifecycle.awaitEffects.unsafeRunSync()
      val drawn = frames.render(state, DamageProducer.forTransition(before, state))
      LaptopFrameBenchmarks.differingPixels(drawn, fromNothing()).size shouldBe 0

    def fromNothing(): FramePixels =
      LaptopFrameBenchmarks.PersistingFrames(caches = TestMeasure.renderCaches()).render(state, Damage.Everything)

    def shouldDrawAsFromNothing(events: List[Event]): Unit =
      events.zipWithIndex.foreach { (event, index) =>
        val (_, drawn) = damageOf(event)
        withClue(s"after event ${index + 1}, $event: ")(
          LaptopFrameBenchmarks.differingPixels(drawn, fromNothing()).size shouldBe 0
        )
      }

  "The page behind Save As" should "be dimmed once, however much is typed" in {
    val session = Session()
    session.damageOf(RunCommand("save-as"))
    session.state.runtime.modalStack should have size 1

    session.shouldDrawAsFromNothing("chapter".toList.map(ModalInsertChar(_)))
  }

  it should "be dimmed once where it changes while the dialog is open" in {
    val session = Session()
    session.damageOf(RunCommand("save-as"))

    session.shouldDrawAsFromNothing(ModalInsertChar('a') :: Nil)
    session.insertBehind("gjpqy ")
    session.deleteBehind("gjpqy ".length)
    session.shouldDrawAsFromNothing(ModalInsertChar('b') :: Nil)
  }

  it should "be as it was wherever the dialog moves off it or changes size" in {
    val session = Session()
    session.shouldDrawAsFromNothing(
      RunCommand("save-as") :: ModalNavigate(Direction.Down) :: ModalNavigate(Direction.Down) ::
        ModalNavigate(Direction.Up) :: ModalInsertChar('x') :: ModalDismiss :: Nil
    )
  }

  "The page behind a panel that dims nothing" should "be drawn as before" in {
    val session = Session()
    session.shouldDrawAsFromNothing(OpenFind :: "zq".toList.map(ModalInsertChar(_)) ::: List(ModalDismiss))
  }
