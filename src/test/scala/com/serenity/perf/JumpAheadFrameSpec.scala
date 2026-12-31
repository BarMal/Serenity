package com.serenity.perf

import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import cats.effect.unsafe.IORuntime
import com.serenity.keystroke.events.{Event, ModalDismiss, ModalInsertChar, ModalSubmit, OpenGotoLine}
import com.serenity.rope.Balance
import com.serenity.state.manager.{DamageProducer, SceneAhead, ScenePrefetch, WrapAhead}
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A session that lays out where Go to Line leads while its number is typed: Enter finds the page ready, and nothing
  * shows or changes before it, nor after Escape.
  */
class JumpAheadFrameSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private given IORuntime = IORuntime.global
  private given Balance   = Balance.default

  final private class Session(ahead: Boolean):
    private val pages = LinkedBlockingQueue[SceneAhead]()

    private val (manager, _) = LaptopFrameBenchmarks.proseStateManager(
      paragraphs = 1500,
      scenePrefetch = caches =>
        if ahead then ScenePrefetch.into(caches.wrappedLines, caches.authoritativeScene, (page, _) => pages.put(page))
        else WrapAhead.none
    )

    private val frames = LaptopFrameBenchmarks.PersistingFrames(caches = manager.renderCaches)
    val opened         = state
    val _              = frames.render(opened, Damage.Everything)

    def state: AppState = manager.getCurrentState.unsafeRunSync()

    def frame(event: Event) =
      val before = state
      manager.applyEvent(event).unsafeRunSync()
      frames.render(state, DamageProducer.forTransition(before, state))

    def ask(number: String): Unit =
      (OpenGotoLine :: number.toList.map(ModalInsertChar(_))).foreach(event => frame(event): Unit)

    /** The page laid out for a caret on `line`, once it is. */
    def laidOut(line: Int): SceneAhead =
      Iterator
        .continually(Option(pages.poll(30, TimeUnit.SECONDS)).getOrElse(fail(s"line $line was never laid out ahead")))
        .find(page => caretLines(page.state) == List(line))
        .getOrElse(fail(s"line $line was never laid out ahead"))

    def sceneOf(shown: AppState) =
      manager.renderCaches.authoritativeScene.prepareAhead(shown).map(_.scene).getOrElse(fail("no frame was drawn"))

  private def caretLines(state: AppState): List[Int] =
    state.activeBuffer.toList.flatMap(_.editing.cursorPositions.map(_.line))

  "Enter in Go to Line" should "land on the very state and the very scene laid out while the number was typed" in {
    val session = Session(ahead = true)
    session.ask("1201")
    val page = session.laidOut(1200)

    val _ = session.frame(ModalSubmit)

    val shown = session.state
    caretLines(shown) shouldBe List(1200)
    page.state.persisted.buffers.map((id, buffer) => id -> buffer.viewport) shouldBe
      shown.persisted.buffers.map((id, buffer) => id -> buffer.viewport)
    page.state.persisted.focus shouldBe shown.persisted.focus
    session.sceneOf(shown) should be theSameInstanceAs page.scene
  }

  it should "draw the page a session that laid nothing out draws" in {
    val (with_, without) = (Session(ahead = true), Session(ahead = false))
    List(with_, without).foreach(_.ask("1201"))
    val _ = with_.laidOut(1200)

    LaptopFrameBenchmarks.differingPixels(with_.frame(ModalSubmit), without.frame(ModalSubmit)) shouldBe empty
  }

  "Laying the page out" should "leave the committed state as it is until Enter" in {
    val session = Session(ahead = true)
    session.ask("1201")
    val asked = session.state
    val _     = session.laidOut(1200)

    session.state should be theSameInstanceAs asked
  }

  "Escape" should "show the page the prompt was opened over, laid out as it was, and leave the state Go to Line never changed" in {
    val (with_, without) = (Session(ahead = true), Session(ahead = false))
    val page             = with_.sceneOf(with_.opened)
    List(with_, without).foreach(_.ask("1201"))
    val _ = with_.laidOut(1200)

    val drawn = with_.frame(ModalDismiss)

    LaptopFrameBenchmarks.differingPixels(drawn, without.frame(ModalDismiss)) shouldBe empty
    with_.state.persisted.buffers.map((id, buffer) => id -> (buffer.viewport, buffer.editing)) shouldBe
      with_.opened.persisted.buffers.map((id, buffer) => id -> (buffer.viewport, buffer.editing))
    with_.state.persisted.focus shouldBe with_.opened.persisted.focus
    with_.state.runtime.uiSurfaces shouldBe with_.opened.runtime.uiSurfaces
    with_.sceneOf(with_.state) should be theSameInstanceAs page
  }
