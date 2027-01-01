package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import cats.effect.unsafe.IORuntime
import com.serenity.command.{CommandIntent, NavigationIntent}
import com.serenity.document.DocumentOutline
import com.serenity.keystroke.events.*
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.updateState
import com.serenity.state.manager.{DamageProducer, RenderCaches, SceneAhead, ScenePrefetch, WrapAhead}
import com.serenity.state.models.{AppState, Damage, Focus, Modal, SurfaceContent, SurfaceId}
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.layout.{PanelContent, PanelPosition}
import com.serenity.{DockedPanelFixtures, FramePixels}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A session that lays out the page a jump in hand would show: Enter finds it ready, and nothing shows or changes
  * before it, nor after Escape.
  */
class JumpAheadFrameSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private given IORuntime = IORuntime.global
  private given Balance   = Balance.default

  final private class Session(ahead: Boolean, novel: Boolean = false, warm: SceneAhead => Unit = _ => ()):
    private val pages  = LinkedBlockingQueue[SceneAhead]()
    private val layout = AtomicReference(WrapAhead.none)

    private def warmed(page: SceneAhead, current: () => Boolean): Unit =
      pages.put(page)
      warm(page)

    private def prefetch(caches: RenderCaches): WrapAhead =
      if ahead then layout.set(ScenePrefetch.into(caches.wrappedLines, caches.authoritativeScene, warmed))
      layout.get

    private val (manager, _) =
      if novel then
        LaptopFrameBenchmarks.stateManagerHolding(
          NovelManuscript.markdown,
          cursorLine = NovelManuscript.midChapterLine(3),
          scenePrefetch = prefetch,
          language = Some(LanguageId.Markdown)
        )
      else LaptopFrameBenchmarks.proseStateManager(paragraphs = 1500, scenePrefetch = prefetch)

    private val frames = LaptopFrameBenchmarks.PersistingFrames(caches = manager.renderCaches)
    val opened         = state
    val _              = frames.render(opened, Damage.Everything)

    def state: AppState = manager.getCurrentState.unsafeRunSync()

    def frame(event: Event): FramePixels =
      val before = state
      manager.applyEvent(event).unsafeRunSync()
      // A command the event ran, or a search it started, has landed.
      manager.runtimeLifecycle.awaitEffects.unsafeRunSync()
      frames.render(state, DamageProducer.forTransition(before, state))

    def send(events: Event*): Unit = events.foreach(event => frame(event): Unit)

    def update(change: AppState => AppState): Unit =
      manager.updateState(change).unsafeRunSync()
      val _ = frames.render(state, Damage.Everything)

    def ask(number: String): Unit =
      send((OpenGotoLine :: number.toList.map(ModalInsertChar(_)))*)

    /** The page laid out for `target`, which is ready once this returns. */
    def layOut(target: AppState): Option[SceneAhead] =
      layout.get.layOut(target)
      Iterator.continually(Option(pages.poll())).takeWhile(_.isDefined).flatten.find(_.state eq target)

    def nextPage: AppState =
      ScenePrefetch
        .predictedPageDown(state, manager.renderCaches.wrappedLines)
        .getOrElse(fail("no editor pane has focus"))

    /** The page laid out for a caret on `line`, once it is. A letter typed into Find earlier may have led to the same
      * line, over another query.
      */
    def laidOut(line: Int): SceneAhead =
      Iterator
        .continually(Option(pages.poll(30, TimeUnit.SECONDS)).getOrElse(fail(s"line $line was never laid out ahead")))
        .find(page => caretLines(page.state) == List(line) && query(page.state).forall(query(state).contains))
        .getOrElse(fail(s"line $line was never laid out ahead"))

    def sceneOf(shown: AppState) =
      manager.renderCaches.authoritativeScene.prepareAhead(shown).map(_.scene).getOrElse(fail("no frame was drawn"))

  private def query(state: AppState): Option[String] =
    state.modalSurface.map(_.content).collect {
      case SurfaceContent.ModalWorkflow(find: Modal.Find) =>
        find.query.text
    }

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

  /** A jump in hand over chapter 3 of a novel, and the key that makes it. */
  final private case class InHand(name: String, enter: Event, reach: Session => Unit)

  private val outline = SurfaceId("outline")

  private val jumps = List(
    InHand(
      "Enter on an outline heading",
      NewLine,
      session =>
        session.update { state =>
          val headings = state.activeBuffer.toList.flatMap(DocumentOutline.forBuffer)
          val docked = DockedPanelFixtures.dock(state, outline, PanelContent.Outline(headings), PanelPosition.Left, 30)
          docked.copy(persisted = docked.persisted.copy(focus = Focus.Surface(outline)))
        }
        session.send(List.fill(12)(MoveDown)*)
    ),
    InHand(
      "Enter in Go to Heading",
      ModalSubmit,
      session =>
        session.send(RunCommand("go-to-heading"))
        session.send(List.fill(12)(ModalNavigate(Direction.Down))*)
    ),
    InHand(
      "The next match in Find",
      ModalFindNext,
      session => session.send((OpenFind :: "Chapter".toList.map(ModalInsertChar(_)))*)
    )
  )

  for jump <- jumps do
    jump.name should "land on the very view and scene laid out before it, and draw what a session without them draws" in {
      val (with_, without) = (Session(ahead = true, novel = true), Session(ahead = false, novel = true))
      List(with_, without).foreach(jump.reach)
      val waiting = with_.state

      val drawn = without.frame(jump.enter)
      val line  = caretLines(without.state).headOption.getOrElse(fail("no caret"))
      val page  = with_.laidOut(line)
      with_.state should be theSameInstanceAs waiting

      LaptopFrameBenchmarks.differingPixels(with_.frame(jump.enter), drawn) shouldBe empty
      caretLines(with_.state) shouldBe List(line)
      page.state.persisted.buffers.map((id, buffer) => id -> buffer.viewport) shouldBe
        with_.state.persisted.buffers.map((id, buffer) => id -> buffer.viewport)
      with_.sceneOf(with_.state) should be theSameInstanceAs page.scene
    }

  "Where the caret came from" should "be recorded by Enter in Go to Heading, not by laying its page out" in {
    val session = Session(ahead = true, novel = true)
    val before  = session.opened.runtime.navigation
    session.send(RunCommand("go-to-heading"))
    session.send(List.fill(12)(ModalNavigate(Direction.Down))*)
    val target = session.state.modalSurface.map(_.content) match
      case Some(SurfaceContent.ModalWorkflow(Modal.ListPicker(picker))) =>
        picker.selectedChoice.map(_.action.intent).collect {
          case CommandIntent.Navigation(NavigationIntent.GoToBufferLine(_, line)) => line
        }
      case _ => None
    val page = session.laidOut(target.getOrElse(fail("no heading was highlighted")))

    page.state.runtime.navigation shouldBe before
    session.state.runtime.navigation shouldBe before
    session.send(ModalSubmit)
    session.state.runtime.navigation.backStack should have size (before.backStack.size + 1).toLong
  }

  "Laying the page out" should "leave the committed state as it is until Enter" in {
    val session = Session(ahead = true)
    session.ask("1201")
    val asked = session.state
    val _     = session.laidOut(1200)

    session.state should be theSameInstanceAs asked
  }

  "A view laid out on request" should "be ready when the request returns, and be the one shown once committed" in {
    val session = Session(ahead = true)
    val waiting = session.state

    val page = session.layOut(session.nextPage).getOrElse(fail("nothing was laid out"))
    session.state should be theSameInstanceAs waiting

    session.send(PageDown)
    session.sceneOf(session.state) should be theSameInstanceAs page.scene
  }

  it should "leave its caller to go on when it fails" in {
    val session = Session(ahead = true, warm = _ => sys.error("broken"))

    noException should be thrownBy session.layOut(session.nextPage)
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
