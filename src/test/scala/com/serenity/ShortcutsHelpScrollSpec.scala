package com.serenity

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.*
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The shortcuts help lists more keys than a window has rows, so the wheel over it scrolls it. It takes no focus: the
  * document behind stays where it is and keeps the keys.
  */
class ShortcutsHelpScrollSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private val viewport = ViewportSize(100, 24)
  private val paneId   = PaneId(0)
  private val bufferId = BufferId(1)

  private def withHelpOpen(): StateManager =
    val buffer = Buffer.fromString(bufferId, (0 until 400).map(line => s"line $line").mkString("\n"))
    val state = AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId)
      ),
      runtime = AppState.initial.runtime.copy(viewportSize = Some(viewport), nextBufferId = BufferId(2))
    )
    val manager = createStateManager("shortcuts-help-scroll")
    manager.updateState(_ => state).unsafeRunSync()
    manager.applyEvent(ResizeEvent(viewport)).unsafeRunSync()
    manager.applyEvent(ToggleShortcutsHelp).unsafeRunSync()
    manager

  private def stateOf(manager: StateManager): AppState = manager.getCurrentState.unsafeRunSync()

  private def frameOf(state: AppState): LayoutRect =
    EditorLayoutContract
      .from(state, viewport, LayoutEngine.calculateLayoutWithUI(state, viewport))
      .overlayRect(SurfaceId.ShortcutsHelp)
      .getOrElse(fail("expected the help to be laid out"))

  private def rowsOf(state: AppState): List[String] =
    val help = state.surfaceById(SurfaceId.ShortcutsHelp).getOrElse(fail("expected the help to be open"))
    SurfaceContentResolver.resolve(help.content, frameOf(state), SurfaceRenderMode.Floating).rows.map(_.plainText)

  private def allRows(state: AppState): List[String] =
    ShortcutsHelpContent
      .build(state.persisted.config)
      .flatMap(group => group.title :: group.entries.map(entry => s"${entry.label}: ${entry.keys}"))

  private def wheelOverHelp(manager: StateManager, lines: Int): AppState =
    val frame = frameOf(stateOf(manager))
    manager.applyEvent(MouseWheel(frame.x + frame.width / 2, frame.y + frame.height / 2, lines)).unsafeRunSync()
    stateOf(manager)

  "The wheel over the shortcuts help" should "scroll it, leaving the document and the focus alone" in {
    val manager = withHelpOpen()
    val before  = stateOf(manager)
    rowsOf(before).size should be < allRows(before).size

    val after = wheelOverHelp(manager, 3)

    rowsOf(after) shouldBe allRows(before).slice(3, 3 + rowsOf(before).size)
    after.persisted.focus shouldBe before.persisted.focus
    after.persisted.buffers(bufferId).viewport shouldBe before.persisted.buffers(bufferId).viewport
  }

  it should "stop at the last row, and at the first on the way back" in {
    val manager = withHelpOpen()
    val top     = rowsOf(stateOf(manager))

    rowsOf(wheelOverHelp(manager, 1000)) shouldBe allRows(stateOf(manager)).takeRight(top.size)
    rowsOf(wheelOverHelp(manager, -1000)) shouldBe top
  }

  "The wheel beside the shortcuts help" should "scroll the document" in {
    val manager = withHelpOpen()
    val frame   = frameOf(stateOf(manager))
    val beside  = if frame.right < viewport.width - 2 then viewport.width - 2 else math.max(0, frame.x - 2)
    val before  = stateOf(manager)

    manager.applyEvent(MouseWheel(beside, frame.y + 1, 3)).unsafeRunSync()

    rowsOf(stateOf(manager)) shouldBe rowsOf(before)
    stateOf(manager).persisted.buffers(bufferId).viewport.topLine should be >
      before.persisted.buffers(bufferId).viewport.topLine
  }

  private def after(manager: StateManager, events: Event*): AppState =
    events.foreach(event => manager.applyEvent(event).unsafeRunSync())
    stateOf(manager)

  private def caretOf(state: AppState): List[CursorPosition] =
    state.persisted.buffers(bufferId).editing.cursorPositions

  "The scroll keys" should "scroll the open help and leave the caret where it is" in {
    val manager                             = withHelpOpen()
    val before                              = stateOf(manager)
    val page                                = rowsOf(before).size
    val rows                                = allRows(before)
    def shownFrom(first: Int): List[String] = rows.slice(first, first + page)

    rowsOf(after(manager, MoveDown)) shouldBe shownFrom(1)
    rowsOf(after(manager, MoveDown, MoveUp)) shouldBe shownFrom(1)
    rowsOf(after(manager, PageDown)) shouldBe shownFrom((1 + page).min(rows.size - page))
    rowsOf(after(manager, MoveToEnd)) shouldBe rows.takeRight(page)
    rowsOf(after(manager, MoveToStart)) shouldBe shownFrom(0)
    rowsOf(after(manager, MoveToEnd, PageUp)) shouldBe shownFrom((rows.size - 2 * page).max(0))

    caretOf(stateOf(manager)) shouldBe caretOf(before)
    stateOf(manager).persisted.focus shouldBe before.persisted.focus
  }

  it should "still be the help's after typing, and the document's once the help is closed" in {
    val manager = withHelpOpen()
    val top     = rowsOf(stateOf(manager))

    val typed = after(manager, InsertChar('x'))
    typed.persisted.buffers(bufferId).document.content.toString should startWith("xline 0")
    rowsOf(typed) shouldBe top

    val scrolled = after(manager, MoveDown)
    rowsOf(scrolled) should not be top
    caretOf(scrolled) shouldBe caretOf(typed)

    val closed = after(manager, ToggleShortcutsHelp, MoveDown)
    caretOf(closed).map(_.line) shouldBe List(1)
  }

  "Every other key" should "go to the document while the help is open" in {
    val manager = withHelpOpen()
    val top     = rowsOf(stateOf(manager))

    val moved = after(manager, MoveRight, ExtendSelectionDown)

    rowsOf(moved) shouldBe top
    caretOf(moved).map(_.line) shouldBe List(1)
  }

  "A palette opened over the help" should "keep its own arrows" in {
    val manager = withHelpOpen()
    val opened  = after(manager, ToggleCommandRunner)
    opened.persisted.focus should not be Focus.EditorPane(paneId)

    val moved = after(manager, MoveDown)

    moved.surfaceById(SurfaceId.ShortcutsHelp).map(_.content) shouldBe
      opened.surfaceById(SurfaceId.ShortcutsHelp).map(_.content)
    moved.surfaceById(SurfaceId.ShortcutsHelp) should not be empty
  }
