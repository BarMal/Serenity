package com.serenity.state.manager

import cats.syntax.functor.toFunctorOps
import com.serenity.TestWorkspaceTrees
import com.serenity.command.{Command, CommandIntent, CommentsIntent, EditIntent}
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.{MouseClick, MouseMove}
import com.serenity.state.components.ContextMenuChoice
import com.serenity.state.models.*
import com.serenity.state.reducers.Transition
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The editor's menu opens with its corner at the pointer, scrolls past a share of the window, and acts where it was
  * opened.
  */
class EditorMenuPointerSpec extends AnyFlatSpec with Matchers:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  private val viewport = ViewportSize(90, 40)
  private val pane     = Focus.EditorPane(PaneId(0))

  private def command(name: String, intent: CommandIntent = CommandIntent.Edit(EditIntent.Copy)): Command =
    Command.typed(name, name, intent, label = name)

  private def items(count: Int): List[ContextMenuItem] =
    List.tabulate(count)(index => ContextMenuItem.running(s"item-$index", s"Item $index", command(s"item-$index")))

  private def editor(isMeasured: Boolean, change: Buffer => Buffer = identity): AppState =
    val buffer = change(Buffer.fromString(BufferId(1), "alpha beta gamma\n" * 60))
    val start  = AppState.initial(AppConfig.conventional)
    start.copy(
      persisted = start.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = Layout(
          editorPanes = Map(PaneId(0) -> EditorPane.withBuffer(PaneId(0), buffer.id)),
          activeEditorPaneId = Some(PaneId(0)),
          workspaceTree = Some(TestWorkspaceTrees.linear(PaneId(0)))
        ),
        focus = pane
      ),
      runtime =
        if isMeasured then start.runtime.copy(viewportSize = Some(viewport), anchorWraps = TestMeasure.anchorWraps())
        else start.runtime.copy(viewportSize = Some(viewport))
    )

  private def opened(menu: ContextMenu, column: Int, row: Int, isMeasured: Boolean = true): AppState =
    EditorContextMenuHitTesting.withMenuAtPointer(editor(isMeasured), menu, ScreenPosition(column, row))

  private def frameOf(state: AppState): LayoutRect =
    UiSceneSnapshot
      .from(state, viewport)
      .nodesInPaintOrder
      .find(_.id == SceneNodeId.Surface(ContextMenuChain.RootId))
      .getOrElse(fail("the menu is not laid out"))
      .frameRect

  private def menuOf(state: AppState): ContextMenu =
    ContextMenuChain.of(state).headOption.map(_._2).getOrElse(fail("no menu is open"))

  private def planOf(state: AppState): ResolvedSurfaceComposition =
    ContextMenuSurfaceComposition.forState(menuOf(state), frameOf(state), state)

  private def labelsOf(state: AppState): List[String] = planOf(state).paintBoxes.flatMap(_.text)

  private def pointAt(state: AppState, label: String): (Int, Int) =
    val rect = planOf(state).paintBoxes.find(_.text.contains(label)).getOrElse(fail(s"no row $label")).rect
    (rect.x.toInt + 1, math.floor(rect.y + rect.height / 2).toInt)

  private def hovered(state: AppState, label: String): AppState =
    val (x, y) = pointAt(state, label)
    Transition.run(state)(EditorContextMenuHitTesting.hover(MouseMove(x, y), state).void).state

  private def clicked(state: AppState, label: String): AppState =
    val (x, y) = pointAt(state, label)
    Transition.run(state)(EditorContextMenuHitTesting.click(MouseClick(x, y), state).void).state

  for isMeasured <- List(true, false) do
    val where = if isMeasured then "where text is measured" else "on a grid of cells"

    s"A menu opened with the pointer, $where" should "have its corner at the pointer, and turn back at an edge" in {
      val menu   = ContextMenu("Editor", pane, items(4))
      val middle = frameOf(opened(menu, 20, 5, isMeasured))
      (middle.x, middle.y) shouldBe (20, 5)

      val corner = frameOf(opened(menu, 88, 38, isMeasured))
      (corner.right, corner.bottom) shouldBe (88, 38)
    }

    it should "have no row but its items" in {
      labelsOf(opened(ContextMenu("Editor", pane, items(4)), 20, 5, isMeasured)) shouldBe
        List("Item 0", "Item 1", "Item 2", "Item 3")
    }

    it should "take at most three fifths of the window, and say where there is more" in {
      val long = opened(ContextMenu("Editor", pane, items(60)), 20, 2, isMeasured)
      frameOf(long).height should be <= 24
      labelsOf(long).headOption shouldBe Some("Item 0")
      labelsOf(long).lastOption shouldBe Some("▾")

      val middle = ContextMenuChain.updatedLeaf(long)(_.withSelectedIndex(30))
      labelsOf(middle).headOption shouldBe Some("▴")
      labelsOf(middle).lastOption shouldBe Some("▾")
      labelsOf(middle) should contain("Item 30")

      val end = ContextMenuChain.updatedLeaf(long)(_.withSelectedIndex(59))
      labelsOf(end).headOption shouldBe Some("▴")
      labelsOf(end).lastOption shouldBe Some("Item 59")
    }

    it should "show every item chosen by key, however far down" in {
      val long = opened(ContextMenu("Editor", pane, items(60)), 20, 2, isMeasured)
      for index <- 0 until 60 do
        labelsOf(ContextMenuChain.updatedLeaf(long)(_.withSelectedIndex(index))) should contain(s"Item $index")
    }

    it should "stay still under the pointer, and choose what the pointer is on" in {
      val long  = opened(ContextMenu("Editor", pane, items(60)), 20, 2, isMeasured)
      val last  = labelsOf(long).dropRight(1).last
      val after = hovered(long, last)
      menuOf(after).selectedItem.map(_.label) shouldBe Some(last)
      labelsOf(after) shouldBe labelsOf(long)
    }

    it should "scroll at a click on the row that says there is more" in {
      val long = opened(ContextMenu("Editor", pane, items(60)), 20, 2, isMeasured)
      val last = labelsOf(long).dropRight(1).last.stripPrefix("Item ").toInt
      val down = clicked(long, "▾")
      menuOf(down).selectedIndex shouldBe last + 1
      labelsOf(down) should contain(s"Item ${last + 1}")

      val first = labelsOf(down).drop(1).head.stripPrefix("Item ").toInt
      menuOf(clicked(down, "▴")).selectedIndex shouldBe first - 1
    }

  "The editor's menu" should "open with the first item that can be chosen highlighted" in {
    val state = EditorMenuFixture.opened(editor(isMeasured = true))
    menuOf(state).selectedItem.map(_.label) shouldBe Some("Paste")
  }

  private val addComment =
    ContextMenuItem.running(
      "note",
      "note",
      command("note", CommandIntent.Comments(CommentsIntent.AddDocumentComment("")))
    )

  private val copy = ContextMenuItem.running("copy", "copy", command("copy"))

  private def afterChoosing(item: ContextMenuItem, at: CursorPosition, change: Buffer => Buffer): List[Cursor] =
    val menu  = ContextMenu("Editor", pane, List(item), clicked = Some(at))
    val state = EditorContextMenuHitTesting.withMenuAtPointer(editor(true, change), menu, ScreenPosition(20, 5))
    ContextMenuChoice.closedOn(menu, item)(state).persisted.buffers(BufferId(1)).cursorList.toList

  private val resting  = List(Cursor(CursorPosition(0, 2), None))
  private val selected = List(Cursor(CursorPosition(0, 10), Some(CursorPosition(0, 6))))

  private def having(cursors: List[Cursor])(buffer: Buffer): Buffer =
    buffer.copy(editing = EditingState.fromCursors(cursors))

  "Choosing what acts at a place" should "take the cursor to where the menu was opened first" in {
    afterChoosing(addComment, CursorPosition(3, 7), having(resting)) shouldBe List(Cursor(CursorPosition(3, 7), None))
    afterChoosing(addComment, CursorPosition(3, 7), having(selected)) shouldBe List(Cursor(CursorPosition(3, 7), None))
  }

  it should "leave a selection the menu was opened on" in {
    afterChoosing(addComment, CursorPosition(0, 8), having(selected)) shouldBe selected
  }

  "Choosing anything else" should "leave the cursor where it is" in {
    afterChoosing(copy, CursorPosition(3, 7), having(resting)) shouldBe resting
  }
