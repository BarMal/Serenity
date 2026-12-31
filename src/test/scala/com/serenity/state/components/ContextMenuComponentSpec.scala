package com.serenity.state.components

import scala.util.chaining.scalaUtilChainingOps

import com.serenity.command.{Command, CommandIntent, EditIntent}
import com.serenity.keystroke.events.{
  Enter,
  Escape,
  InsertChar,
  MoveDown,
  MoveLeft,
  MoveRight,
  MoveToEnd,
  MoveUp,
  PeekInputEvent
}
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ContextMenuComponentSpec extends AnyFlatSpec with Matchers:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  private val cut   = Command.typed("cut", "Cut", CommandIntent.Edit(EditIntent.Cut), label = "Cut")
  private val copy  = Command.typed("copy", "Copy", CommandIntent.Edit(EditIntent.Copy), label = "Copy")
  private val paste = Command.typed("paste", "Paste", CommandIntent.Edit(EditIntent.Paste), label = "Paste")

  private val menuId = SurfaceId("context-menu")
  private val editor = Focus.EditorPane(PaneId(0))

  private val open: AppState =
    val menu = ContextMenu(
      "Edit",
      editor,
      List(cut, copy, paste).map(command => ContextMenuItem.running(command.name, command.name, command))
    )
    val surface = UiSurface(
      menuId,
      SurfaceContent.ContextMenu(menu),
      SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
    )
    AppState.initial
      .copy(runtime = AppState.initial.runtime.copy(uiSurfaces = List(surface)))
      .pushFocus(Focus.Surface(menuId))

  private val component = ContextMenuComponent()

  private def highlighted(state: AppState): Option[Int] =
    state.contextMenuSurface.map(_.content).collect { case SurfaceContent.ContextMenu(menu) => menu.selectedIndex }

  private def applied(result: ComponentResult, state: AppState): AppState =
    result match
      case ComponentResult.StateChange(update) => update(state)
      case other                               => fail(s"expected a state change, got $other")

  "The context menu" should "move its highlight with the arrow keys, wrapping, and jump to the last item" in {
    highlighted(applied(component.processEvent(MoveDown, open), open)) shouldBe Some(1)
    highlighted(applied(component.processEvent(MoveUp, open), open)) shouldBe Some(2)
    highlighted(applied(component.processEvent(MoveToEnd, open), open)) shouldBe Some(2)
  }

  it should "run the highlighted command on Enter, closing itself and returning focus to its target" in {
    val onCopy = applied(component.processEvent(MoveDown, open), open)

    component.processEvent(Enter, onCopy) match
      case ComponentResult.Composite(List(ComponentResult.StateChange(close), ComponentResult.ExecuteCommand(run))) =>
        run shouldBe copy
        val closed = close(onCopy)
        closed.contextMenuSurface shouldBe None
        closed.persisted.focus shouldBe editor
      case other => fail(s"expected close-then-run, got $other")
  }

  it should "close on Escape, handing focus back" in {
    val closed = applied(component.processEvent(Escape, open), open)
    closed.contextMenuSurface shouldBe None
    closed.persisted.focus shouldBe editor
  }

  it should "stay open when an unrelated key is typed" in {
    component.processEvent(InsertChar('x'), open) shouldBe ComponentResult.NoChange
  }

  private def withItems(items: List[ContextMenuItem]): AppState =
    val menu = ContextMenu("Edit", editor, items)
    val surface = UiSurface(
      menuId,
      SurfaceContent.ContextMenu(menu),
      SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
    )
    AppState.initial
      .copy(runtime = AppState.initial.runtime.copy(uiSurfaces = List(surface)))
      .pushFocus(Focus.Surface(menuId))

  private val withDisabledMiddle = withItems(
    List(
      ContextMenuItem.running("cut", "Cut", cut),
      ContextMenuItem.running("copy", "Copy", copy).copy(enabled = false),
      ContextMenuItem.running("paste", "Paste", paste)
    )
  )

  it should "move its highlight past an item that is disabled, either way" in {
    val down = applied(component.processEvent(MoveDown, withDisabledMiddle), withDisabledMiddle)
    highlighted(down) shouldBe Some(2)
    highlighted(applied(component.processEvent(MoveUp, down), down)) shouldBe Some(0)
  }

  it should "not choose a disabled item on Enter" in {
    val onDisabled = withItems(List(ContextMenuItem.running("copy", "Copy", copy).copy(enabled = false)))
    component.processEvent(Enter, onDisabled) shouldBe ComponentResult.noChange
  }

  it should "bring a chosen document forward, running nothing, and close itself" in {
    val document = BufferId(7)
    val choosing = withItems(List(ContextMenuItem("doc", "notes.md", ContextMenuAction.SwitchTo(document))))
    val chosen   = applied(component.processEvent(Enter, choosing), choosing)
    chosen.contextMenuSurface shouldBe None
    chosen.persisted.focus shouldBe editor
  }

  private val lettered = withItems(
    List(
      ContextMenuItem.running("cut", "Cut", cut).copy(mnemonic = Some(0)),
      ContextMenuItem.running("copy", "Copy", copy).copy(mnemonic = Some(1), enabled = false),
      ContextMenuItem.running("paste", "Paste", paste).copy(mnemonic = Some(0))
    )
  )

  "A menu bar's menu" should "run the item whose letter is typed, either case, closing itself" in
    List('p', 'P').foreach { letter =>
      component.processEvent(PeekInputEvent.Letter(letter), lettered) match
        case ComponentResult.Composite(List(ComponentResult.StateChange(close), ComponentResult.ExecuteCommand(run))) =>
          run shouldBe paste
          close(lettered).contextMenuSurface shouldBe None
        case other => fail(s"expected close-then-run, got $other")
    }

  it should "ignore the letter of a disabled item, and a letter no item has" in {
    component.processEvent(PeekInputEvent.Letter('o'), lettered) shouldBe ComponentResult.noChange
    component.processEvent(PeekInputEvent.Letter('z'), lettered) shouldBe ComponentResult.noChange
  }

  "A menu with no letters" should "ignore a typed letter" in {
    component.processEvent(PeekInputEvent.Letter('c'), open) shouldBe ComponentResult.noChange
  }

  private val withSubmenu = withItems(
    List(
      ContextMenuItem.running("cut", "Cut", cut),
      ContextMenuItem(
        "more",
        "More",
        ContextMenuAction.Open(
          List(ContextMenuItem.running("paste", "Paste", paste), ContextMenuItem.running("copy", "Copy", copy))
        )
      )
    )
  ).pipe(state => ContextMenuChain.updatedLeaf(state)(_.withSelectedIndex(1)))

  private def menusOf(state: AppState): List[String] = ContextMenuChain.of(state).map(_._2.title)

  "A submenu row" should "open its submenu on Right and on Enter, focused" in
    List(MoveRight, Enter).foreach { key =>
      val opened = applied(component.processEvent(key, withSubmenu), withSubmenu)
      menusOf(opened) shouldBe List("Edit", "More")
      opened.persisted.focus shouldBe Focus.Surface(ContextMenuChain.idAt(1))
    }

  it should "open its submenu when its letter is typed" in {
    val lettered = ContextMenuChain.updatedLeaf(withSubmenu)(menu =>
      menu.copy(items = menu.items.map(item => item.copy(mnemonic = Some(0))))
    )
    menusOf(applied(component.processEvent(PeekInputEvent.Letter('m'), lettered), lettered)) shouldBe
      List("Edit", "More")
  }

  private val inSubmenu = applied(component.processEvent(MoveRight, withSubmenu), withSubmenu)

  "A submenu" should "close on Left and on Escape, leaving the menu it opened from open and focused" in
    List(MoveLeft, Escape).foreach { key =>
      val closed = applied(component.processEvent(key, inSubmenu), inSubmenu)
      menusOf(closed) shouldBe List("Edit")
      closed.persisted.focus shouldBe Focus.Surface(menuId)
    }

  it should "run its chosen command and close every menu, focus going back to the menu's target" in {
    component.processEvent(Enter, inSubmenu) match
      case ComponentResult.Composite(List(ComponentResult.StateChange(close), ComponentResult.ExecuteCommand(run))) =>
        run shouldBe paste
        val closed = close(inSubmenu)
        menusOf(closed) shouldBe Nil
        closed.persisted.focus shouldBe editor
      case other => fail(s"expected close-then-run, got $other")
  }

  it should "move its own highlight with the arrows, leaving the menu it opened from as it was" in {
    val moved = applied(component.processEvent(MoveDown, inSubmenu), inSubmenu)
    ContextMenuChain.of(moved).map(_._2.selectedIndex) shouldBe List(1, 1)
  }

  "Left in a menu with no submenu open, outside a menu bar" should "do nothing" in {
    component.processEvent(MoveLeft, withSubmenu) shouldBe ComponentResult.NoChange
  }
end ContextMenuComponentSpec
