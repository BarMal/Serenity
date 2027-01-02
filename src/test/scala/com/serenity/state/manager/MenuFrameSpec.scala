package com.serenity.state.manager

import com.serenity.command.{Command, CommandIntent, EditIntent}
import com.serenity.config.CornerPosition
import com.serenity.keystroke.events.{ModalDismiss, OpenFind}
import com.serenity.perf.FramesFromNothing
import com.serenity.state.components.MenuBarDropdown
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec

/** A menu's frame ends part of the way down its last cell, and the page shows in the rest. What it uncovers as it
  * moves, shrinks and closes has to be drawn again, and what it goes on covering must not show through.
  */
class MenuFrameSpec extends AnyFlatSpec with FramesFromNothing:

  private def item(label: String): ContextMenuItem =
    val command = Command.typed(label, label, CommandIntent.Edit(EditIntent.Copy), label = label)
    ContextMenuItem.running(command.name, label, command)

  private val inner = List("Bold", "Italic", "Underline", "Strikethrough").map(item)

  private val items =
    List("Undo", "Cut", "Copy", "Paste").map(item) :+
      ContextMenuItem("format", "Format", ContextMenuAction.Open(inner)) :+ item("Select All")

  private def opened(at: CursorPosition, rows: List[ContextMenuItem])(state: AppState): AppState =
    val pane = state.persisted.layout.activeEditorPaneId.getOrElse(fail("no pane has focus"))
    EditorContextMenuHitTesting.withMenu(
      state.withoutContextMenu,
      ContextMenu("editor", Focus.EditorPane(pane), rows),
      at
    )

  private def below(lines: Int, column: Int)(state: AppState): CursorPosition =
    val top = state.persisted.buffers.values.map(_.viewport.topLine).head
    CursorPosition(top + lines, column)

  private val steps: List[(String, AppState => AppState)] = List(
    "opens"                  -> (state => opened(below(2, 4)(state), items)(state)),
    "has its second row lit" -> (ContextMenuChain.pointedAt(_, 0, 1)),
    "opens its submenu"      -> (ContextMenuChain.pointedAt(_, 0, 4)),
    "has a submenu row lit"  -> (ContextMenuChain.pointedAt(_, 1, 2)),
    "closes its submenu"     -> (ContextMenuChain.pointedAt(_, 0, 0)),
    "loses its last rows"    -> (ContextMenuChain.updatedLeaf(_)(menu => menu.copy(items = menu.items.take(2)))),
    "gains a row"            -> (ContextMenuChain.updatedLeaf(_)(menu => menu.copy(items = items.take(3)))),
    "moves"                  -> (state => opened(below(4, 9)(state), items.take(3))(state)),
    "moves back up, longer"  -> (state => opened(below(3, 6)(state), items)(state)),
    "closes"                 -> (_.withoutContextMenu)
  )

  for
    scale    <- List(1.0, 1.25, 1.5, 2.0)
    radiusPx <- List(0, 12)
  do
    s"A menu at ${scale}x with corners of $radiusPx px" should
      "leave the page as if drawn from nothing as it opens, moves, shrinks and closes" in {
        val session = Session(scale, withCorners(radiusPx))
        steps.foreach((label, step) => session.shouldDrawChangeAsFromNothing(s"the menu $label")(step))
      }

  for
    scale    <- List(1.0, 1.25, 1.5, 2.0)
    radiusPx <- List(0, 12)
  do
    s"A menu over other floating panels at ${scale}x with corners of $radiusPx px" should
      "leave them and the page as if drawn from nothing as it opens and closes" in {
        val session = Session(scale, withCorners(radiusPx))
        session.damageOf(OpenFind)
        session.shouldDrawChangeAsFromNothing("the menu opens over Find")(state =>
          opened(below(2, 4)(state), items)(state)
        )
        session.shouldDrawChangeAsFromNothing("the menu closes over Find")(_.withoutContextMenu)
        session.shouldDrawAsFromNothing(List(ModalDismiss))
      }

  private val placements: List[(String, SurfacePlacement)] = List(
    "above the caret"  -> SurfacePlacement.AboveCursor,
    "below the caret"  -> SurfacePlacement.BelowCursor,
    "in a corner"      -> SurfacePlacement.Corner(CornerPosition.BottomRight),
    "where it was put" -> SurfacePlacement.Pinned(12, 6),
    "at the pointer"   -> SurfacePlacement.AtPointer(30, 8)
  )

  private def peek(id: String, placement: SurfacePlacement)(state: AppState): UiSurface =
    UiSurface(
      SurfaceId(id),
      SurfaceContent.QuickInfo("A word about the text under this panel"),
      SurfacePresentation.Floating(state.activeCursorPosition, placement)
    )

  private def adding(surface: AppState => UiSurface)(state: AppState): AppState =
    state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces :+ surface(state)))

  private def removing(id: String)(state: AppState): AppState =
    state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(_.id.value == id)))

  for
    scale    <- List(1.0, 1.25, 1.5, 2.0)
    radiusPx <- List(0, 12)
  do
    s"A panel at ${scale}x with corners of $radiusPx px" should
      "leave the page as if drawn from nothing as it appears and goes, wherever it floats and beside another" in {
        val session = Session(scale, withCorners(radiusPx))
        placements.foreach { (where, placement) =>
          session.shouldDrawChangeAsFromNothing(s"a panel appears $where")(adding(peek("one", placement)))
          session.shouldDrawChangeAsFromNothing(s"another joins it $where")(adding(peek("two", placement)))
          session.shouldDrawChangeAsFromNothing(s"the first goes from $where")(removing("one"))
          session.shouldDrawChangeAsFromNothing(s"the other goes from $where")(removing("two"))
        }
      }

    s"The editor's own menu and the menu bar's at ${scale}x with corners of $radiusPx px" should
      "leave the page as if drawn from nothing as they open and close" in {
        val session = Session(scale, state => withMenuBar(withCorners(radiusPx)(state)))
        session.shouldDrawChangeAsFromNothing("a right click opens the menu")(EditorMenuFixture.opened)
        session.shouldDrawChangeAsFromNothing("it closes")(_.withoutContextMenu)
        session.shouldDrawChangeAsFromNothing("a title opens its menu")(MenuBarDropdown.opened(_, 0))
        session.shouldDrawChangeAsFromNothing("the next title opens its own")(MenuBarDropdown.opened(_, 1))
        session.shouldDrawChangeAsFromNothing("that closes")(state =>
          state.withoutContextMenu.copy(runtime =
            state.withoutContextMenu.runtime.copy(menuBar = state.runtime.menuBar.copy(open = None))
          )
        )
      }

  private def withMenuBar(state: AppState): AppState =
    val menus = Vector(items, inner).map(ContextMenu("menu-bar", state.persisted.focus, _))
    state.copy(runtime =
      state.runtime.copy(
        menuBar = MenuBarState(MenuBarState.Presence.Always, titles = List("File", "Edit"), menus = menus)
      )
    )

  "Opening a menu" should "draw again only the rows of text under it, and closing it those it covered" in {
    val session = Session()
    val opening = session.rowsDrawnBy(state => opened(below(2, 4)(state), items)(state))
    val closing = session.rowsDrawnBy(_.withoutContextMenu)
    info(s"$opening rows as it opens, $closing as it closes")
    opening should be <= 10L
    closing should (be > 0L and be <= 10L)
  }

  for scale <- List(1.0, 2.0) do
    s"Text that changes behind an open menu at ${scale}x" should
      "leave the page and the menu as if drawn from nothing, in the cell they share as elsewhere" in {
        val session = Session(scale, withCorners(0))
        session.shouldDrawChangeAsFromNothing("the menu opens")(state => opened(below(2, 4)(state), items)(state))
        (0 until 24).foreach { line =>
          withClue(s"line $line: ") {
            session.insertBehind("gjpqy ", line)
            session.deleteBehind("gjpqy ".length, line)
          }
        }
      }
