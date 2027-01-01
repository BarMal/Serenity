package com.serenity.state.manager

import com.serenity.command.{Command, CommandIntent, EditIntent}
import com.serenity.perf.FramesFromNothing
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

  private def withCorners(radiusPx: Int)(state: AppState): AppState =
    state.copy(persisted = state.persisted.copy(config = state.persisted.config.withUiCornerRadiusPx(radiusPx)))

  /** At a scale that is not whole, the tab strip's rounded bottom edge is blended again with every repaint (#3401), so
    * the strip is left out of those.
    */
  private val BelowTheTabStripPx = 70

  for
    scale    <- List(1.0, 1.25, 1.5, 2.0)
    radiusPx <- List(0, 12)
  do
    s"A menu at ${scale}x with corners of $radiusPx px" should
      "leave the page as if drawn from nothing as it opens, moves, shrinks and closes" in {
        val session = Session(scale, withCorners(radiusPx))
        val topPx   = if radiusPx > 0 && !scale.isWhole then BelowTheTabStripPx else 0
        steps.foreach((label, step) => session.shouldDrawChangeAsFromNothing(s"the menu $label", topPx)(step))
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
