package com.serenity

import com.serenity.config.{AppConfig, MarkdownViewMode}
import com.serenity.frontend.FrontendCapabilities
import com.serenity.keystroke.events.{EditorEvent, MoveDown, MoveLeft, MoveRight, MoveUp}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.ui.layout.{Layout, ViewportSize, WorkspaceNode, WorkspaceNodeId, WorkspaceTree}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** In a terminal, a read-mode table row whose long cell wraps within its column is several screen rows: up and down
  * step through those rows in the caret's own column, and left and right keep to source order.
  */
class MarkdownTableWrapCaretSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(1)
  private val paneId   = PaneId(1)

  private val notes = "wrote the first published program for a computing machine"
  private val body  = s"| Ada | $notes |"
  private val text  = s"| Name | Notes |\n|---|---|\n$body\n\nAfter the table."

  private val start = body.indexOf("wrote")

  private def stateAt(column: Int, line: Int = 2): AppState =
    val base = Buffer.fromString(bufferId, text)
    val buffer = base.copy(
      document = base.document.copy(language = Some(LanguageId.Markdown)),
      editing = EditingState(List(CursorPosition(line, column)))
    )
    AppState.empty.copy(
      runtime = AppState.empty.runtime.copy(
        capabilities = FrontendCapabilities.tui(),
        viewportSize = Some(ViewportSize(44, 24))
      ),
      persisted = AppState.empty.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId(s"editor-${paneId.value}"), paneId)))
        ),
        focus = Focus.EditorPane(paneId),
        config = AppConfig.default.withMarkdownViewMode(MarkdownViewMode.Read)
      )
    )

  private def after(event: EditorEvent, state: AppState): AppState =
    VerticalNavSupport.dispatch(event, paneId, state).state

  private def caret(state: AppState): CursorPosition =
    state.persisted.buffers.getOrElse(bufferId, fail("buffer missing")).editing.cursorPositions.head

  "Moving down inside a wrapped table cell" should "stay on the source line, further into the same cell" in {
    val down = caret(after(MoveDown, stateAt(start)))

    down.line shouldBe 2
    down.column should be > start
    // The next screen row of the cell starts with the next word of its text, set in after the cell's padding as the
    // first row is, so the caret's own x lands on that word's first letter.
    body.charAt(down.column - 1) shouldBe ' '
    body.charAt(down.column) should not be ' '
    down.column should be < body.lastIndexOf('|')
  }

  "Moving up again" should "come back to where the caret started" in {
    caret(after(MoveUp, after(MoveDown, stateAt(start)))) shouldBe CursorPosition(2, start)
  }

  "Moving down from a cell's last screen row" should "leave the table row" in {
    val bottom = Iterator.iterate(stateAt(start))(after(MoveDown, _)).map(caret).dropWhile(_.line == 2).next()

    bottom.line should be > 2
  }

  "Moving right and left inside a wrapped cell" should "keep to source order" in {
    caret(after(MoveRight, stateAt(start))) shouldBe CursorPosition(2, start + 1)
    caret(after(MoveLeft, stateAt(start + 1))) shouldBe CursorPosition(2, start)
  }
