package com.serenity

import com.serenity.config.{AppConfig, WrapColumn}
import com.serenity.keystroke.events.{ColumnRight, PageDown, ScrollDown, TextEntryEvent}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.components.{ComponentResult, EditorPaneComponent}
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Code is not set in columns, whatever column mode says, as it is not capped to the wrap column. */
class ColumnModeCodeSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val font     = TestFontSpecs.logical("Monospaced", 12f)
  private val viewport = ViewportSize(200, 30)
  private val prose    = PaneId(0)
  private val code     = PaneId(1)

  private def document(id: Int, language: LanguageId): Buffer =
    val base = Buffer.fromString(BufferId(id), (0 until 300).map(line => s"line $line of the document").mkString("\n"))
    base.copy(document = base.document.copy(language = Some(language)))

  /** A novel beside a source file. */
  private def beside(columnMode: Boolean, terminal: Boolean = false): AppState =
    val buffers = List(document(1, LanguageId.Markdown), document(2, LanguageId.Scala))
    val start   = AppState.initial
    val state = start.copy(
      persisted = start.persisted.copy(
        buffers = buffers.map(buffer => buffer.id -> buffer).toMap,
        bufferOrder = buffers.map(_.id),
        layout = Layout(
          editorPanes = Map(
            prose -> EditorPane.withBuffer(prose, BufferId(1)),
            code  -> EditorPane.withBuffer(code, BufferId(2))
          ),
          activeEditorPaneId = Some(code),
          workspaceTree = Some(TestWorkspaceTrees.linear(prose, code))
        ),
        focus = Focus.EditorPane(code),
        config = AppConfig.conventional
          .withLineNumbers(true)
          .withWordWrap(true)
          .withColumnMode(columnMode)
          .withWrapColumn(WrapColumn.Cells(20))
          .withColumnGap(2)
      ),
      runtime = start.runtime.copy(
        viewportSize = Some(viewport),
        capabilities = if terminal then com.serenity.frontend.FrontendCapabilities.tui() else start.runtime.capabilities
      )
    )
    LayoutEngine.syncViewportDimensions(state, viewport)

  private def scene(state: AppState): UiSceneSnapshot =
    TestMeasure.renderCaches().authoritativeScene.forState(state, viewport, font, font)

  private def after(state: AppState, event: TextEntryEvent): Buffer =
    val pane = state.persisted.layout.editorPanes(code)
    val next = new EditorPaneComponent(code, TestMeasure.wrapCache()).processEvent(event, state) match
      case ComponentResult.ReducerUpdate(result) => result.state
      case other                                 => fail(s"expected a reduction, got $other")
    next.persisted.buffers(pane.bufferId.getOrElse(fail("the pane shows no document")))

  "A pane of code" should "be laid out as with column mode off, beside a novel in columns" in {
    for terminal <- List(false, true) do
      val (on, off) = (scene(beside(columnMode = true, terminal)), scene(beside(columnMode = false, terminal)))
      withClue(s"terminal $terminal: ") {
        on.paneLayouts(code) shouldBe off.paneLayouts(code)
        on.columnSnapshotsFor(prose).size should be > 1
        on.columnSnapshotsFor(code) shouldBe empty
        on.scrollKeys.keySet shouldBe Set(code)
        off.scrollKeys.keySet shouldBe Set(prose, code)
      }
  }

  it should "keep its line numbers in its own rail" in {
    val panes = scene(beside(columnMode = true)).paneLayouts
    panes(code).lineNumberRect should not be empty
    panes(prose).lineNumberRect shouldBe empty
  }

  it should "scroll by rows and page as with column mode off" in {
    val (on, off) = (beside(columnMode = true), beside(columnMode = false))
    after(on, ScrollDown(3)).viewport.topLine shouldBe after(off, ScrollDown(3)).viewport.topLine
    val paged = after(on, ColumnRight)
    paged.editing.cursorPositions shouldBe after(off, PageDown).editing.cursorPositions
    paged.viewport.topLine shouldBe after(off, PageDown).viewport.topLine
    paged.editing.cursorPositions should not be on.persisted.buffers(BufferId(2)).editing.cursorPositions
  }
